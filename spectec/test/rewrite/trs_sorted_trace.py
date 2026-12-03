"""Parse stock Maude equation traces without constructing or trusting TRS steps.

Enable trace condition/substitution/whole and disable print aliases/mixfix and
trace selection. ``parse_trace`` returns (committed_events, diagnostics).
Pass ``compact=True`` for body/whole/substitution-off traces. In that explicit
mode unavailable whole terms are None and substitutions are empty.
Events are in postorder: successful condition reductions precede their owning
equation. ``children`` and ``conditions[*]['events']`` retain the trial tree.
Failed/retried/truncated trials never contribute events or substitutions.
Ground term strings remain Maude syntax; this module does not erase sorts,
interpret supplementary equations, select raw rules, or infer rewrite positions.
"""
import re

_MARKER = re.compile(r'^\*+\s+(.*)$')
_BINDING = re.compile(r'^(\S+)\s+-->\s+(.*)$')
_LABEL = re.compile(r'\[sg-(\d+)\]')
_COMPACT_LABEL = re.compile(r'^sg-(\d+)$')
_STATUS = re.compile(r'^(?:rewrites:|result |Bye\.|={4,}|reduce in )')


def _join(lines):
    return ' '.join(line.strip() for line in lines if line.strip())


def _substitutions(lines):
    bindings = {}
    key = None
    value = []

    def flush():
        if key is not None:
            text = _join(value)
            bindings[key] = None if text == '(unbound)' else text

    for line in lines:
        match = _BINDING.match(line)
        if match:
            flush()
            key, first = match.groups()
            value = [first]
        elif key is not None and line[:1].isspace():
            value.append(line)
        else:
            flush()
            key, value = None, []
    flush()
    return bindings


def _header(lines):
    header = []
    for line in lines:
        if (_BINDING.match(line) or line == 'empty substitution'
                or line.startswith('Old:') or _STATUS.match(line)):
            break
        header.append(line)
    return _join(header)


def _expression(lines):
    return _header(lines)


def _equation(lines):
    try:
        old_at = next(i for i, line in enumerate(lines) if line.startswith('Old:'))
        arrow = lines.index('--->', old_at + 1)
        new_at = next(i for i in range(arrow + 1, len(lines))
                      if lines[i].startswith('New:'))
    except (StopIteration, ValueError):
        raise ValueError('incomplete equation: expected Old, ---> and New') from None
    old_lines = [lines[old_at][4:]]
    redex_at = old_at + 1
    while redex_at < arrow and lines[redex_at][:1].isspace():
        old_lines.append(lines[redex_at])
        redex_at += 1
    new_lines = [lines[new_at][4:]]
    for line in lines[new_at + 1:]:
        if not line[:1].isspace() or _STATUS.match(line.strip()):
            break
        new_lines.append(line)
    fields = {
        'old': _join(old_lines),
        'new': _join(new_lines),
        'redex': _join(lines[redex_at:arrow]),
        'contractum': _join(lines[arrow + 1:new_at]),
    }
    if not all(fields.values()):
        raise ValueError('incomplete equation: empty whole term or redex')
    header = _header(lines[:old_at])
    label = _LABEL.search(header)
    return dict(fields, label=int(label[1]) if label else None,
                equation=header, substitution=_substitutions(lines[:old_at]),
                trial_id=None, children=[], conditions=[], context_trial=None,
                context_condition=None)



def _compact_equation(lines):
    """Body-off equations print a label, redex, arrow, and contractum only."""
    try:
        arrow = lines.index('--->', 1)
    except ValueError:
        raise ValueError('incomplete compact equation: expected --->') from None
    contractum = []
    for line in lines[arrow + 1:]:
        if _STATUS.match(line):
            break
        contractum.append(line)
    redex, result = _join(lines[1:arrow]), _join(contractum)
    if not redex or not result:
        raise ValueError('incomplete compact equation: empty redex or contractum')
    label = _COMPACT_LABEL.fullmatch(lines[0])
    return {'label': int(label[1]) if label else None,
            'redex': redex, 'contractum': result, 'old': None, 'new': None,
            'equation': lines[0], 'substitution': {}, 'trial_id': None,
            'children': [], 'conditions': [], 'context_trial': None,
            'context_condition': None, 'compact': True}


def extract_result(text):
    """Return the last printed sorted result, joining wrapped continuation lines."""
    lines = text.splitlines()
    result = None
    for i, line in enumerate(lines):
        match = re.match(r'^result [^:]+:\s*(.*)$', line)
        if match:
            parts = [match[1]]
            for continuation in lines[i + 1:]:
                if not continuation[:1].isspace():
                    break
                parts.append(continuation)
            result = _join(parts)
    return result


def parse_trace(text, *, compact=False):
    """Return (events, diagnostics); retain only successfully committed equations.

    Malformed/truncated blocks produce diagnostics instead of fabricating events.
    Consumers requiring a complete witness must reject nonempty diagnostics.
    ``compact=True`` accepts body-off standalone sg-N/unlabeled application
    blocks, whose old/new and bindings cannot be recovered from the trace.
    Full mode continues to require Old/New and complete equation bodies.
    No Maude executable, files, or external processes are accessed.
    """
    blocks = []
    current = None
    for line in text.splitlines():
        marker = _MARKER.match(line)
        label_line = _COMPACT_LABEL.fullmatch(line) or line == '(unlabeled equation)'
        # A redex or contractum may itself be named sg-N. Inside a compact
        # application, the next label begins only after its contractum exists.
        if label_line and current is not None:
            if current[0] == 'equation':
                label_line = False
            elif current[0] == 'compact equation':
                payload = current[1]
                label_line = ('--->' in payload
                              and bool(_join(payload[payload.index('--->') + 1:])))
        if marker:
            current = [marker[1], []]
            blocks.append(current)
        elif label_line:
            current = ['compact equation', [line]]
            blocks.append(current)
        elif current is not None:
            current[1].append(line)
    roots = []
    stack = []
    diagnostics = []

    def attach(event):
        if not stack:
            roots.append(event)
        else:
            parent = stack[-1]
            fragment = parent['active']
            if fragment is None or fragment['status'] != 'solving':
                diagnostics.append('equation outside an active condition in trial #'
                                   + str(parent['id']))
                parent['invalid'] = True
                return
            event['context_trial'] = parent['id']
            event['context_condition'] = len(parent['conditions']) - 1
            fragment['events'].append(event)

    for marker, lines in blocks:
        trial = re.fullmatch(r'trial #(\d+)', marker)
        close = re.fullmatch(r'(success|failure) #(\d+)', marker)
        fragment_marker = re.fullmatch(
            r'(solving|re-solving|success for|failure for) condition fragment', marker)
        if trial:
            stack.append({'id': int(trial[1]), 'equation': _header(lines),
                          'initial_substitution': _substitutions(lines),
                          'conditions': [], 'active': None, 'active_index': None,
                          'success': False,
                          'invalid': False})
        elif close:
            if not stack or stack[-1]['id'] != int(close[2]):
                diagnostics.append('unmatched ' + marker)
                if stack:
                    stack[-1]['invalid'] = True
                continue
            frame = stack[-1]
            if close[1] == 'failure':
                stack.pop()  # All successful descendants and bindings roll back.
            else:
                frame['success'] = True  # The following equation commits it.
                if any(c['status'] != 'success' for c in frame['conditions']):
                    diagnostics.append('unfinished conditions in ' + marker)
                    frame['invalid'] = True
        elif fragment_marker:
            if not stack:
                diagnostics.append('condition fragment without trial: ' + marker)
                continue
            frame = stack[-1]
            action = fragment_marker[1]
            expression = _expression(lines)
            if action in ('solving', 're-solving'):
                if action == 're-solving':
                    # Maude requests another solution from the fragment BEFORE
                    # the one that just failed. Identical printed expressions
                    # can occupy several positions, so text is only a protocol
                    # check, never the identity used for backtracking.
                    cursor = frame['active_index']
                    previous = None if cursor is None else cursor - 1
                    if (previous is None or previous < 0
                            or frame['active']['status'] != 'failure'):
                        diagnostics.append('re-solving without failed successor in trial #'
                                           + str(frame['id']))
                        frame['invalid'] = True
                        continue
                    if frame['conditions'][previous]['expression'] != expression:
                        diagnostics.append('re-solving previous condition mismatch in trial #'
                                           + str(frame['id']))
                        frame['invalid'] = True
                        continue
                    # Retrying that position rolls back its old attempt plus
                    # every later fragment's events and bindings.
                    del frame['conditions'][previous:]
                frame['active_index'] = len(frame['conditions'])
                fragment = {'expression': expression, 'status': 'solving',
                            'events': [], 'substitution': {}}
                frame['conditions'].append(fragment)
                frame['active'] = fragment
            else:
                fragment = frame['active']
                if fragment is None or fragment['expression'] != expression:
                    diagnostics.append('unmatched condition completion in trial #'
                                       + str(frame['id']))
                    frame['invalid'] = True
                    continue
                fragment['status'] = 'success' if action == 'success for' else 'failure'
                fragment['substitution'] = _substitutions(lines)
                if action == 'failure for':
                    fragment['events'].clear()
                    fragment['substitution'].clear()
        elif marker in ('equation', 'compact equation'):
            if marker == 'compact equation' and not compact:
                diagnostics.append('compact equation requires compact=True')
                if stack:
                    stack[-1]['invalid'] = True
                continue
            try:
                event = (_compact_equation(lines) if marker == 'compact equation'
                         else _equation(lines))
            except ValueError as error:
                diagnostics.append(str(error))
                if stack:
                    stack[-1]['invalid'] = True
                continue
            if stack and stack[-1]['success']:
                frame = stack.pop()
                if event.get('compact'):
                    expected = _LABEL.search(frame['equation'])
                    expected = int(expected[1]) if expected else None
                    same_equation = expected == event['label']
                else:
                    same_equation = frame['equation'] == event['equation']
                if not same_equation:
                    diagnostics.append('successful trial equation mismatch #'
                                       + str(frame['id']))
                    continue
                if frame['invalid']:
                    continue
                event['trial_id'] = frame['id']
                event['conditions'] = frame['conditions']
                event['initial_substitution'] = frame['initial_substitution']
                event['children'] = [child for c in frame['conditions']
                                     for child in c['events']]
            elif event['equation'].startswith('ceq '):
                diagnostics.append('conditional equation without successful trial')
                if stack:
                    stack[-1]['invalid'] = True
                continue
            attach(event)
        else:
            diagnostics.append('unsupported trace event: ' + marker)
            if stack:
                stack[-1]['invalid'] = True
    for frame in stack:
        diagnostics.append('incomplete trial #' + str(frame['id']))
    events = []

    def flatten(event):
        for child in event['children']:
            flatten(child)
        events.append(event)

    for root in roots:
        flatten(root)
    return events, diagnostics
