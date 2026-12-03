"""Small literal Maude fixtures; no Maude process or solver is started."""
import unittest

try:
    import trs_sorted_trace as parser
except ModuleNotFoundError:
    parser = None


INNER = """*********** equation
eq [sg-7] : g(a) = b .
empty substitution
Old: g(a)
g(a)
--->
b
New: b
"""

OUTER_START = """*********** trial #2
ceq [sg-9] : f(X:S) = Y:S if Y:S := g(X:S) /\\ Y:S = b .
X:S --> a
Y:S --> (unbound)
*********** solving condition fragment
Y:S := g(X:S)
"""

OUTER_END = """*********** success for condition fragment
Y:S := g(X:S)
X:S --> a
Y:S --> b
*********** solving condition fragment
Y:S = b
*********** success for condition fragment
Y:S = b
X:S --> a
Y:S --> b
*********** success #2
*********** equation
ceq [sg-9] : f(X:S) = Y:S if Y:S := g(X:S) /\\ Y:S = b .
X:S --> a
Y:S --> b
Old: wrap(f(a))
f(a)
--->
b
New: wrap(b)
rewrites: 2 in 0ms cpu (0ms real)
result S: wrap(b)
Bye.
"""


class SortedTraceTest(unittest.TestCase):
    def setUp(self):
        self.assertIsNotNone(parser, 'trace parser is not implemented')

    def test_successful_parent_commits_children_then_application(self):
        events, diagnostics = parser.parse_trace(OUTER_START + INNER + OUTER_END)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['label'] for event in events], [7, 9])
        outer = events[-1]
        self.assertEqual((outer['old'], outer['new']), ('wrap(f(a))', 'wrap(b)'))
        self.assertEqual((outer['redex'], outer['contractum']), ('f(a)', 'b'))
        self.assertEqual(outer['substitution'], {'X:S': 'a', 'Y:S': 'b'})
        self.assertEqual(outer['trial_id'], 2)
        self.assertEqual(outer['children'][0]['label'], 7)
        self.assertEqual(outer['conditions'][0]['substitution']['Y:S'], 'b')
        self.assertEqual(parser.extract_result(OUTER_END), 'wrap(b)')

    def test_failure_rolls_back_successful_child_and_all_bindings(self):
        failed = OUTER_START + INNER + """*********** success for condition fragment
Y:S := g(X:S)
X:S --> a
Y:S --> b
*********** solving condition fragment
Y:S = b
*********** failure for condition fragment
Y:S = b
*********** re-solving condition fragment
Y:S := g(X:S)
*********** failure for condition fragment
Y:S := g(X:S)
*********** failure #2
"""
        fallback = """*********** equation
eq : f(X:S) = c [owise] .
X:S --> a
Old: wrap(f(a))
f(a)
--->
c
New: wrap(c)
result S: wrap(c)
"""
        events, diagnostics = parser.parse_trace(failed + fallback)
        self.assertEqual(diagnostics, [])
        self.assertEqual(len(events), 1)
        self.assertIsNone(events[0]['label'])
        self.assertEqual(events[0]['substitution'], {'X:S': 'a'})
        self.assertEqual(events[0]['children'], [])

    def test_nested_failed_trial_cannot_contaminate_parent_success(self):
        nested = """*********** trial #3
ceq [sg-6] : g(X:S) = c if a = c .
X:S --> a
*********** solving condition fragment
a = c
""" + INNER + """*********** failure for condition fragment
a = c
*********** failure #3
"""
        events, diagnostics = parser.parse_trace(OUTER_START + nested + INNER + OUTER_END)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['label'] for event in events], [7, 9])
        self.assertEqual(len(events[-1]['conditions'][0]['events']), 1)

    def test_conditional_success_marker_precedes_equation(self):
        conditional_inner = """*********** trial #4
ceq [sg-7] : g(X:S) = b if X:S = a .
X:S --> a
*********** solving condition fragment
X:S = a
*********** success for condition fragment
X:S = a
X:S --> a
*********** success #4
*********** equation
ceq [sg-7] : g(X:S) = b if X:S = a .
X:S --> a
Old: g(a)
g(a)
--->
b
New: b
"""
        events, diagnostics = parser.parse_trace(OUTER_START + conditional_inner + OUTER_END)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['trial_id'] for event in events], [4, 2])
        self.assertEqual(events[0]['context_trial'], 2)

    def test_successful_retry_discards_first_attempt_events_and_bindings(self):
        first = OUTER_START + INNER + """*********** success for condition fragment
Y:S := g(X:S)
X:S --> a
Y:S --> b
*********** solving condition fragment
Y:S = b
*********** failure for condition fragment
Y:S = b
*********** re-solving condition fragment
Y:S := g(X:S)
"""
        replacement = INNER.replace('[sg-7]', '[sg-8]')
        events, diagnostics = parser.parse_trace(first + replacement + OUTER_END)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['label'] for event in events], [8, 9])
        self.assertEqual(len(events[-1]['conditions']), 2)
        self.assertEqual(events[-1]['children'][0]['label'], 8)

    def test_duplicate_condition_retry_uses_previous_attempt_position(self):
        # Two identical printed fragments have different attempt positions.
        # Failure at position 1 backtracks to position 0, discarding BOTH old
        # attempts; expression lookup would incorrectly retain the first child.
        header = ('ceq [sg-9] : f(X:S) = Y:S if '
                  'Y:S := g(X:S) /\\ Y:S := g(X:S) .\n')
        solving = '*********** solving condition fragment\nY:S := g(X:S)\n'
        success = ('*********** success for condition fragment\n'
                   'Y:S := g(X:S)\nX:S --> a\nY:S --> b\n')
        failure = ('*********** failure for condition fragment\n'
                   'Y:S := g(X:S)\n')
        trace = ('*********** trial #2\n' + header
                 + 'X:S --> a\nY:S --> (unbound)\n'
                 + solving + INNER + success + solving + failure
                 + '*********** re-solving condition fragment\nY:S := g(X:S)\n'
                 + INNER.replace('[sg-7]', '[sg-8]') + success
                 + solving + INNER.replace('[sg-7]', '[sg-10]') + success
                 + '*********** success #2\n*********** equation\n' + header
                 + 'X:S --> a\nY:S --> b\nOld: wrap(f(a))\nf(a)\n--->\nb\n'
                 + 'New: wrap(b)\nresult S: wrap(b)\n')
        events, diagnostics = parser.parse_trace(trace)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['label'] for event in events], [8, 10, 9])
        self.assertEqual(len(events[-1]['conditions']), 2)
        self.assertEqual([event['label'] for event in events[-1]['children']], [8, 10])
        self.assertEqual([event['context_condition'] for event in events[:-1]], [0, 1])

    def test_successful_trial_cannot_commit_a_different_equation(self):
        trace = OUTER_START + INNER + OUTER_END.replace('[sg-9]', '[sg-10]')
        events, diagnostics = parser.parse_trace(trace)
        self.assertEqual(events, [])
        self.assertTrue(any('mismatch' in item for item in diagnostics))

    def test_truncated_trial_discards_its_children(self):
        events, diagnostics = parser.parse_trace(INNER + OUTER_START + INNER)
        self.assertEqual([event['label'] for event in events], [7])
        self.assertTrue(any('incomplete' in item for item in diagnostics))
        events, diagnostics = parser.parse_trace(OUTER_START + INNER + '*********** success #2\n')
        self.assertEqual(events, [])
        self.assertTrue(diagnostics)

    def test_truncated_equation_is_not_a_committed_event(self):
        events, diagnostics = parser.parse_trace(INNER.split('New:')[0])
        self.assertEqual(events, [])
        self.assertTrue(diagnostics)

    def test_explicit_compact_mode_parses_body_off_and_unlabeled_events(self):
        trace = """*********** trial #1
ceq [sg-2] : f(X:S) = Y:S if Y:S := g(X:S) /\\ Y:S = b .
*********** solving condition fragment
Y:S := g(X:S)
(unlabeled equation)
g(a)
--->
b
*********** success for condition fragment
Y:S := g(X:S)
*********** solving condition fragment
Y:S = b
*********** success for condition fragment
Y:S = b
*********** success #1
sg-2
f(a)
--->
b
sg-5
wrap(b)
--->
c
rewrites: 3 in 0ms cpu
result S: c
"""
        events, diagnostics = parser.parse_trace(trace, compact=True)
        self.assertEqual(diagnostics, [])
        self.assertEqual([event['label'] for event in events], [None, 2, 5])
        self.assertEqual([event['redex'] for event in events], ['g(a)', 'f(a)', 'wrap(b)'])
        self.assertEqual([event['contractum'] for event in events], ['b', 'b', 'c'])
        self.assertIsNone(events[1]['old'])
        self.assertIsNone(events[1]['new'])
        self.assertEqual(events[1]['substitution'], {})
        self.assertEqual(events[1]['children'][0]['context_trial'], 1)
        self.assertEqual(parser.extract_result(trace), 'c')

    def test_compact_failed_parent_rolls_back_nested_equations(self):
        trace = """*********** trial #1
ceq [sg-2] : f(X:S) = c if Y:S := g(X:S) /\\ Y:S = c .
*********** solving condition fragment
Y:S := g(X:S)
sg-4
g(a)
--->
b
*********** success for condition fragment
Y:S := g(X:S)
*********** solving condition fragment
Y:S = c
*********** failure for condition fragment
Y:S = c
*********** re-solving condition fragment
Y:S := g(X:S)
*********** failure for condition fragment
Y:S := g(X:S)
*********** failure #1
(unlabeled equation)
f(a)
--->
b
result S: b
"""
        events, diagnostics = parser.parse_trace(trace, compact=True)
        self.assertEqual(diagnostics, [])
        self.assertEqual(len(events), 1)
        self.assertIsNone(events[0]['label'])
        self.assertEqual(events[0]['redex'], 'f(a)')
        self.assertEqual(events[0]['children'], [])

    def test_full_mode_rejects_body_off_and_missing_whole_terms(self):
        compact = 'sg-1\nf(a)\n--->\nb\nresult S: b\n'
        events, diagnostics = parser.parse_trace(compact)
        self.assertEqual(events, [])
        self.assertTrue(diagnostics)
        events, diagnostics = parser.parse_trace(compact, compact=True)
        self.assertEqual(diagnostics, [])
        self.assertEqual(events[0]['label'], 1)
        body_on = '*********** equation\neq [sg-1] : f(a) = b .\nf(a)\n--->\nb\n'
        events, diagnostics = parser.parse_trace(body_on)
        self.assertEqual(events, [])
        self.assertTrue(diagnostics)

    def test_compact_truncated_trial_drops_children_and_reports_diagnostic(self):
        trace = ('*********** trial #1\nceq [sg-2] : f(X:S) = b if g(X:S) = b .\n'
                 '*********** solving condition fragment\ng(X:S) = b\n'
                 'sg-1\ng(a)\n--->\nb\n')
        events, diagnostics = parser.parse_trace(trace, compact=True)
        self.assertEqual(events, [])
        self.assertTrue(any('incomplete trial' in item for item in diagnostics))
        events, diagnostics = parser.parse_trace('sg-1\nf(a)\n--->\n', compact=True)
        self.assertEqual(events, [])
        self.assertTrue(diagnostics)

    def test_multiline_terms_substitution_and_sorted_result(self):
        trace = """*********** equation
eq [sg-1] : f(X:S) = b .
X:S --> cons(a,
    nil)
Old: wrap(
    f(cons(a, nil)))
f(cons(a,
    nil))
--->
b
New: wrap(b)
rewrites: 1 in 0ms cpu
result S: tuple(b,
    cons(a, nil))
Bye.
"""
        events, diagnostics = parser.parse_trace(trace)
        self.assertEqual(diagnostics, [])
        self.assertEqual(events[0]['substitution'], {'X:S': 'cons(a, nil)'})
        self.assertEqual(events[0]['old'], 'wrap( f(cons(a, nil)))')
        self.assertEqual(events[0]['redex'], 'f(cons(a, nil))')
        self.assertEqual(parser.extract_result(trace), 'tuple(b, cons(a, nil))')
        self.assertIsNone(parser.extract_result(INNER))


if __name__ == '__main__':
    unittest.main()
