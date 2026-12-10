"""Tests for the execution-validation harness: classify.py's statuses (the
interpreter cases come from real `p4 typecheck --color never` output) and an
end-to-end run of check_diff_p4.sh against a stand-in spectecx."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import classify as c  # noqa: E402

PASS_OUT = '''warning[elab/relation-missing-rules]: relation ExternFunctionCall_eval_lctk has no rules defined
warning: unknown hint tag "testgen_ignore"
Typechecker succeeded
'''
# A missing file (or include): cc1 fails, an empty program typechecks.
PREPROCESS_OUT = '''cc1: fatal error: /nonexistent.p4: No such file or directory
compilation terminated.
warning: unknown hint tag "testgen_ignore"
Typechecker succeeded
'''
REJECT_OUT = '''error: invocation of relation Program_ok failed
  --> specs/5-typing/5.11-typing-declaration.spectec:1161:6
     |
1161 |   -- Decls_ok: TC_0 |- declaration* : TC_1 declarationIR*
'''
SYNTAX_OUT = '''error: syntax error
  --> /tmp/syntax.p4:1:12
'''
LEXER_OUT = '''Uncaught exception:
  Frontend_p4__Lexer.Error("signed integers must have width at least 2")
'''


class InterpreterStatusTest(unittest.TestCase):
    def test_statuses_from_real_output(self):
        self.assertEqual(c.classify_interp(0, PASS_OUT), 'PASS')
        self.assertEqual(c.classify_interp(1, REJECT_OUT), 'REJECT')
        self.assertEqual(c.classify_interp(1, SYNTAX_OUT), 'PARSE_ERROR')
        self.assertEqual(c.classify_interp(1, LEXER_OUT), 'PARSE_ERROR')

    def test_preprocessor_failure_is_not_a_pass(self):
        self.assertEqual(c.classify_interp(0, PREPROCESS_OUT), 'ERROR')

    def test_timeouts_and_crashes_are_unresolved_not_rejections(self):
        self.assertEqual(c.classify_interp(124, REJECT_OUT), 'TIMEOUT')
        self.assertEqual(c.classify_interp(137, ''), 'TIMEOUT')
        self.assertEqual(c.classify_interp(1, 'Uncaught exception:\n  Not_found\n'), 'ERROR')
        self.assertEqual(c.classify_interp(2, REJECT_OUT), 'ERROR')
        self.assertEqual(c.classify_interp(0, 'no verdict line\n'), 'ERROR')
        self.assertEqual(c.classify_interp(1, 'Fatal error: exception Stack_overflow\n'), 'ERROR')
        for source in ('internal', 'config'):
            self.assertEqual(c.classify_interp(1, f'error[{source}]: boom\n'), 'ERROR')
        self.assertEqual(c.classify_interp(1, 'error[task-parse]: bad value\n'), 'PARSE_ERROR')


class MaudeStatusTest(unittest.TestCase):
    def test_blocks(self):
        self.assertEqual(c.classify_maude('result: tuple(a, b)'), 'OK')
        self.assertEqual(c.classify_maude('FAIL (stuck): f(x)\n  unreduced: f'), 'STUCK')
        self.assertEqual(c.classify_maude('TIMEOUT'), 'TIMEOUT')
        self.assertEqual(c.classify_maude('ERROR: error: syntax error'), 'ERROR')
        self.assertEqual(c.classify_maude('???'), 'OTHER')

    def test_value_comparison_reads_the_last_result_line(self):
        self.assertEqual(c.classify_match('result: MATCHy(1)\nresult: MATCH'), 'MATCH')
        self.assertEqual(c.classify_match('result: t\nresult: MISMATCH\n  interp: a\n  maude:  b'), 'MISMATCH')
        self.assertEqual(c.classify_match('result: t\nresult: decode error: x'), 'DECODE_ERROR')
        self.assertEqual(c.classify_match('result: t\nresult: interp FAILED (not compared)'), 'INTERP_FAIL')
        self.assertEqual(c.classify_match('FAIL (stuck): t\nresult: not reduced (not compared)'), 'NOT_REDUCED')
        self.assertEqual(c.classify_match('TIMEOUT'), 'UNKNOWN')

    def test_batches_split_by_label_and_reject_partial_output(self):
        out = '=== b.p4 ===\nFAIL (stuck): t\n  unreduced: f\n=== a.p4 ===\nresult: x\n'
        self.assertEqual(c.classify_batch('maude', 1, out, ['a.p4', 'b.p4']), ['OK', 'STUCK'])
        self.assertIsNone(c.classify_batch('maude', 1, '=== a.p4 ===\nresult: x\n', ['a.p4', 'b.p4']))
        self.assertIsNone(c.classify_batch('maude', 124, out, ['a.p4', 'b.p4']))
        self.assertEqual(c.split_blocks('result: x\n', ['a.p4']), ['result: x\n'])
        self.assertEqual(c.classify_single('maude', 124, ''), 'TIMEOUT')
        self.assertEqual(c.classify_single('maude', 2, ''), 'ERROR')


class SummaryTest(unittest.TestCase):
    def test_populations_stay_separate(self):
        interp = {'s/ok': ('PASS', 3), 's/mm': ('PASS', 1), 's/st': ('PASS', 1), 'e/rj': ('REJECT', 2),
                  'e/rk': ('REJECT', 2), 'e/to': ('TIMEOUT', 300), 'e/pe': ('PARSE_ERROR', 1), 'e/er': ('ERROR', 1)}
        maude = {'s/ok': ('OK', 9), 's/mm': ('OK', 9), 's/st': ('STUCK', 9), 'e/rj': ('STUCK', 9),
                 'e/rk': ('OK', 9), 'e/to': ('STUCK', 9), 'e/pe': ('ERROR', 1), 'e/er': ('TIMEOUT', 300)}
        match = {'s/ok': ('MATCH', 9), 's/mm': ('MISMATCH', 9)}
        rows = c.joint_rows(list(interp), interp, maude, match)
        self.assertEqual([r['value_match'] for r in rows], ['MATCH', 'MISMATCH'] + ['-'] * 6)
        self.assertEqual(rows[0]['corpus_dir'], 's')
        s = c.summarize(rows)
        self.assertEqual(s['interp_success'], dict(checked=3, maude_ok=2, value_match=1, value_mismatch=1,
                                                   value_unresolved=0, maude_stuck=1, maude_timeout=0,
                                                   maude_error=0))
        self.assertEqual(s['interp_ordinary_rejection'], dict(checked=2, maude_stuck_agree=1, maude_ok_disagree=1,
                                                              maude_timeout=0, maude_error=0))
        self.assertEqual(s['interp_unresolved'], dict(timeout=1, parse_error=1, error=1))

    def test_spec_tree_digest_matches_sha256sum_listing(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root/'b').mkdir()
            (root/'a.spectec').write_text('A\n')
            (root/'b/c.spectec').write_text('C\n')
            listing = subprocess.run('find . -name "*.spectec" | sed "s|^./||" | sort | xargs sha256sum',
                                     shell=True, cwd=root, capture_output=True, text=True, check=True).stdout
            expected = subprocess.run(['sha256sum'], input=listing, capture_output=True, text=True).stdout.split()[0]
            self.assertEqual(c.spec_tree_sha256(root), expected)


# The stand-in launcher: behaviour is chosen by the program's file name.
FAKE = r'''#!/usr/bin/env python3
import sys, time, os
a = sys.argv[1:]
log = os.environ.get('FAKE_LOG')
if log:
    open(log, 'a').write(' '.join(a) + '\n')
if a[:2] == ['p4', 'typecheck']:
    name = os.path.basename(a[a.index('-p') + 1])
    if name.startswith('pass'):
        print('Typechecker succeeded'); sys.exit(0)
    if name.startswith('rej'):
        print('error: invocation of relation Program_ok failed'); sys.exit(1)
    if name.startswith('parse'):
        print('error: syntax error'); sys.exit(1)
    if name.startswith('slow'):
        time.sleep(30)
    print('Uncaught exception:\n  Not_found'); sys.exit(2)
assert a[:2] == ['rewrite', 'run'], a
files = [a[i + 1] for i, x in enumerate(a) if x == '--p4']
check = '--check-p4' in a
if len(files) > 1 and any('garble' in f for f in files):
    print('=== ' + files[0] + ' ===\nresult: x'); sys.exit(1)
blocks = []
for f in files:
    name = os.path.basename(f)
    if name.startswith('pass_mm'):
        body = 'result: t' + ('\nresult: MISMATCH\n  interp: a\n  maude:  b' if check else '')
    elif name.startswith('pass_st') or name.startswith('rej'):
        body = 'FAIL (stuck): t\n  unreduced: f' + ('\nresult: not reduced (not compared)' if check else '')
    elif name.startswith('pass') or name.startswith('parse'):
        body = 'result: t' + ('\nresult: MATCH' if check else '')
    else:
        body = 'ERROR: boom'
    blocks.append((f, body))
if len(blocks) == 1:
    print(blocks[0][1])
else:
    print('\n'.join('=== %s ===\n%s' % b for b in blocks))
sys.exit(0)
'''


class HarnessEndToEndTest(unittest.TestCase):
    def make_repo(self, root):
        (root/'eval/validation').mkdir(parents=True)
        for name in ('check_diff_p4.sh', 'classify.py'):
            shutil.copy2(HERE/name, root/'eval/validation'/name)
        (root/'spectec/specs/p4/0-aux').mkdir(parents=True)
        (root/'spectec/specs/p4/0-aux/a.spectec').write_text('syntax t = INT\n')
        base = root/'spectec/testdata/interp/p4/p4c'
        for d in ('includes', 'p4_16_samples', 'p4_16_errors'):
            (base/d).mkdir(parents=True)
        for name in ('pass_ok1', 'pass_ok2', 'pass_garble', 'pass_mm', 'pass_st'):
            (base/'p4_16_samples'/f'{name}.p4').write_text('')
        for name in ('rej1', 'rej2', 'parse1', 'crash1', 'slow1'):
            (base/'p4_16_errors'/f'{name}.p4').write_text('')
        (root/'spectecx').write_text(FAKE)
        (root/'spectecx').chmod(0o755)
        (root/'main.exe').write_text('binary')
        subprocess.run(['git', 'init', '-q'], cwd=root, check=True)
        subprocess.run(['git', '-c', 'user.email=t@t', '-c', 'user.name=t', 'commit', '-q', '--allow-empty',
                        '-m', 'init'], cwd=root, check=True)

    def run_harness(self, root, out):
        env = dict(os.environ, OUT_DIR=str(out), BIN=str(root/'main.exe'), ITIMEOUT='2', CHUNK='3',
                   RESCHUNK='2', FAKE_LOG=str(root/'calls.log'))
        return subprocess.run(['bash', str(root/'eval/validation/check_diff_p4.sh')], env=env,
                              capture_output=True, text=True, timeout=300)

    def test_joint_record_summary_and_resume(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.make_repo(root)
            out = root/'sweeps/validation-test'
            done = self.run_harness(root, out)
            self.assertEqual(done.returncode, 0, done.stderr)
            rows = [line.split('\t') for line in (out/'joint.tsv').read_text().splitlines()]
            self.assertEqual(rows[0], ['program', 'corpus_dir', 'interp_status', 'interp_secs',
                                       'maude_status', 'maude_secs', 'value_match'])
            by_name = {Path(r[0]).stem: r for r in rows[1:]}
            self.assertEqual(len(by_name), 10)
            self.assertEqual({k: (r[2], r[4], r[6]) for k, r in by_name.items()}, {
                'pass_ok1': ('PASS', 'OK', 'MATCH'), 'pass_ok2': ('PASS', 'OK', 'MATCH'),
                'pass_garble': ('PASS', 'OK', 'MATCH'), 'pass_mm': ('PASS', 'OK', 'MISMATCH'),
                'pass_st': ('PASS', 'STUCK', '-'), 'rej1': ('REJECT', 'STUCK', '-'),
                'rej2': ('REJECT', 'STUCK', '-'), 'parse1': ('PARSE_ERROR', 'OK', '-'),
                'crash1': ('ERROR', 'ERROR', '-'), 'slow1': ('TIMEOUT', 'ERROR', '-')})
            self.assertEqual(by_name['pass_ok1'][1], 'p4_16_samples')
            summary = json.loads((out/'summary.json').read_text())
            self.assertEqual(summary['interp_success'], dict(checked=5, maude_ok=4, value_match=3,
                                                             value_mismatch=1, value_unresolved=0,
                                                             maude_stuck=1, maude_timeout=0, maude_error=0))
            self.assertEqual(summary['interp_ordinary_rejection'], dict(checked=2, maude_stuck_agree=2,
                                                                        maude_ok_disagree=0, maude_timeout=0,
                                                                        maude_error=0))
            self.assertEqual(summary['interp_unresolved'], dict(timeout=1, parse_error=1, error=1))
            self.assertEqual(summary['spec_tree_sha256'], c.spec_tree_sha256(root/'spectec/specs/p4'))
            self.assertEqual(summary['binary_sha256'], c.file_sha256(root/'main.exe'))
            head = subprocess.run(['git', 'rev-parse', 'HEAD'], cwd=root, capture_output=True, text=True).stdout
            self.assertEqual(summary['git_commit'], head.strip())
            calls = (root/'calls.log').read_text().splitlines()
            self.assertTrue(all('--color never' in line for line in calls))
            self.assertTrue(any(line.count('--p4') == 3 for line in calls))
            self.assertTrue(any('--check-p4' in line for line in calls))

            # A rerun with the same OUT_DIR records nothing twice and runs nothing.
            (root/'calls.log').unlink()
            before = {n: (out/n).read_text() for n in ('interp.tsv', 'maude.tsv', 'match.tsv')}
            again = self.run_harness(root, out)
            self.assertEqual(again.returncode, 0, again.stderr)
            self.assertEqual({n: (out/n).read_text() for n in before}, before)
            self.assertFalse((root/'calls.log').exists())


if __name__ == '__main__':
    unittest.main()
