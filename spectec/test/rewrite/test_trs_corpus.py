import importlib.util
import pathlib
import tempfile
import unittest

path = pathlib.Path(__file__).resolve().parents[3] / 'check_diff_trs_p4.py'
spec = importlib.util.spec_from_file_location('trs_corpus', path)
corpus = importlib.util.module_from_spec(spec)
spec.loader.exec_module(corpus)

class CorpusTest(unittest.TestCase):
    def test_partial_match_is_not_complete_match(self):
        row = corpus.classify('trs-summary\tSTATE_LIMIT\ttrue\tfalse\t1\t2\t0\tOK\t10\t8\t12\t0.2', 3)
        self.assertEqual(row['status'], 'INCOMPLETE')
        self.assertEqual(row['match_found'], 'true')

    def test_different_and_decode_and_interp_remain_separate(self):
        row = corpus.classify('trs-summary\tTIME_LIMIT\ttrue\ttrue\t2\t1\t3\tERROR\t10\t8\t12\t0.2', 1)
        self.assertEqual(row['status'], 'DIFFERENT')
        self.assertEqual(row['decode_errors'], '3')
        self.assertEqual(row['interpreter'], 'ERROR')
        self.assertEqual(row['completion'], 'TIME_LIMIT')

    def test_input_errors_and_missing_output(self):
        self.assertEqual(corpus.classify('ERROR: input: syntax error', 1)['status'], 'INPUT_ERROR')
        self.assertEqual(corpus.classify('', 124)['status'], 'PROCESS_TIMEOUT')
        self.assertEqual(corpus.classify('noise', 0)['status'], 'PROCESS_ERROR')

    def test_single_and_batch_attribution(self):
        self.assertEqual(corpus.blocks('one', ['a']), {'a': 'one'})
        self.assertEqual(corpus.blocks('=== a ===\none\n=== b ===\ntwo\n', ['a','b']), {'a':'one\n','b':'two\n'})
        self.assertRaises(ValueError, corpus.blocks, '=== other ===\none\n', ['a','b'])

    def test_never_overwrite_existing_run(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = pathlib.Path(tmp) / 'run'
            path.mkdir()
            keep = path / 'results.tsv'
            keep.write_text('existing')
            self.assertRaises(FileExistsError, corpus.make_output, path)
            self.assertEqual(keep.read_text(), 'existing')

if __name__ == '__main__':
    unittest.main()
