"""Reporting rules for memory outcomes and keyed measurement replacement."""
import unittest
from evaluation_results import MEMORY_LIMIT_BYTES, reported_verdict, merge_results


class EvaluationResultsTest(unittest.TestCase):
    def test_memory_limit_includes_exact_boundary(self):
        for verdict in ('TIMEOUT', 'MAYBE', 'ERROR'):
            self.assertEqual(reported_verdict(dict(verdict=verdict, peak_rss_bytes=MEMORY_LIMIT_BYTES)), 'MEMORY_LIMIT')
            self.assertEqual(reported_verdict(dict(verdict=verdict, peak_rss_bytes=MEMORY_LIMIT_BYTES-1)), verdict)

    def test_legacy_memory_cancellation_and_missing_rss(self):
        self.assertEqual(reported_verdict(dict(verdict='RESOURCE_LIMIT', peak_rss_bytes=1)), 'MEMORY_LIMIT')
        self.assertEqual(reported_verdict(dict(verdict='TIMEOUT', peak_rss_bytes='None')), 'TIMEOUT')
        self.assertEqual(reported_verdict(dict(verdict='YES', peak_rss_bytes=10)), 'YES')

    def test_replacement_preserves_unaffected_pair(self):
        base=[dict(symbol='a',tool='x',verdict='RESOURCE_LIMIT'),dict(symbol='b',tool='x',verdict='YES')]
        update=[dict(symbol='a',tool='x',verdict='TIMEOUT')]
        self.assertEqual(merge_results(base,update),[update[0],base[1]])
        self.assertEqual(base[0]['verdict'],'RESOURCE_LIMIT')

    def test_duplicate_or_unknown_pair_rejected(self):
        row=dict(symbol='a',tool='x',verdict='TIMEOUT')
        for base,updates in [([row,row],[]),([row],[row,row]),([row],[dict(row,symbol='unknown')])]:
            with self.assertRaises(ValueError):merge_results(base,updates)


class PublishedSnapshotTest(unittest.TestCase):
    def test_complete_merged_snapshot_and_memory_overrides(self):
        import csv,json
        from pathlib import Path
        root=Path(__file__).resolve().parents[1]/'data/evaluation-2026-12-15'
        with (root/'termination/termination.tsv').open() as f:rows=list(csv.DictReader(f,delimiter='\t'))
        keyed={(r['symbol'],r['tool']):r for r in rows}
        self.assertEqual(len(rows),6120)
        self.assertEqual(len(keyed),6120)
        for symbol in ('$chain_casts_recordTypeIR','$chain_casts_recordTypeIR_default'):
            row=keyed[symbol,'natt']
            self.assertEqual(row['verdict'],'MEMORY_LIMIT')
            self.assertEqual(row['recorded_verdict'],'TIMEOUT')
        self.assertFalse(any(r['verdict']=='RESOURCE_LIMIT' for r in rows))
        meta=json.loads((root/'termination/metadata.json').read_text())
        self.assertEqual((meta['completed_repair_pairs'],meta['pending_repair_pairs']),(14,0))
        self.assertEqual(keyed['$cast_op','natt']['verdict'],'MEMORY_LIMIT')
        self.assertEqual(keyed['$cast_op','natt']['recorded_verdict'],'RESOURCE_LIMIT')
        self.assertTrue(all(r['verdict']=='MEMORY_LIMIT' for r in rows if int(r['peak_rss_bytes'])>=MEMORY_LIMIT_BYTES))
        # Figure 5 counts YES or MAYBE; the text cites these counts.
        kinds=json.loads((root/'termination/verification-figures.json').read_text())['kinds']
        self.assertEqual([(kinds[k]['answered_at_seconds']['60'],kinds[k]['answered_at_seconds']['1800']) for k in ('function','relation')],[(701,785),(28,71)])
        self.assertEqual([kinds[k]['at_seconds']['60'] for k in ('function','relation')],[606,17])
        groups=json.loads((root/'confluence/groups.json').read_text())
        members=[s for values in groups.values() for s in values]
        self.assertEqual(len(groups),766)
        self.assertEqual(len(members),868)
        self.assertEqual(len(set(members)),868)
        self.assertNotIn('ExternFunctionCall_eval_lctk',members)
        self.assertIn('ExternMethod_inst',members)
        with (root/'confluence/definition-outcomes.tsv').open() as f:outcomes=list(csv.DictReader(f,delimiter='\t'))
        from collections import Counter
        self.assertEqual(Counter(r['verdict'] for r in outcomes),{'YES':302,'MAYBE':96,'TIMEOUT':465,'MEMORY_LIMIT':5})

        pairs=json.loads((root/'confluence/critical-pair-counts.json').read_text())
        self.assertEqual(pairs['counts'],dict(jobs=93,with_pending_pairs=93,pairs=303))


    def test_confluence_renderer_preserves_original_verdict(self):
        import contextlib, csv, io, shutil, tempfile
        from pathlib import Path
        import render_confluence_figures
        source=Path(__file__).resolve().parents[1]/'data/evaluation-2026-12-15/confluence'
        with tempfile.TemporaryDirectory() as tmp:
            target=Path(tmp)/'confluence'
            shutil.copytree(source,target)
            with contextlib.redirect_stdout(io.StringIO()):render_confluence_figures.main(target)
            with (target/'definition-outcomes.tsv').open() as f:rows=list(csv.DictReader(f,delimiter='\t'))
            memory=[r for r in rows if r['verdict']=='MEMORY_LIMIT']
            self.assertEqual(len(memory),5)
            self.assertEqual({r['recorded_verdict'] for r in memory},{'RESOURCE_LIMIT'})


if __name__=='__main__':unittest.main()
