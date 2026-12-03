import unittest
from run_trs_guided import failure_rows, classify_validation, first_match

class DriverTests(unittest.TestCase):
    def test_sorted_output_limit_is_recorded_for_every_budget(self):
        run={'status':'OUTPUT_LIMIT','returncode':-9,'wall_seconds':4.,'peak_rss_mib':12.}
        export={'wall_seconds':3.,'peak_rss_mib':15.}
        rows=failure_rows('routing',[2,10,30],'SORTED',run,export)
        self.assertEqual([r['budget'] for r in rows],[2,10,30])
        self.assertTrue(all(r['status']=='SORTED_OUTPUT_LIMIT' and r['total_wall_seconds']==7. and r['peak_rss_mib']==15. for r in rows))
    def test_nonzero_exit_is_error_even_if_monitor_completed(self):
        rows=failure_rows('x',[2],'EXPORT',{'status':'DONE','returncode':1,'wall_seconds':1.,'peak_rss_mib':2.})
        self.assertEqual(rows[0]['status'],'EXPORT_ERROR')
    def test_raw_difference_is_compared_after_replay(self):
        self.assertEqual(classify_validation(0,0,''),'MATCH_FOUND')
        self.assertEqual(classify_validation(0,1,'error=TRS result differs from interpreter'),'DIFFERENT_FOUND')
        self.assertEqual(classify_validation(0,1,'error=cannot decode'),'VALIDATION_ERROR')
        self.assertEqual(classify_validation(1,1,'error=TRS result differs from interpreter'),'REPLAY_ERROR')
    def test_sorted_validation_failure_includes_all_prior_stages(self):
        export={'wall_seconds':3.,'peak_rss_mib':15.}
        sorted_run={'wall_seconds':5.,'peak_rss_mib':9.}
        check={'status':'DONE','returncode':1,'wall_seconds':2.,'peak_rss_mib':8.}
        row=failure_rows('x',[2],'SORTED_VALIDATION',check,export,sorted_run)[0]
        self.assertEqual(row['total_wall_seconds'],10.)
        self.assertEqual(row['sorted_seconds'],5.)
    def test_first_match_uses_discovery_of_canonically_equal_raw_alternative(self):
        comparisons=[{'status':'MATCH_FOUND','discovery_seconds':8.,'steps':90},
                     {'status':'MATCH_FOUND','discovery_seconds':2.,'steps':30},
                     {'status':'DIFFERENT_FOUND','discovery_seconds':1.,'steps':10}]
        self.assertEqual(first_match(comparisons),(2.,30))
        self.assertEqual(first_match([]),(None,None))

if __name__=='__main__': unittest.main()
