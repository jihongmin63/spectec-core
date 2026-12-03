import unittest
from trs_guided import Engine, parse, replay, encode_trace, SearchLimit, from_json

class GuidedTests(unittest.TestCase):
    def engine(self, pairs, groups):
        return Engine([(parse(a),parse(b)) for a,b in pairs], groups)

    def test_structured_rule_encoding_preserves_punctuation_in_variables(self):
        t=from_json(["app","f",[["var","(x, y)'"],["var","x"]]])
        self.assertEqual(t.args[0].name,"?(x, y)'")
        self.assertTrue(t.args[0].variable)

    def test_nested_condition_lifting(self):
        e=self.engine([('f(?x)','u1(g(?x),?x)'),('u1(b,?x)','ok'),('g(?x)','u2(h(?x),?x)'),('u2(b,?x)','b'),('h(a)','b')],[(0,2),(2,2),(4,1)])
        w=e.find(parse('wrap(f(a))'),parse('wrap(ok)'),timeout=1,max_states=1000)
        self.assertEqual(replay(e.rules,parse('wrap(f(a))'),w.trace),parse('wrap(ok)'))
        self.assertIn((4,(0,0,0)),w.trace)

    def test_backtrack_discards_bindings_and_steps(self):
        e=self.engine([('f','u1(g)'),('u1(?x)','u2(check(?x),?x)'),('u2(yes,?x)','result(?x)'),('g','bad'),('g','good'),('check(good)','yes')],[(0,3),(3,1),(4,1),(5,1)])
        w=e.find(parse('f'),parse('result(good)'),timeout=1,max_states=1000)
        self.assertEqual(replay(e.rules,parse('f'),w.trace),parse('result(good)'))
        self.assertNotIn(3,[r for r,p in w.trace])
        self.assertIn(4,[r for r,p in w.trace])

    def test_consumer_sees_defined_pattern_at_step_zero_and_intermediate(self):
        e=self.engine([('f','u1(g)'),('u1(len(nil))','ok'),('g','len(nil)'),('len(nil)','zero')],[(0,2),(2,1),(3,1)])
        w=e.find(parse('f'),parse('ok'),timeout=1,max_states=1000)
        self.assertEqual(w.trace,[(0,()),(2,(0,)),(1,())])
        e=self.engine([('f','u1(len(nil))'),('u1(len(nil))','ok'),('len(nil)','zero')],[(0,2),(2,1)])
        self.assertEqual(e.find(parse('f'),parse('ok'),timeout=1,max_states=1000).trace,[(0,()),(1,())])

    def test_joinability_is_not_directed_match(self):
        e=self.engine([('f','u1(a)'),('u1(b)','ok'),('a','c'),('b','c')],[(0,2),(2,1),(3,1)])
        self.assertIsNone(e.find(parse('f'),parse('ok'),timeout=1,max_states=1000))
        self.assertTrue(e.obligations)

    def test_trace_tampering_and_outside_rule_are_rejected(self):
        e=self.engine([('f','ok')],[(0,1)])
        with self.assertRaises(ValueError): replay(e.rules,parse('f'),[(1,())])
        with self.assertRaises(ValueError): replay(e.rules,parse('f'),[(0,(0,))])
        with self.assertRaises(ValueError): replay(e.rules,parse('other'),[(0,())])

    def test_rule_hint_is_not_authority(self):
        e=self.engine([('f','bad')],[(0,1)])
        e.hints={parse('f'):[99]}
        self.assertIsNone(e.find(parse('f'),parse('ok'),timeout=1,max_states=1000))

    def test_different_constructor_observation_has_its_own_witness(self):
        e=self.engine([('f','other'),('f','ok')],[(0,1),(1,1)])
        w=e.find(parse('f'),parse('ok'),timeout=1,max_states=100)
        self.assertEqual(w.term,parse('ok'))
        self.assertEqual(len(e.different_forms),1)
        self.assertEqual(replay(e.rules,parse('f'),e.different_forms[0].trace),parse('other'))

    def test_limit_is_not_failure_cache(self):
        e=self.engine([('f','g'),('g','ok')],[(0,1),(1,1)])
        with self.assertRaises(SearchLimit): e.find(parse('f'),parse('ok'),timeout=1,max_states=1)
        self.assertIsNotNone(e.find(parse('f'),parse('ok'),timeout=1,max_states=100))

if __name__=='__main__': unittest.main()
