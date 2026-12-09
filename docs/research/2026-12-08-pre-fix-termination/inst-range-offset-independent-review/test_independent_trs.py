import unittest
try:
    import independent_trs as m
except ModuleNotFoundError:
    m=None

class IndependentTrsTests(unittest.TestCase):
    def setUp(self):
        self.assertIsNotNone(m, "Independent TRS checker not implemented yet")
    def test_parser_preserves_order_and_arity(self):
        self.assertEqual(m.parse(" f(a, g(b, c)) "), ("f", (("a", ()), ("g", (("b", ()), ("c", ()))))))
    def test_parser_rejects_partial_or_malformed_terms(self):
        for text in ("", "f(a) tail", "f(a,)", "f(,a)", "f(a", "a)", "f()"):
            with self.subTest(text=text), self.assertRaises(ValueError): m.parse(text)
    def test_repeated_variable_requires_equal_subterms(self):
        lhs=m.parse("f(x,x)");rhs=m.parse("x")
        value,subst=m.apply_at(m.parse("f(a,a)"),lhs,rhs,{"x"},[])
        self.assertEqual(value,("a",()));self.assertEqual(subst,{"x":("a",())})
        with self.assertRaises(ValueError):m.apply_at(m.parse("f(a,b)"),lhs,rhs,{"x"},[])
    def test_deep_rewrite_preserves_siblings(self):
        value,subst=m.apply_at(m.parse("pair(left,box(f(a)))"),m.parse("f(x)"),m.parse("g(x)"),{"x"},[1,0])
        self.assertEqual(m.render(value),"pair(left, box(g(a)))")
        self.assertEqual(subst,{"x":("a",())})
    def test_invalid_positions_rejected(self):
        for pos in ([-1],[2],[True],[0,0]):
            with self.subTest(pos=pos),self.assertRaises(ValueError):m.apply_at(m.parse("f(a)"),m.parse("x"),m.parse("x"),{"x"},pos)
    def test_unbound_rhs_variable_rejected(self):
        with self.assertRaises(ValueError):m.apply_at(m.parse("f(a)"),m.parse("f(x)"),m.parse("y"),{"x","y"},[])
    def test_normal_form_check_sees_nested_and_later_rules(self):
        rules=[(m.parse("z"),m.parse("q")),(m.parse("a"),m.parse("b"))]
        self.assertFalse(m.is_normal(m.parse("pair(done,box(a))"),set(),rules))
        self.assertTrue(m.is_normal(m.parse("pair(done,box(b))"),set(),rules))
    def test_step_rejects_forged_record_or_broken_chain(self):
        rules=[(m.parse("f(x)"),m.parse("g(x)"))];t=m.parse("f(a)")
        good={"rule":1,"source_line":7,"position":[],"before":"f(a)","after":"g(a)","substitution":{"x":"a"}}
        self.assertEqual(m.render(m.verify_step(t,good,{"x"},rules,[7])),"g(a)")
        for key,value in (("before","f(b)"),("after","g(b)"),("substitution",{"x":"b"}),("source_line",8),("rule",0),("rule",True)):
            bad=dict(good);bad[key]=value
            with self.subTest(key=key,value=value),self.assertRaises(ValueError):m.verify_step(t,bad,{"x"},rules,[7])
    def test_step_rejects_non_ground_terms(self):
        rules=[(m.parse("f(x)"),m.parse("g(x)"))]
        step={"rule":1,"source_line":7,"position":[],"before":"f(x)","after":"g(x)","substitution":{"x":"x"}}
        with self.assertRaises(ValueError):m.verify_step(m.parse("f(x)"),step,{"x"},rules,[7])

if __name__=="__main__":unittest.main(verbosity=2)
