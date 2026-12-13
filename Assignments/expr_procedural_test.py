import unittest
from expr_procedural import *

class TestExpr(unittest.TestCase):
    # Basic test cases covering rules related to 0 and 1
    def test_simplify_zero_add_var(self):
        expr = Add(Num(0), Var("x"))
        self.assertEqual(to_string(simplify(expr)), "x")
    
    def test_simplify_var_add_zero(self):
        expr = Add(Var("x"), Num(0))
        self.assertEqual(to_string(simplify(expr)), "x")

    def test_simplify_one_mul_var(self):
        expr = Mul(Num(1), Var("x"))
        self.assertEqual(to_string(simplify(expr)), "x")

    def test_simplify_var_mul_one(self):
        expr = Mul(Var("x"), Num(1))
        self.assertEqual(to_string(simplify(expr)), "x")
    
    def test_simplify_zero_mul_var(self):
        expr = Mul(Num(0), Var("x"))
        self.assertEqual(to_string(simplify(expr)), "0")
    
    def test_simplify_var_mul_zero(self):
        expr = Mul(Var("x"), Num(0))
        self.assertEqual(to_string(simplify(expr)), "0")

    def test_simplify_zero_add_zero(self):
        expr = Add(Num(0), Num(0))
        self.assertEqual(to_string(simplify(expr)), "0")

    def test_simplify_zero_mul_zero(self):
        expr = Mul(Num(0), Num(0))
        self.assertEqual(to_string(simplify(expr)), "0")

    def test_simplify_one_mul_one(self):
        expr = Mul(Num(1), Num(1))
        self.assertEqual(to_string(simplify(expr)), "1")
    
    def test_simplify_zero_mul_one(self):
        expr = Mul(Num(0), Num(1))
        self.assertEqual(to_string(simplify(expr)), "0")
    
    def test_simplify_one_mul_zero(self):
        expr = Mul(Num(1), Num(0))
        self.assertEqual(to_string(simplify(expr)), "0")

    
    # Test cases where no special rule applies
    def test_simplify_num(self):
        expr = Num(4)
        self.assertEqual(to_string(simplify(expr)), "4")
    
    def test_simplify_var(self):
        expr = Var("x")
        self.assertEqual(to_string(simplify(expr)), "x")

    def test_simplify_num_add_num(self):
        expr = Add(Num(5), Num(7))
        self.assertEqual(to_string(simplify(expr)), "(5 + 7)")

    def test_simplify_num_mul_num(self):
        expr = Mul(Num(5), Num(7))
        self.assertEqual(to_string(simplify(expr)), "(5 * 7)")

    def test_simplify_var_add_var(self):
        expr = Add(Var("x"), Var("y"))
        self.assertEqual(to_string(simplify(expr)), "(x + y)")

    def test_simplify_var_mul_var(self):
        expr = Mul(Var("x"), Var("y"))
        self.assertEqual(to_string(simplify(expr)), "(x * y)")
    
    def test_simplify_expr_add_expr(self):
        expr = Add(Mul(Num(5), Num(7)), Mul(Num(4), Var("x")))
        self.assertEqual(to_string(simplify(expr)), "((5 * 7) + (4 * x))")
    

    # 
    def test_simplify_zero_add_expr(self):
        expr = Add(Num(0), Add(Num(5), Num(7)))
        self.assertEqual(to_string(simplify(expr)), "(5 + 7)")

    def test_simplify_one_mul_expr(self):
        expr = Mul(Num(1), Add(Num(5), Num(7)))
        self.assertEqual(to_string(simplify(expr)), "(5 + 7)")

    def test_simplify_zero_add_one_mul_var(self):
        expr = Add(Mul(Num(0), Var("x")), Mul(Num(1), Var("y")))
        self.assertEqual(to_string(simplify(expr)), "y")

    def test_simplify_num_mul_one_add_zero(self):
        expr = Mul(Mul(Num(2), Num(4)), Add(Num(1), Num(0)))
        self.assertEqual(to_string(simplify(expr)), "(2 * 4)")

    def test_simplify_var_add_zero_add_zero(self):
        expr = Add(Var("x"), Add(Num(0), Num(0)))
        self.assertEqual(to_string(simplify(expr)), "x")

    def test_simplify_zero_mul_var_mul_one(self):
        expr = Mul(Num(0), Mul(Var("x"), Num(1)))
        self.assertEqual(to_string(simplify(expr)), "0")
    