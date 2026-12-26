"""Independent PIG checks using the original compact-coordinate score."""
from decimal import Decimal, localcontext
from fractions import Fraction
from math import factorial
import unittest

from count_pig import _sign, shape_sign


def direct_sign(xs, cut):
    # Sum explicit polynomial coefficients instead of recurring B_m.
    with localcontext() as ctx:
        ctx.prec = 100
        mu = Decimal(sum(xs))/len(xs)
        lam = Decimal(cut.numerator)/cut.denominator
        q = 1/(1 + 2*mu*mu/lam).sqrt()
        z = lam/(mu*q)
        e = Decimal(0)
        for k in xs:
            if k < 2:
                continue
            weights = [
                Decimal(factorial(k-1+j)) /
                (factorial(j)*factorial(k-1-j)*2**j*z**j)
                for j in range(k)
            ]
            e += sum(j*w for j, w in enumerate(weights))/sum(weights)
        f = 2*mu*q/(1+q)**2 - mu + (1+q*q)/(1-q*q)*e/len(xs)
        if abs(f) < Decimal("1e-70"):
            raise ValueError("reference score too close to zero")
        return (f < 0) - (f > 0)


class PigShapeTests(unittest.TestCase):
    def test_rational_root(self):
        # At λ=21/50 and μ=21/20, z=1 and E_3=9/7.
        xs = (0,)*13 + (3,)*7
        root = Fraction(21, 50)
        step = Fraction(1, 2**300)
        self.assertEqual(shape_sign(xs, root), 0)
        self.assertEqual(shape_sign(xs, root-step), 1)
        self.assertEqual(shape_sign(xs, root+step), -1)

    def test_binary_root(self):
        # At λ=3/32 and μ=3/8, z=1/2 and E_2=2/3.
        self.assertEqual(shape_sign((0,)*13 + (2,)*3, Fraction(3, 32)), 0)

    def test_explicit_sum(self):
        for xs in ((0, 0, 2), (0, 1, 1, 4, 4), (2, 3, 8, 14),
                   (0, 1, 3, 7, 16, 29, 67), (0, 0, 256)):
            for cut in (Fraction(1, 37), Fraction(5, 3), Fraction(13),
                        Fraction(1 << 35), Fraction.from_float(0.1)):
                with self.subTest(xs=xs, cut=cut):
                    ref = direct_sign(xs, cut)
                    self.assertEqual(shape_sign(xs, cut), ref)
                    self.assertEqual(shape_sign(xs[::-1]*3, cut), ref)

    def test_integer_sign(self):
        self.assertEqual(_sign((0, 0), 5), 0)
        self.assertEqual(_sign((1, -1), 2), -1)
        self.assertEqual(_sign((-1, 1), 2), 1)
        self.assertEqual(_sign((-3, 1), 9), 0)
        self.assertEqual(_sign((2, -1), 3), 1)

    def test_domain(self):
        for xs in ((), (0, 0), (0, 2), (1, 2), (-1, 4), (1.5, 4)):
            with self.assertRaises(ValueError):
                shape_sign(xs, Fraction(1))
        for cut in (Fraction(0), Fraction(-1), 1.0):
            with self.assertRaises(ValueError):
                shape_sign((0, 3), cut)


if __name__ == "__main__":
    unittest.main()
