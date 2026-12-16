"""Symbolic check of both profile turns in the Huber cutoff proof."""
import sympy as S

y, r, D = S.symbols('y r D', positive=True)
h = 1/(y+r)
Q = 1-y*h


def derivative(expr):
    return S.factor(expr.diff(y)+expr.diff(r)*r*(1-y-r)/(2*y))


assert S.cancel(derivative(Q)+Q*(1+h)/2) == 0
assert S.cancel(2*y*derivative(h)-Q+(2-Q)*h) == 0
assert S.cancel(2*S.sqrt(y)*derivative(D*S.sqrt(y)+Q/S.sqrt(y))
                - D + Q*(1+h+1/y)) == 0
dh = derivative(h)
g = h+y*dh/(2+y**2*dh)
turn = 1/(y*S.sqrt(h-D))-S.sqrt(h-D)
assert S.cancel(derivative(turn)*2*y**2*(h-D)**S.Rational(3, 2)
                - (D-g)*(2+y*y*dh)) == 0
den = 2*y*(r+y)**2*(r*r*y+4*r*r+r*y*y+7*r*y+2*y*y)**2
poly = sum(c*y**i for i, c in enumerate([
    12*r**4*(r-1),
    2*r**3*(r**2+18*r-33),
    r**2*(r**3+r**2+15*r-125),
    r*(3*r**3-16*r**2-45*r-96),
    3*r**3-31*r**2-48*r-24,
    r**2-20*r-12,
    -4,
]))
assert S.cancel(derivative(g)*den - r*poly) == 0
print('Huber turn derivatives and polynomial coefficients checked')
