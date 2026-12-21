"""Numerical check of PivotInequality as it is written in AE17DGammaUnique.lean. Not a proof.

Shape derivatives are central differences at 520 digits. Fewer digits give false violations
for u above about 4.6, where the upper tail falls below the difference error.
Usage: python3 pivot_check.py SEED   (odd seeds sample only u > 4.5; about 45 seconds)
"""
from mpmath import mp,mpf,gammainc,exp,gamma,psi,quad
import random
import sys
import time
mp.dps=520; random.seed(int(sys.argv[1])); h=mpf(10)**-150
def P(a,u):
    y=exp(u)
    # lower series, all terms positive, avoids cancellation
    t=1/a; s=t; k=0
    while t>s*mpf(10)**-515: k+=1; t*=y/(a+k); s+=t
    return s*exp(a*u-y)/gamma(a)
def parts(a,u):
    p,m,z=P(a+h,u),P(a-h,u),P(a,u); return (p-m)/(2*h),(p-2*z+m)/h**2
t0=time.time(); bad=n=0; worst=mpf('inf')
while time.time()-t0<45:
    a=mpf(10)**random.uniform(-1.7,1.5); c=mpf(random.uniform(-6,5.2)); u=c+random.choice([-1,1])*mpf(10)**random.uniform(-2,.9)
    if u>5.7 or (int(sys.argv[1])%2 and u<4.5): continue
    f=lambda w: exp(a*w-exp(w))/gamma(a)
    c1,c2=parts(a,c); u1,u2=parts(a,u); ps=psi(0,a); tr=psi(1,a)
    v=-c1/f(c)
    D1=lambda w,s1:s1+v*f(w)
    D2=lambda w,s2:s2+2*v*f(w)*(w-ps)+v*v*f(w)*(a-exp(w))
    sc=lambda w:w-ps+v*(a-exp(w))
    R=D2(c,c2)/f(c); L=(sc(c)**2-tr+2*v-v*v*exp(c)-R*(a-exp(c)))/sc(c)
    bd=tr-2*v+v*v*exp(u)+L*sc(u)+R*(a-exp(u))
    rem=D2(u,u2)-L*D1(u,u1)-R*f(u)
    d=D1(u,u1); m=bd-(sc(u)-rem/d)**2; n+=1; bad+= not m>0; worst=min(worst,m/bd)
    if not m>0: print('BAD',mp.nstr(a,6),mp.nstr(c,6),mp.nstr(u,6),mp.nstr(m,6))
assert n and not bad
print('points',n,'violations',bad,'smallest relative margin',mp.nstr(worst,4))
