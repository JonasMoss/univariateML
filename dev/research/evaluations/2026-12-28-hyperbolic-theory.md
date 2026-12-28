# Hyperbolic likelihood, conditional optima and escape laws

[Issue #143](https://github.com/JonasMoss/univariateML/issues/143) · 2026-12-28.
This is the classical hyperbolic member $\lambda=1$ of the
[generalized hyperbolic family](../../roadmap/2026-11-30-gh-family.md).
It uses the public NIG order $(\alpha,\beta,\delta,\mu)$.
All results marked **proved** are in exact arithmetic for a nonempty
sample of finite real numbers. They do not establish floating-point error
bounds. An overbar denotes an empirical mean. The log likelihood $\ell$
below is **per observation**.

## Density and scores

Write $a=\alpha$, $b=\beta$, $d=\delta$, $y=x-\mu$,
$R=\sqrt{d^2+y^2}$, $\gamma=\sqrt{a^2-b^2}$, $z=d\gamma$ and
$r(z)=K_0(z)/K_1(z)$, with $a>|b|$ and $d>0$. Then

$$
 f(x)=\frac{\gamma}{2ad K_1(z)}\exp(-aR+by),\qquad
 \ell=\log\frac{\gamma^2}{2a}-\log(zK_1(z))-a\bar R+b\bar y.
$$

**Proved.** Put $y=d\sinh u$ and $b/a=\tanh w$. The exponent becomes
$-z\cosh(u-w)$. Integrating the even part of the Jacobian after this
shift gives $2d\cosh(w)K_1(z)$, the claimed normalizer. Since
$(z K_1(z))'=-z K_0(z)$, with $D=(2+z r(z))/\gamma^2$ the four
scores in public order are

$$
 aD-1/a-\bar R,\qquad \bar y-bD,\qquad
 \gamma r(z)-ad\,\overline{1/R},\qquad a\overline{y/R}-b .
$$

**Proved interior regularity.** On compact interior neighborhoods the
density has a uniform exponential tail and the scores are bounded by a
constant times $1+|x|$. Differentiating the square root density therefore
gives differentiability in quadratic mean by dominated convergence.
In a vanishing linear combination of the scores the two linear tail
slopes force the coefficients of the $a,b$ scores to vanish. The two
remaining scores tend to $\gamma r(z)$ and $\pm a-b$ at opposite
infinities. The other two coefficients must vanish too. Fisher
information is finite and positive definite for every interior free
subset. This local argument does not settle global attainment or justify
a numerical covariance routine.

## A compact shape chart

**Proved.** Use the tilt $\rho=b/a$, $s=\sqrt{1-\rho^2}$, and define

$$
 v=as^2,\qquad m=\mu+\frac{z\rho}{v},\qquad
 h=\frac{\sqrt{1+z}}{v},\qquad t=v(x-m),\qquad J(z)=ze^z K_1(z).
$$

Here $m$ is the mode. In the interior $(m,h,z,\rho)$ are independent
coordinates, with $h,z>0$ and $|\rho|<1$. Recover $a=v/s^2$, $b=a\rho$,
$d=zs/v$ and $\mu=m-z\rho/v$. Substitution and rationalization give

$$
 f(x)=\frac{v}{2J(z)}e^{-g},\qquad
 g=a(R-\rho y-ds)
 =\frac{\sqrt{(z+\rho t)^2+s^2t^2}-(z+\rho t)}{s^2}
 =\frac{t^2}{\sqrt{(z+\rho t)^2+s^2t^2}+z+\rho t}.
$$

The difference form avoids cancellation for $z+\rho t<0$, and the
fraction is useful otherwise. In the original coordinates, the same
rationalization gives $R-\rho y-ds=(s y-\rho d)^2/(R+\rho y+ds)$.

Two integral representations are useful. Substitute $u=z\sinh w$ in
the integral for $K_1$, then put $p=\sqrt{u^2+z^2}-z$ and integrate by
parts. This gives

$$
 J(z)=\int_0^\infty e^{z-\sqrt{z^2+u^2}}\,du
 =\int_0^\infty e^{-p}\sqrt{p^2+2zp}\,dp .
$$

Consequently $\max(1,\sqrt{\pi z/2})\le J(z)\le1+\sqrt{\pi z/2}$,
$J(0)=1$ by continuation, and $J(z)/\sqrt z\to\sqrt{\pi/2}$. Also

$$
 0<z(1-r(z))=\frac{zJ'(z)}{J(z)}<\frac12
$$

because this is the weighted average of $z/(p+2z)$ with the second
integrand as weight. In particular the height at the mode is between
two positive universal multiples of $1/h$.

**Compactness for nonconstant data.** With $u=(x-m)/h$, the denominator
of the last expression for $g$ is at most $2(z+|t|)$, whence

$$
 g\ge\frac{u^2}{2(1+|u|)}\ge\frac{|u|-1}{2}.
$$

The sample range $L>0$ gives $\sum_i|x_i-m|\ge L$ at every $m$.
Thus $\ell\le\log(C/h)+1/2-L/(2nh)$ for a universal $C$.
Every positive likelihood superlevel has $h$ bounded above and away
from zero. The same bound with $\sum_i|x_i-m|$ in place of $L$ bounds
$m$ too. This excludes any unbounded likelihood, even at samples with
one very frequent atom. It also leaves only the boundaries of
$0<z<\infty$ and $-1<\rho<1$ to check, by compactifying $z$ via
$z/(1+z)$. The argument applies unchanged under parameter holds.

## Conditional fits at fixed scale

**Proved for the shape pair.** For fixed $\mu,d$ this is a full
two-parameter exponential family on the open cone $a>|b|$, with
statistics $(-R,y)$. Its log likelihood Hessian is the negative
population covariance of these statistics. Every nonzero linear
combination has positive variance because $y\mapsto R$ is strictly
convex and the density has full support.

In $(y,R)$ order the convex hull of the statistic curve is
$\{(B,A):A\ge\sqrt{d^2+B^2}\}$. Jensen gives containment, and the two
points $B\pm t$ with equal weight generate all heights from the graph
to infinity by continuity. A nonconstant sample therefore has
$A=\bar R>\sqrt{d^2+B^2}$ at $B=\bar y$. For every tilt,

$$
 A-\rho B-ds\ge A-\sqrt{d^2+B^2}>0 .
$$

Using $J\ge1$ gives the uniform bound
$\ell\le\log(a/2)-a(A-\sqrt{d^2+B^2})$. This excludes $a\to0$
and $a\to\infty$. For bounded $a$, the height $as^2/(2J)$ tends to
zero at $|\rho|\to1$. Thus all superlevels are compact within the
cone. Strict concavity proves unique finite attainment for both shapes
free and for either shape held.

With $a$ held the $b$ score decreases from positive infinity to negative
infinity. With $b$ held the $a$ score decreases from positive infinity
to $d-A<0$. For the joint solve, combining the two scores gives
$\rho(a)=B/(A+1/a)$. Along this substitution solve

$$
 a(A-\rho B-ds)=1-z(1-r(z)).
$$

Indeed the residual is minus $a$ times the score along a ray of constant
$\rho$, and the other score relation already holds, so a root solves both
scores. It is unique. One valid bracket is
$[1/(2A),1/(A-\sqrt{d^2+B^2})]$ by the integral bound on $J'$.

**Proved for free location.** At fixed $a,b,d$ the location score
decreases strictly with derivative $-ad^2\overline{R^{-3}}$. The root
is in $[\min x-d\rho/s,\max x-d\rho/s]$ by monotonicity of $y/R$.
With $d,\rho$ held, this location is independent of $a$. If location
is held, keep its supplied value instead. Unless every observation
is exactly at the resulting mode, $W=\bar R-\rho\bar y-ds>0$.
The ray solve $aW=1-z(1-r)$ is strictly concave in log likelihood
as a function of $a$ and the root lies between $1/(2W)$ and $1/W$.
This includes the joint fit of $a,\mu$ with $b=0$ held. If every
observation is at the mode, $a\to\infty$ gives infinite likelihood
along the ray since $a/J(ads)$ grows like $\sqrt a$.

For all-free nonconstant data this profiles $a,\mu$ exactly at each
$(d,\rho)$, leaving two coordinates to search. Conditional uniqueness
alone does not certify uniqueness in those two coordinates.
