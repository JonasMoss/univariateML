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

## Escape classification

**Proved for nonconstant samples.** Take any sequence with likelihood
bounded away from zero. Pass to a subsequence with $m,h$ converging to
finite limits, $h>0$, and with $z,\rho$ converging in their compactified
ranges. In the following formulas write the same symbols for these
limits. If both shapes stay interior, the inverse chart gives a finite
member. The remaining sample likelihood limits are exhausted by the
following four cases, allowing the endpoint penalty described below.

1. **Normal.** If $z\to\infty$, for each fixed $x$ the denominator in
   the fraction for $g$ is asymptotic to $2z$, uniformly in $|\rho|<1$.
   The height tends to $1/(\sqrt{2\pi}h)$. The limit is $N(m,h^2)$.
2. **Asymmetric Laplace.** If $z\to0$ and $|\rho|<1$ in the limit,
   then $d\to0$, $\mu\to m$ and both shapes have finite interior limits.
   The density tends to
   $(a^2-b^2)/(2a)\,\exp(-a|x-m|+b(x-m))$. The symmetric case $b=0$
   is Laplace.
3. **One-sided generalized inverse Gaussian of index one.** If
   $\rho\to\varepsilon\in\{-1,1\}$ at $0<z<\infty$, set
   $\theta=m-\varepsilon z/v$ and $Y=\varepsilon(x-\theta)$.
   The limit density vanishes at and below $Y=0$. For $Y>0$ it is

   $$
    \frac{v}{2z K_1(z)}
    \exp\left(-\frac{vY+z^2/(vY)}2\right).
   $$

   Indeed $z+\varepsilon t=vY$ and the penalty tends to
   $(vY-z)^2/(2vY)$ on the allowed side. For $Y\le0$ the denominator
   vanishes with nonzero numerator. The integral of the stated kernel
   over $Y>0$ is $2zK_1(z)/v$ by $Y=(z/v)e^u$.
4. **One-sided exponential.** If $z\to0$ and $\rho\to\varepsilon$,
   put $\theta=m$ and $Y=\varepsilon(x-\theta)$. For $Y>0$ the limit
   density is $(v/2)\exp(-vY/2)$, and for $Y<0$ it is zero. At
   $Y=0$ the limiting density is at most $v/2$ since $g\ge0$.
   With $\mu=\theta$ on the path the endpoint penalty is
   $g=z/s-z$, so $s=\sqrt z$ achieves the full density, while paths
   with $z/s\to c>0$ give a factor $e^{-c}$ at **each** endpoint
   observation. Use the full value for the supremum.

The pointwise limits away from exceptional endpoints integrate to one,
so the density convergence also holds in $L^1$. Likelihood comparisons
still require the pathwise endpoint analysis.

### Which holds permit these escapes

**Proved.** The following conditions are necessary and sufficient for
the indicated traces. A side with a sample outside its support has zero
likelihood. Any held $\mu$ fixes the threshold $\theta$ on one-sided
traces and the Laplace location.

| Limit | Reachable when | Parameters |
|---|---|---|
| Asymmetric Laplace | $d$ free | Keep any feasible finite $a,b,\mu$ and take $d\downarrow0$ |
| One-sided GIG or exponential | $a,b,d$ free | Either orientation and any positive $v$ with $z>0$ for GIG |
| Normal with $d$ held | $a,b,\mu$ free | Any $m,h$ |
| Normal with $d$ free | $a$ free | Any $m,h$ unless $b,\mu$ are both held, in which case $m=\mu+bh^2$ |

For the one-sided traces $v$ stays finite positive while $s\to0$, so
$a,|b|$ diverge and $d\to0$. Conversely choose $v$ fixed, $\mu=\theta$
and the indicated $z,\rho$ paths. For normal limits $v\to\infty$ forces
$a\to\infty$. If $d$ is held then $s=dv/z\to0$ and $z\rho/v$
diverges in magnitude. Thus $b,\mu$ must both be free. Conversely choose
that $s$ for sufficiently large $z$ and $\mu=m-z\rho/v$.

If $b$ is held and $d$ is free, the unique solution of
$\rho/(1-\rho^2)=b/v$ tends to zero, with
$z\rho/v=b s^2 z/v^2\to bh^2$. Taking $\mu$ fixed at $m-bh^2$ gives
the claimed trace. With $b$ free choose $\rho=(m-\mu)v/z$ and any
allowed fixed $\mu$ to reach any normal limit.

### Attainment and direct exclusions

**Proved.** Let $L_\partial$ be the supremum of the sample
**likelihoods** on the compatible traces, zero if none are reachable.
A finite MLE exists exactly when some feasible finite point has
likelihood at least $L_\partial$. Necessity follows by taking the
stated paths. For sufficiency, if the point is not maximal, a maximizing
sequence with a strict margin above $L_\partial$ has an interior
subsequential limit by compactness and the exhaustive trace list.
Equality of a finite maximum and a boundary value is compatible with
attainment.

**Proved Laplace exclusion.** At fixed $a,b,\mu$, let $p$ be the
fraction of the sample equal to $\mu$. As $d\downarrow0$,

$$
 \ell(d)-\ell(0)=-a p d + \tfrac12\gamma^2 d^2\log(1/d)+O(d^2).
$$

Indeed $-\log(zK_1(z))=\int_0^z r(t)\,dt$ with
$r(t)=t\log(1/t)+O(t)$ by the small-argument Bessel expansions.
Away from tied observations $R-|y|=O(d^2)$. In particular a Laplace
candidate with no knot at its location is strictly improvable. This also
excludes a flat interval of best Laplace locations by choosing a non-knot
in it. A knot gives a local loss on the specified path, without
settling the global comparison.

**Proved normal exclusion for the all-free fit.** Put
$h^2=\overline{(x-\bar x)^2}$, $U=(x-\bar x)/h$ and
$k_j=\overline{U^j}$. For fixed $\rho\in(-1,1)$ and
$m=\bar x-3\rho h/(2\sqrt z)$ the mean log likelihood above the
fitted normal value $N$ satisfies

$$
 \ell-N=\frac{\rho k_3}{2\sqrt z}
 +\frac{k_4-3+(9-5k_4)\rho^2}{8z}+O(z^{-3/2}).
$$

To verify, with $u=(x-m)/h$ the penalty expands as

$$
 g=\frac{u^2}{2}-\frac{\rho u^3}{2\sqrt z}
   +\frac{4u^2+(5\rho^2-1)u^4}{8z}+O(z^{-3/2}).
$$

Use $u=U+3\rho/(2\sqrt z)$ and
$J(z)=\sqrt{\pi z/2}(1+3/(8z)+O(z^{-2}))$, obtained by expanding
the second integral for $J$. The sample is fixed, so termwise
averaging of the expansion suffices. A nonzero $k_3$ excludes the normal
by choosing the sign of $\rho$. At $k_3=0$, $k_4>3$ excludes it with
$\rho=0$, and $k_4<3/2$ excludes it with $|\rho|$ sufficiently near
one. Thus a winning normal trace requires $k_3=0$ and
$3/2\le k_4\le3$. In particular no two-level all-free sample selects
the normal because zero skew there forces equal multiplicities and
$k_4=1$.

### Optimizing the traces

**Asymmetric Laplace, proved.** For fixed location $\mu$, put
$P=\overline{\max(y,0)}$, $M=\overline{\max(-y,0)}$ and right and
left rates $p=a-b$, $q=a+b$. The objective is

$$
 \log\frac{pq}{p+q}-pP-qM.
$$

At $P,M>0$ both free rates optimize at
$p=1/[\sqrt P(\sqrt P+\sqrt M)]$ and
$q=1/[\sqrt M(\sqrt P+\sqrt M)]$, by the scores and strict concavity.
The optimized value is $-1-2\log(\sqrt P+\sqrt M)$. With one mean
zero take the limiting formula, sending the inactive rate to infinity
to give the corresponding one-sided exponential. With $a$ held, solve
$\bar y=2b/(a^2-b^2)$ for $b$ in $(-a,a)$. With $b$ held, solve
$2a/(a^2-b^2)-1/a=P+M$ for $a>|b|$. These are unique roots by
strict concavity and the endpoint signs. At both shapes held the
maximizing free locations are empirical quantiles of order
$(a-b)/(2a)$, including any quantile interval. More generally the
mean log likelihood at fixed rates is affine between successive knots
and improves toward the data outside their span. Profiling rates
preserves convexity on each such interval. Hence it suffices to compare
the distinct data knots for the best value with location free.

**One-sided GIG, proved.** For fixed orientation and finite threshold
giving all $Y_i>0$, write $U=\bar Y$ and $C=\overline{1/Y}$. At fixed
$z$, maximizing $\log(v/(2zK_1(z)))-(vU+z^2 C/v)/2$ gives

$$
 v=(1+\sqrt{1+z^2 UC})/U .
$$

The remaining score is $r(z)-z C/v$. Its zero is equivalent to
$r(z)^2+2r(z)/z=UC$. At small $z$ the score is positive by the
logarithmic term in $r$, and at infinity it tends to
$1-\sqrt{UC}<0$ for nonconstant data. In coordinates $(v,z^2/v)$
the objective is a strictly concave exponential-family likelihood
because $Y$ and $1/Y$ are affinely independent on the positive line.
Thus the zero is unique. The optimized GIG strictly improves the
one-sided exponential at the same threshold whenever **all** data are
strictly inside the support, by the positive score at small $z$.

With threshold free it remains to compare its one-dimensional profile
over the half-line outside the sample. At an interior threshold optimum

$$
 \overline{Y^{-2}}=v^2/z^2
$$

by differentiation in $\theta$. Limits of competitive sequences at the
near endpoint are bounded by the fitted one-sided exponential there,
and at the far end by the fitted normal. Indeed the same chart and
penalty bounds apply with $\rho=\varepsilon$, interpreting $g$ by its
limit on the allowed side. At the near endpoint $z$ must tend to zero
or the likelihood vanishes at the closest observation. At the far end
bounded $m$ requires $z/v\to\infty$, hence $z\to\infty$. These bounds
do not assert uniqueness of the threshold optimum.

**Normal, proved.** The unconstrained optimum has mean $\bar x$ and
variance $\overline{(x-\bar x)^2}$. If $b,\mu$ are both held,
the normal with variance $H=h^2$ and mean $\mu+bH$ has mean log
likelihood

$$
 -\tfrac12\log(2\pi H)-\overline{y^2}/(2H)+b\bar y-b^2H/2
$$

and optimizing gives $H=2\overline{y^2}/(1+\sqrt{1+4b^2\overline{y^2}})$.
