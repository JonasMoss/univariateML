# Hyperbolic likelihood, conditional optima and escape laws

[Issue #143](https://github.com/JonasMoss/univariateML/issues/143) · 2026-12-28.
This is the classical hyperbolic member $\lambda=1$ of the
[generalized hyperbolic family](../../roadmap/2026-11-30-gh-family.md).
It uses the public NIG order $(\alpha,\beta,\delta,\mu)$.
All results marked **proved** are in exact arithmetic for a nonempty
sample of finite real numbers. They do not establish floating-point error
bounds. An overbar denotes an empirical mean. The log likelihood $\ell$
below is **per observation**.

The all-free conclusions include a sharp exponential escape when
a sample endpoint is a median, a finite-attainment example, and a
two-coordinate profile with explicit boundary comparisons in general.
The [global search](2026-12-28-hyperbolic-global.md) uses this
classification to certify individual fits. A universal uniqueness
theorem remains open under [#143](https://github.com/JonasMoss/univariateML/issues/143).
The [sampling study](2026-12-29-hyperbolic-geometry.md) gives generic
uniqueness for larger samples and experiments at the four limiting laws.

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
The log likelihood on this ray is strictly concave in $a$, and the
root of $aW=1-z(1-r)$ lies between $1/(2W)$ and $1/W$.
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

## An exact all-free decision when a sample endpoint is a median

**Proved.** For any nonconstant sample let $D$ be the mean absolute
deviation about a median. Every interior member, every finite-shape
Laplace trace, both open GIG sides and every normal trace satisfy

$$
 \exp(\ell)<1/(eD).
$$

A shifted exponential attains equality precisely when its threshold
is a sample endpoint that is also a median, with rate $1/D$ and full
density at the threshold. Consequently if at least half the observations
equal one of the two extremes, the all-free likelihood has **no finite
MLE** and the indicated exponential gives its supremum. This includes
every sample with exactly two distinct values. If both extremes are
medians, the two opposite orientations give equal suprema. The same
conclusion applies when $\mu$ is held at such an endpoint and
$a,b,d$ are free, using only compatible orientations.

**Proof.** Split the ordered sample into two halves of equal mass,
splitting the central observation in half for odd sample size. Pair
each lower observation $x_1$ with an upper one $x_2$ using these weights.
The average gap over pairs is $2D$. Invert the expression for $g$ to
obtain

$$
 v(x-m)=\rho g\pm\sqrt{g^2+2zg}.
$$

Thus $v(x_2-x_1)$ is bounded by $|\rho|(g_1+g_2)$ plus the sum of
the two square roots. By concavity of $g\mapsto\sqrt{g^2+2zg}$ on
$g\ge0$, averaging over pairs gives
$vD\le|\rho|G+\sqrt{G^2+2zG}$ with $G=\bar g>0$.
Since $G e^{1-G}\le1$ and $G e^{2-2G}\le e/2$,

$$
 eD\exp(\ell)\le
 \frac{|\rho|+\sqrt{1+ez}}{2J(z)}
 \le\frac{\sqrt{1+ez/2}}{\sqrt{1+\pi z/2}} .
$$

The second inequality uses the root mean square bound and
$J(z)\ge\sqrt{1+\pi z/2}$. This last bound follows from Jensen for
the Euclidean norm of $(p,\sqrt{2zp})$ with $p$ standard exponential,
using the integral for $J$. We have strict loss for $z>0$, uniformly
as $z\to\infty$, and also for $z=0$ with $|\rho|<1$. For a one-sided
exponential with all data supported, the best rate is the reciprocal
of the mean distance to its threshold. This distance is at least $D$,
with equality precisely at a median. The threshold must then also
be a sample endpoint. The endpoint path above attains the full
limiting density.

**Independent stationarity obstruction for two levels.** When all
four parameters are free, an interior stationary point matches the
population and empirical means of

$$
 1,\quad y,\quad R,\quad 1/R,\quad y/R
$$

by the scores. With $y=d\sinh t$, multiplying these functions by $R$
spans the five exponentials $e^{jt}$, $-2\le j\le2$ with integer
$j$. For a sample at two levels $t_1,t_2$, the function

$$
 \frac{e^{-2t}}{R}(e^t-e^{t_1})^2(e^t-e^{t_2})^2
$$

would have matching means as well. Its empirical mean vanishes and its
population mean is positive, a contradiction.

## A proved all-free finite-attainment example

Take 100 positive observations with values $(0.24,0.72,1.2,17.2)$
and counts $(24,24,51,1)$, and their 100 reflected copies. Their mean
is zero and variance $V=3.83104$. The finite point
$(a,b,d,\mu)=(1.25,0,1,0)$ beats **every** escape. This proves
existence of an all-free finite MLE without identifying a maximizer or
asserting uniqueness.

**Laplace and exponential.** On each of the first three positive knots
$u$, the mean absolute deviation $D_u$ about the knot is $1+u^2/4$.
Here $(\sqrt P+\sqrt M)^2=D_u+\sqrt{D_u^2-u^2}=2$. At the last knot
this expression is $17.2$. Symmetry and the knot rule give a best
geometric mean density $1/(2e)$. The normal optimum $1/\sqrt{2\pi e V}$
is smaller.

**Both GIG sides.** By symmetry $Y$ has empirical distribution that of
$U+x$ for some $U>17.2$. With $C=\overline{1/Y}$ put
$\chi=UC=\overline{1/(1-x^2/U^2)}\ge1/(1-V/U^2)$ by Jensen. With
$w=vU$ the objective is

$$
 \exp(\ell)=\frac{w}{2U J(z)}
 \exp\left(-\frac{(w-z)^2+z^2(\chi-1)}{2w}\right).
$$

For $z\le w/2$, this is at most $w e^{-w/8}/(2U)\le4/(eU)<1/(2e)$.
Otherwise $J(z)\ge\sqrt{\pi w/4}$ and the numerator of the penalty
is at least $w^2(1-1/\chi)\ge w^2 V/U^2$ by completing the square.
Maximizing $\sqrt w e^{-wV/(2U^2)}/(U\sqrt\pi)$ gives
$1/\sqrt{\pi e V}<1/(2e)$.

**Finite witness.** By Jensen applied to $\sqrt{p+2z}$ under a
unit-rate gamma with shape $3/2$, the second integral for $J$ yields
$J(z)\le(\sqrt\pi/2)\sqrt{3/2+2z}$. Thus $J(1.25)\le\sqrt\pi$.
Bounding the four radii above by $(1.0284,1.2323,1.5621,17.2291)$
by squaring gives $\bar R<1.512$. Hence

$$
 2e\exp(\ell)=\frac{1.25\,e^{1-1.25(\bar R-1)}}{J(1.25)}
 >\frac{1.25(1+0.36+0.36^2/2)}{\sqrt\pi}>1.
$$

## Additional conditional decisions

**Normal escape at equal radii, proved.** Suppose $\mu$ is held, every
$|x_i-\mu|=c>0$, and $a,d$ are free. Let $V$ have density

$$
 \frac{\gamma}{2dK_1(z)}
 \exp\left(-\frac{d^2/V+\gamma^2 V}{2}\right),\qquad V>0 .
$$

Given $V$, let $X$ be normal with mean $\mu+bV$ and variance $V$.
Integrating out $V$ gives the hyperbolic density, by the identity
$\int_0^\infty t^{-1/2}\exp(-(R^2/t+a^2t)/2)\,dt
=\sqrt{2\pi}\,e^{-aR}/a$ (the $K_{1/2}$ integral). At the data, each
conditional density is $e^{by}$ times the **same** function of $V$,

$$
 (2\pi V)^{-1/2}\exp\left(-c^2/(2V)-b^2 V/2\right).
$$

Its mixture average is strictly less than its maximum, since the
maximizer is unique and the mixing law has full positive support.
For $b$ held, that maximum is reached on the compatible normal trace
at $H=2c^2/(1+\sqrt{1+4b^2c^2})$. For $b$ free and nonconstant data
one may optimize the normal over all $b,H$, giving
$H=c^2-\bar y^2$, $b=\bar y/H$. Hence the normal supremum is
unattained in either case. The free-$b$ constant case is unbounded.

This gives another conditional decision for two levels of equal
multiplicity. With $b=0$ held and $a,d,\mu$ free, the location solve
always gives the midpoint. The normal trace then wins by the same
argument with $c$ equal to half the gap.

**Only $d$ free at equal radii, proved.** Under the same distance
condition with $a,b,\mu$ held, the $d$ score divided by $a$ is
$F=s r(z)-d/\sqrt{d^2+c^2}$. It is positive near zero by the
small-$z$ expansion, and negative at large $d$ by
$r(z)=1-1/(2z)+O(z^{-2})$. At any zero, using
$r'=r^2+r/z-1$, we have

$$
 dF'=(sr)^3-sz(1-r^2)<0.
$$

To prove the strict inequality, take the probability density proportional
to $\exp(-\sqrt{z^2+t^2})$ on the line and set $T=z/\sqrt{z^2+t^2}$.
Differentiating the log normalizer gives $E T=r$. Differentiating this
expectation gives $zr'=r-E(T^3)-z\,\mathrm{Var}(T)$, so that
$z(1-r^2)>r^3$. Every zero therefore crosses downwards, proving uniqueness
and finite attainment. If instead $c=0$, the score is negative everywhere
and the Laplace trace wins.

**Constant sample $x_0$, proved.** The compactness argument for
nonconstant data relied on positive range. Here the following rules
cover all choices of holds.

- With $a$ free, the likelihood is unbounded if $b$ is free, $\mu$ is
  free, or $\mu=x_0$. For free $b$, keep any feasible $d,\mu$ fixed
  and take $\rho=(x_0-\mu)/\sqrt{d^2+(x_0-\mu)^2}$, putting the mode
  at the data. For held $b$ use $\mu=x_0$, so the penalty
  $d(a-\gamma)$ tends to zero. In both constructions the height
  diverges as $a\to\infty$.
- In the remaining free-$a$ case, $b,\mu$ are held with $\mu\ne x_0$.
  When $d$ is held the strictly decreasing $a$ score has a unique
  zero since $\bar R>d$. When $d$ is free the equal-radii normal
  result applies.
- Held $a$ bounds the height by $a/2$. If $d$ is held too, any free
  $\mu$ aligns the mode with the data. At that mode the height
  $as^2/(2J(ads))$ is strictly increasing in $s$ since its logarithmic
  derivative in $\log s$ is $2-z(1-r)>0$. Thus free $b$ selects zero
  when the location is optimized. If $\mu$ is held and $b$ free,
  strict concavity gives the unique $b$ score root.
- With $a$ held and $d$ free, if $\mu$ is free or $\mu=x_0$, the
  Laplace supremum is $as^2/2$, taking $b=0$ if free. Every finite
  member loses by $J(z)>1$. If $\mu$ is held elsewhere, a finite
  optimum exists. Indeed $s\to0$ or $d\to\infty$ forces zero height,
  and every nonzero limiting value at $d\to0$ can be improved by
  the non-knot Laplace expansion. These observations exclude all
  escaping maximizing sequences.

**A side exclusion test, proved.** For a GIG candidate with $Y_i>0$
fix $p=v/2$, $c=z^2/v$. Move into the family with $u=1/a\downarrow0$,
$b=\varepsilon(a-p)$, $d^2=cu$, and $\mu=\theta$. On the observed
side the unnormalized log kernel is
$-pY-c/(\sqrt{Y^2+cu}+Y)$, and its full-line normalizer is

$$
 2\sqrt{c/(2p-up^2)}\,K_1\left(\sqrt{c(2p-up^2)}\right).
$$

Differentiating at $u=0$ gives inward mean log likelihood derivative

$$
 \frac{c^2\overline{Y^{-3}}-v(2+zr)}8 .
$$

A positive result excludes the candidate. A nonpositive result does
not establish a maximum. The test applies with or without a held
threshold.

## Reproducible checks

Run the [companion script](2026-12-28-hyperbolic-theory/check.py)
from the repository root with Python 3 and mpmath.

~~~sh
python3 dev/research/evaluations/2026-12-28-hyperbolic-theory/check.py
~~~

The script uses rational arithmetic for the witness bounds and
55-digit arithmetic for independent integral, score, root and limit
checks. It also regenerates the conditional [C++ test](../../../univariateML-cpp/include/cppunivariate/distributions/hyperbolic/test.cpp)
coefficients by solving the original score equations at 60 digits.
With mpmath 1.3.0 the witness exceeds the optimized boundary
mean log likelihood by approximately $0.021635516196765$. These are
checks of the mathematical formulas. They do not exercise a package
implementation.
