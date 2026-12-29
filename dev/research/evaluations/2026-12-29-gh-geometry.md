# Generalized hyperbolic likelihood and geometry

Follow-up to the [initial evaluation](2026-12-28-gh.md) for
[#155](https://github.com/JonasMoss/univariateML/issues/155) and
[#151](https://github.com/JonasMoss/univariateML/issues/151).
Use its $Z$ integral and write $Y=X-\mu$, $y=x-\mu$,
$r=\sqrt{\delta^2+y^2}$, $\gamma^2=\alpha^2-\beta^2$. Then
$$
f(x)=\frac{e^{\beta y}Z(\lambda-1/2,r^2,\alpha^2)}
           {\sqrt{2\pi}Z(\lambda,\delta^2,\gamma^2)},\qquad
Y=\beta W+\sqrt W U,\quad W\sim{\rm GIG}(\lambda,\delta^2,\gamma^2)
$$
with $U$ independent standard normal. All holds here fix admissible
interior coefficients. The limiting law can be outside that domain.

## Joint spikes

The [fixed-rate test](2026-12-28-gh.md#the-spike) misses a second
mechanism. Take the minimum as location, with $m$ hits among $n$ data.
Let $\alpha=t,\ \beta=t-c,\ \delta=1/t$ for fixed $c>0$. At a hit,
substitution $w=u/t^2$ gives a numerator proportional to $t^{1-2\lambda}$.
At each miss the large-argument Bessel equivalent gives
$\sqrt{2\pi}\,t^{-\lambda}y^{\lambda-1}e^{-cy}$ for the tilted numerator.
The denominator $Z$ is equivalent to
$\Gamma(\lambda)(ct)^{-\lambda}$ for positive index, $\log t$ at zero
and $\Gamma(-\lambda)(2t^2)^{-\lambda}$ for negative index. Thus the
likelihood, up to a factor converging to a strictly positive constant, is

| Index | Likelihood |
| --- | --- |
| $\lambda>0$ | $t^{m(1-\lambda)}$ |
| $\lambda=0$ | $t^m/(\log t)^n$ |
| $\lambda<0$ | $t^{m+\lambda(n-m)}$ |

Reflection gives the maximum. This needs both rates and scale free,
and location free or held at the chosen extreme. For example, at
$\lambda=-0.6$ two zeros followed by $1,2,3$ give exponent $0.2$,
where the fixed-rate exponent was $-1.6$. Equality alone gives no
divergence. A fused multiply-add preserves the sign near equality.

For a constant sample at displacement $y$, the rates alone suffice.
Fix the remaining coefficients, take $\gamma=t$, $\beta=ty/\delta$
and $\alpha=tr/\delta$. In the two Bessel equivalents the exponential
terms cancel since $\beta y-\alpha r+t\delta=0$. The remaining density
is asymptotic to $\sqrt{t\delta/(2\pi r^2)}$, including for $y\ne0$.

## Constant data

Hold $\alpha$ and $\lambda>1/2$, and free $\delta$. At a held central
hit the conditional density $(2\pi W)^{-1/2}e^{-\beta^2W/2}$ decreases
strictly in $W$. Increasing $\delta$ increases $W$ in likelihood ratio
order. Increasing $|\beta|$ does likewise and reduces the integrand.
Hence the supremum uses $\delta\downarrow0$ and, if possible, zero tilt.
If location is free and zero tilt is allowed, dropping the Gaussian
exponential gives the same sharp bound at the sample center. The limit
is VG with shape $\lambda$, rates $\alpha,\beta$ and location the data
value. The integral is finite since the limiting gamma mixing law has
a negative half moment. With free location and a held nonzero tilt the
last bound need not be sharp and this detector does not apply.

## Tilt alone

The per-observation log likelihood has derivative $\bar y-\beta E_\beta W$
and second derivative $-\operatorname{Var}_\beta Y<0$. At the right
endpoint, the mixing law tends to inverse gamma with shape $p=-\lambda$
and scale $\delta^2/2$ when $p>0$. For $p\le0$ all bounded intervals
lose mass as the normalizer diverges. Consequently the upper mean is
infinite for $p\le1$ and $\alpha\delta^2/[2(p-1)]$ otherwise, by
monotone tilting or direct integration. The lower mean is its negative.
There is exactly one interior maximum except when
$$
p>1,\qquad 2(p-1)|\textstyle\sum_i y_i|\ \ge\ n\alpha\delta^2 .
$$
Even equality gives only the skew t limit with $\beta$ of the indicated
sign and magnitude $\alpha$. Its density uses $Z(-p,\delta^2,0)=
\Gamma(p)(2/\delta^2)^p$. The code compares the two sides exactly for
binary64 inputs, including cancellation in the centered sum. It retains
the four independent coefficients of the limit. The public GH density
continues to require strict interior parameters.

### Interior precision

Apart from the subfamily reductions, the fitter reflects to positive
tilt and bisects the mean equation. It converts the leading words of
the exact sum only after cancellation. For $m_k$ the mode of the
log-variance density of order $k$, let $L_k(t)$ be its log-density
drop at displacement $t$ and $A_k=\int\exp(-L_k(t))\,dt$. Then
$$
\log E_\beta W=m_{\lambda+1}
 - L_\lambda(m_{\lambda+1}-m_\lambda)
 + \log(A_{\lambda+1}/A_\lambda).
$$
This follows by multiplying the unnormalized density by $e^t$ in the
original log coordinate. In particular it avoids integrating an
unbounded weight under a broad prior. The adjacent modes also bound
$\log E_\beta W$. With $\gamma^2=\alpha^2-\beta^2$, integration by
parts gives $\gamma^2 E W-\delta^2 E(1/W)=2\lambda$ and
$\gamma^2 E W^2-\delta^2=2(\lambda+1)E W$. Apply Jensen to each
identity and use $\gamma^2e^{m_k}-\delta^2e^{-m_k}=2k$. Thus at
mode separation below $10^{-14}$ one can use the upper mode directly.

At $\alpha=2,\delta=1,\mu=0$ and binary64 index $-1.01$ the right
mean endpoint is about 100. For sample mean 90 the positive interior
gap is about $3.1521\times10^{-101}$. The last interior double gives
only 29.4530. If the bracket ends at the excluded wall and the last
interior log mean falls short by more than $10^{-12}$, the solver
reports numerical failure. This extra check addresses a representation
problem even when the coefficient alone would satisfy the requested
tolerance. The limit decision uses only the exact comparison above.
At index $-3/2$ and sample mean $1.9999998$ two interior doubles
bracket the target and the solver selects the closer log mean.
The analytic check here is $E X=\beta/(1+\gamma)$. These score
comparisons use numerical integration without interval enclosures.

## Location alone

Every fixed positive scale gives a continuous, strictly positive density
decaying to zero at both ends. The location likelihood therefore attains
its maximum. For $\lambda\ge1$ it is strictly log concave. Indeed, the
untilted radial factor $Z(\lambda-1/2,r^2,\alpha^2)$ is proportional to
the symmetric VG density at $r$. This is a convolution of two reflected
gamma partners of shape $\lambda$, hence log concave by marginalization.
It decreases strictly for $r>0$ by the defining integral. Composing its
log with the strictly convex $\sqrt{\delta^2+y^2}$ gives strict concavity,
preserved by the linear tilt. The existing classical hyperbolic and NIG
reductions keep their own numerical contracts.

## Closure under arbitrary holds

Here are rules for all 31 choices of free coordinates. Retain the
interior laws satisfying the holds. Add the following densities for
Hellinger closure, respecting the stated restrictions. Weak closure
also adds the atoms below. All limits are on the original observation
line, without renormalizing the sample.

* **VG.** Set $\delta=0$ if free, with $\lambda>0$ and
  $\alpha>|\beta|$. Keep all other holds.
* **Skew t and Student.** Set $\alpha=|\beta|$ if compatible with
  the holds and at least one rate is free. Require $\lambda<0$ and
  $\delta>0$. This includes $\alpha=\beta=0$, with Student degrees
  of freedom $-2\lambda$ and scale $\delta/\sqrt{-2\lambda}$.
* **One-sided laws.** Free both rates and $\delta$. Add
  $\mu+bV$ for either sign of $b\ne0$ with
  $V\sim{\rm GIG}(\lambda,D,G)$, $D,G\ge0$ and $D+G>0$,
  $G-D=2\lambda$. This parametrization fixes the mode of $\log V$
  at zero. The endpoints give gamma and inverse gamma. Keep any
  location or index hold.
* **Normal.** For $N(m,v)$, $v>0$, one route requires at least two
  free coordinates among $\lambda,\delta,\alpha$. There must be a
  finite choice $m=\mu+\beta v$ satisfying their respective holds
  on location and tilt, with $|\beta|\le\alpha$ if $\alpha$ is held.
  A second route permits every mean and variance if location and
  both rates are free, even with index and scale held.
* **Atoms.** The atom at the location is possible when $\alpha$ or
  $\lambda$ is free, or when $\delta$ is free with held $\lambda\le0$.
  Use any location if free. With both rates free every atom is
  possible even for held location.

### A parametrization for escaping sequences

Let $w$ be the exponential of the mode of $\log W$ and write
$$
 D=\delta^2/w,\quad G=\gamma^2w,\quad h=(D+G)/2
 =\sqrt{\lambda^2+\delta^2\gamma^2},\quad G-D=2\lambda,\quad
 a=\sqrt w,\quad b=\beta w .
$$
For $T=\log(W/w)$ the density $q$ is proportional to
$$
 \exp[-\{D(e^{-t}-1+t)+G(e^t-1-t)\}/2].
$$
Write $V=e^T$, so $X=\mu+bV+a\sqrt V U$. Pass to subsequences in
extended coordinates throughout. Two useful Gaussian integrals, for
$k(y,v)$ the $N(bv,a^2v)$ density at $y$, are
$$
 \int_0^\infty k(y,v)\frac{dv}{v}
 =\frac{\exp[(by-|by|)/a^2]}{|y|},\qquad
 \int_0^\infty k(y,v)\,dv
 =\frac{\exp[(by-|by|)/a^2]}{|b|}.
$$
Use the first for $y\ne0$ and the second for $b\ne0$. Both follow
from $K_{1/2}$. In particular $|y|f(\mu+y)\le\sup q$.

**Bounded positive limiting $h$.** The $T$ densities converge in
$L^1$ with common exponential tails since at least one coefficient
stays positive. Tightness forces $\mu,a,b$ bounded. Otherwise divide
by the largest absolute coefficient. A nonzero limiting linear
combination of $1,V,\sqrt V U$ cannot vanish almost surely.
For $a$ tending to a positive number the conditional densities converge
in $L^1$ by integrating the conditional normal distances. This gives
the first two faces or an interior law. For $a\to0$, $b$ tending to
a nonzero value gives the one-sided law. Necessarily $\delta\to0$,
$|\beta|,\alpha\to\infty$. Conversely choose $w\downarrow0$, $b$
fixed and approximate any endpoint $D,G$ by adding the same positive
increment to both. At points strictly inside the limiting support the
second kernel integral concentrates at $v=y/b$, giving pointwise
convergence. Indeed, outside a neighborhood of that positive point
the Gaussian exponential absorbs the powers at zero and infinity.
On the opposite side the first integral gives exponential decay.
Scheffé's lemma gives Hellinger convergence. For $a,b\to0$ the result
is the atom at location.

**Vanishing $h$.** The normalizing integral for $q$ diverges by
Fatou, so $\sup q\to0$. Every fixed interval separated from the
limiting location loses its mass. Tightness therefore requires a
finite location limit and gives only its atom. With $\delta$ bounded
below the mixing mass on $W\le M$ vanishes for each fixed $M$.
Indeed the integral on $W<\delta^2$ is $O(\sup q)$ by comparison to
the log density at $\delta^2$, using the factor
$u^\lambda e^{-(1/u-1)/2+(\delta\gamma)^2(1-u)/2}$ for
$u=W/\delta^2<1$. The remaining log interval has bounded length.
Thus the normal noise alone precludes tightness in that case.

**Diverging $h$.** Put $m=\mu+b$ and $s^2=w+b^2/h$.
Then $(X-m)/s$ converges in density to a standard normal, locally
uniformly, with for each fixed $N$ and all sufficiently large $h$
$$
 f(x)\le C_N s^{-1}(1+|x-m|/s)^{-N}.
$$
Here are details for the possible disappearance of the normal noise.
The log density drop at $t$ is bounded below by
$c h\min(t^2,|t|)$ and is $ht^2/2+O(h|t|^3)$ near zero, uniformly in
$D,G$. Thus $\sqrt h T$ has a standard normal limit by domination.
So does $L=\sqrt h(V-1)$, with locally uniform convergence of densities.
For any fixed powers, the density of $L$ times
$(1+|L|)^N(V^N+V^{-N})$ is uniformly bounded and integrable with
uniformly vanishing tails. This follows by the change of variables,
$|L|\le\sqrt h|T|e^{|T|}$ and the same drop bound.

Write the standardized variable as $B L+A\sqrt V U$ with
$A=a/s$, $B=b/(s\sqrt h)$ and $A^2+B^2=1$. For $A$ bounded below
integrate the normal kernel directly. Otherwise $|B|$ is bounded
below. Integrating that kernel in $L$ alone gives at most $1/|B|$
by the second integral above, including the shift $-B\sqrt h$.
If $A\to0$, its mass for bounded standardized argument $z$ tends to
$1/|B|$ and concentrates at $L=z/B$ by rescaling there and the same
integral bound. For the polynomial envelope transfer the power of
$z$ to $BL$ and the normal residual, absorbing the residual power
by doubling the conditional variance. These estimates prove both
claims, hence also Hellinger convergence for positive finite limiting
$s$ and finite limiting $m$.

Tightness now requires bounded $s,m$. If $w$ has a positive limit
and $b$ stays bounded, the variance limit equals that of $w$. The
identity $G-D=2\lambda$ forces the first normal rule. To realize it
fix $w=v$ and a compatible finite tilt, approaching a held rate
boundary from inside if needed. With free index send $D$ or $G$ to
infinity using a free scale or tail coefficient, setting the index
by the identity. With held index send both to infinity at the given
difference. If $b$ diverges, location and both rates must be free.
For the second construction hold $\delta,\lambda$ at any allowed
values, let $w\downarrow0$, set $G=D+2\lambda$ and
$b=\sqrt{hv},\ \mu=m-b$. This also explains why a limit of the
mixing law alone can miss normal limits of the observation law.

An atom here needs $w\to0$. With bounded tilt it is at location.
Use $\lambda\to-\infty$ or $\alpha\to\infty$ at fixed remaining
coefficients. To move the atom use the constant-data construction
above. In the bounded $h$ cases, $w\to0$ with bounded $\alpha$
forces $\delta\to0$ and limiting $\lambda\le0$. Conversely, shrinking
$\delta$ at fixed rates gives $W\to0$ for held $\lambda\le0$ by the
normalizer asymptotics, including the logarithmic case. These cases
exhaust weak limits. Densities cannot converge in Hellinger distance
to an atom.

## A finite-sample comparison

The following is a mathematical criterion. The package detects the
spikes and selected limits described above. It does **not** perform the
general comparison. Take a nonempty sample and use the following rules
in order.

1. Check the [fixed-rate spikes](2026-12-28-gh.md#the-spike) and
   [joint spikes](#joint-spikes), including the constant-data cases.
   These give unboundedness. In particular the fixed-rate rule for a
   hit requires free scale and either free index, $0\le\lambda\le1/2$,
   or $\lambda<0$ with $m+2\lambda(n-m)>0$.
2. Otherwise take the supremum $B$ of the products of the limiting
   densities in the [closure list](#closure-under-arbitrary-holds),
   excluding interior laws and atoms. Include zero. Use zero outside
   one-sided support, including the finite endpoint except for a gamma
   of shape one, where the inside value applies. A gamma of smaller
   shape at a hit with all other observations on its supported side
   was already removed in step 1. Include the two additional products
   below for critical ties.
3. An interior maximum exists exactly if some interior likelihood
   is at least $B$. One may equivalently compare interior stationary
   points with $B$. Equality at such a point suffices for existence.
   A numerical search finding no such point does not prove failure.

### Critical ties

These terms require free $\delta$, held $\lambda=-p<0$ and an
admissible location $z$ equal to $m$ data with $0<m<n$. Products
over misses use $y_i=x_i-z$, omitting the hits.

* If $m=2p(n-m)$ include, for finite $\alpha\ge|\beta|$ in the
  closure of the allowed rates,
  $$
  \left(\frac{\Gamma(p+1/2)}{\sqrt\pi\,\Gamma(p)}\right)^m
  \prod_{\rm misses}
  \frac{e^{\beta y_i}Z(-p-1/2,y_i^2,\alpha^2)}
       {2^p\Gamma(p)\sqrt{2\pi}}.
  $$
* With both rates free at a sample extreme and $m=p(n-m)$, reflect
  to make misses positive. For $L>0$ let $g_L$ be the density of
  $V+\sqrt V U/L$, $V$ inverse gamma of shape $p$ and scale $1/2$.
  Include
  $$
    g_L(d)^m\prod_{\rm misses}\frac{y_i^{-p-1}}{2^p\Gamma(p)} .
  $$
  Use $d=0$ if location is held, and any real $d$ if free.
  Taking the supremum also allows $L\to\infty$.

The weak limit here is a point mass. The displayed products retain
information about how quickly density is lost away from it.

### Why the list suffices

Consider an escaping sequence, taking subsequences as in the closure
proof. For $h\to\infty$ the polynomial envelope excludes $s\to\infty$
and location escape at bounded positive scale. For $s\to0$ one
observation separated from $m=\mu+b$ kills the product by using
$N>n$. Concentration of the center at a constant sample would already
give a spike by the atom constructions. Otherwise use the normal limit.

For bounded $h$, a diverging location loses by $|y|f\le\sup q$.
For $h\to0$ the same bound suffices away from a hit. A hit with
$\delta\to0$ would give the fixed-rate spike since $\lambda\to0$.
When $\delta$ is bounded below, $E W^{-1/2}=O(\sup q/\delta)$,
by the comparison for $W<\delta^2$ above and integrating $W^{-1/2}$
against log Lebesgue measure above $\delta^2$. Hence even the maximum
density vanishes.

Take now $h$ with a finite positive limit. Away from the limiting
location, densities converge locally uniformly to the indicated
densities, or to zero if $\max(a,|b|)$ goes to zero or infinity.
For the latter statement split the $T$ integral into a compact interval
and tails. On the tails use the first kernel integral and the uniform
decay of $q$. On the compact part use the normal bound for $a\to\infty$,
the second integral for $|b|\to\infty$, or Gaussian decay for
$a,b\to0$. For finite nonzero limiting scale the same compact split
gives the density limits, using concentration of the second integral
when $a\to0$.

It remains to control a possible hit. When $\delta$ stays bounded
below and $a\to\infty$, $E W^{-1/2}\to0$. Indeed on bounded $W$
use the preceding comparison near zero (now with bounded $\lambda$
and $\delta\gamma$) and $q(\log(\delta^2/w))\to0$ if $\delta$
stays bounded. For diverging $\delta$ the same comparison gives
$O(1/\delta)$. With bounded $a$ and $\delta$ bounded below, $D$ is
bounded away from zero. More generally use these bounds on $V$:

* If $D$ stays positive in the limit, $E V^{-1/2}$ and the supremum
  of the $V$ density stay bounded. If $G$ does also, both bounds
  hold with any additional positive power of $V$.
* If $D\to0$ and $\delta\to0$ at a hit, the index must be held
  above $1/2$ to survive the spike test. Then $E V^{-1/2}$ stays
  bounded. The density of $V$ stays bounded for $\lambda\ge1$.
  Positive powers cause no problem at infinity as $G$ stays positive.

These statements follow by integrating or bounding
$v^{\lambda-1}\exp[-(D/v+Gv)/2]$, whose integral stays positive and
finite. The moment bound gives $f\le C/a$, the density bound gives
$f\le C/|b|$. When both hold with powers as above, one has
$f(\mu+y)\le C_N R^{-1}(1+|y|/R)^{-N}$ for $R=\max(a,|b|)$,
by the same transfer of powers as in the normal case. For $|b|=O(a)$
the moment bound with powers alone suffices. Thus collapse loses
on nonconstant samples in these cases. At a positive limiting $a$,
domination gives ordinary continuity at a hit. At $a\to0$ with
finite nonzero limiting $b$, the one-sided density gives zero at
the endpoint if its mixing density tends uniformly to zero there.
For shape one the second integral gives the upper bound of the
inside value since the limiting exponential density has its maximum
at zero. It is realized even with held location by taking
$\alpha=t,\ \beta=t-c,\ \delta=o(1/t)$, using the Bessel equivalent
at the hit. Here $c$ is the desired exponential rate.

For $D\to0$, $1/2<\lambda<1$ and $|b|/a\to\infty$ with bounded $a$,
both rates must be free. A hit at the favored extreme was already
removed. A miss on the wrong side contributes an extra factor
$\exp(-2|\beta y|)$ by reflection, overwhelming every power of
$1/a$ since $|\beta|a\to\infty$. This covers the remaining gamma
case. If $a\to\infty$ the moment bound alone suffices.

Finally consider $a,b\to0$ with $G\to0$ and a hit. We must have
held $\lambda=-p<0$, $\delta\sim\sqrt{2p}\,a$, $\gamma\delta\to0$,
$|\beta|\delta^2\to0$. The normalizer is asymptotic to
$2^p\Gamma(p)\delta^{-2p}$. At bounded tilt, the normal bound at a
hit is $(1+o(1))\Gamma(p+1/2)/(\delta\sqrt\pi\,\Gamma(p))$,
attained to first order at the exact location. Misses divided by
$\delta^{2p}$ converge to the factors in the first critical product,
or vanish if $\alpha\to\infty$. This proves the first rule and its
sharpness by holding location at the knot.

If $|\beta|\to\infty$, put $u=\alpha\delta^2\to0$. Each miss has
density asymptotic to
$$
 \frac{u^p |y|^{-p-1}}{2^p\Gamma(p)}
 \exp\{\beta y-\alpha |y|\}
$$
using its **current** displacement. Indeed
$\alpha(\sqrt{y^2+\delta^2}-|y|)=O(u)$.
A wrong-side miss wins against every power of $\alpha$, and the
remaining factor $\delta^{2p(n-m)-m}$ is bounded by the fixed-rate
test. For a favored extreme $m\le p(n-m)$. The hit density is
$O(1/u)$ since it is $O(1/\delta)$ for $\alpha\delta\le1$ and
otherwise $O(1/|\beta|\delta^2)$ when $|\beta|\sim\alpha$.
More generally if $\alpha\delta$ stays bounded use $O(1/\delta)$,
and if it diverges then $|\beta|\sim\alpha$ follows from
$\gamma\delta\to0$. Thus only equality can contribute, and
$L=\alpha\delta\to0$ loses even there.

Reflect toward positive drift. For $L$ bounded away from zero
$\beta/\alpha\to1$ and $W/\delta^2$ has the inverse gamma limit above.
The density of $Y/u$ converges to $g_L$ along finite positive limits
of $L$ by Gaussian integration. For $L\to\infty$ use the second
integral against the mixing density, which converges uniformly,
vanishes uniformly near zero and has uniformly vanishing tails.
This gives the inverse gamma density also at zero, with value zero
there. In either case diverging arguments lose by the first integral.
Hence the second critical product bounds the limsup. Realize every
finite $L,d$ allowed there with $\alpha=L/\delta$,
$\beta=\alpha-1/\alpha$ and $\mu=z-ud$. In particular the optimum
miss factor does not require a positive limiting gap in the rates.

Every candidate is thus approached by a compatible sequence, and
every escape is bounded by these candidates in the absence of spikes.
They have bounded supremum, since otherwise diagonal approximation
would give a sequence diverging in likelihood, excluded by the same
subsequence bounds (each limiting product above is finite). A value
strictly above $B$ confines a maximizing sequence to a compact interior
set. An interior point equal to $B$ is itself optimal if nothing
exceeds it. This proves the comparison.

## Uniqueness and regularity

On the two tails the log density has linear slopes $-(\alpha-\beta)$
on the right and $\alpha+\beta$ on the left, and coefficient $\lambda-1$
on $\log|x|$. The right constant minus the left constant is $2\alpha\mu$.
After these four parameters are recovered, the coefficient of $1/x$
on the right recovers $\delta^2$ through the term $-\alpha\delta^2/2$.
Indeed expand $r=|x-\mu|+\delta^2/(2|x-\mu|)+O(|x|^{-3})$ in the
Bessel equivalent with its first correction. This proves identifiability.
It also separates VG ($\delta=0$) from an interior law. The heavy
tails, half-line supports and Gaussian tail slopes separate the other
boundary laws from the interior.

The expansions can be differentiated on compact interior neighborhoods.
For example use the integral for $K_\nu(z)$ over $t>0$ with integrand
$e^{-z\cosh t}\cosh(\nu t)$, put $t=u/\sqrt z$ and expand under
Gaussian domination after extracting $e^{-z}$. For bounded order and
$z\ge1$, the order derivatives introduce only powers of $t$ and the
exponential of a bounded multiple of $t$. For derivatives in $1/z$,
Taylor remainders of the hyperbolic functions are bounded by a
polynomial in $u$ times $e^{C u}$, integrable against $e^{-u^2/2}$.
This gives uniform bounds through three derivatives. Differentiating
the recovery argument rules out any nonzero direction with zero score.
Log derivatives have polynomial envelopes and the densities have a
common exponential envelope. Thus square roots are differentiable
in quadratic mean and every free block of Fisher information $I$ is
positive definite.

For $j$ free coordinates and $n>2j$, almost every real sample has
**at most one interior global maximum**. Apply the
[analytic root argument](2026-12-29-sas-geometry.md#generic-uniqueness-for-larger-samples).
On compact parameter sets differentiability of the maximized likelihood
in the observations forces two optimizers to have identical observation
scores at every data point. Their difference is real analytic and
not identically zero by identifiability. Stratify by the finite
multiplicities of these roots. Applying the implicit function theorem
to the derivative one order below each multiplicity gives countably
many local graphs of the sample over pairs of parameters. Their
projections have zero $n$-dimensional volume. Exhaust the parameter
space by compacts. This does not decide ties with excluded faces.

Small samples really can have multiple optima. At fixed $\lambda<1$
and $\beta=0$ take two observations $\pm M$ with only location free.
The likelihood at $M$ divided by that at zero grows as a positive
constant times $M^{1-\lambda}$ by the same tail equivalent. Symmetry
then forces at least two distinct maxima for large $M$. The argument
also works for every pair with sufficiently large separation.

## Fixed interior truth

Assume iid observations from an interior law satisfying the holds.
The following results concern **exact global** likelihood maximization.

* With $\delta,\mu$ free there is no MLE at any sample size for a
  free index or held $0\le\lambda\le1/2$. With both rates also free,
  extend the interval to $0\le\lambda<1$.
* In every other case, almost surely for all sufficiently large $n$
  there is a unique interior MLE, consistent for the truth, and
  $\sqrt n(\hat\theta-\theta_0)\Rightarrow N(0,I^{-1})$ on the free
  coordinates. Negative held indices have only finitely many possible
  spiking sample sizes almost surely, since the data are distinct.
  A fixed location almost surely never hits the sample.

Here is the global step. Work on the probability-one event of empirical
weak convergence, convergence of the average true log density and the
spacing bounds below. Follow any sequence doing at least as well as
truth, passing to subsequences in the closure proof. For $h\to\infty$
the polynomial bound excludes $s\to0$: two separated bounded intervals
each carry a positive empirical fraction, so for every center one
fraction pays $N\log(1/s)-O(1)$ against the possible $\log(1/s)$
gain per observation. Choose $N$ large enough. Diverging scale or
center loses by the same bound. Otherwise use the normal density
limit.

For bounded $h$ the upper envelope away from location is
$C+\log^+(1/|x-\mu|)$ on the log scale. At a held location its positive
singularity is integrable. Uniformly over moving locations this
singularity has negligible average on shrinking neighborhoods after
deleting the nearest observation. Indeed the minimum spacing exceeds
$n^{-4}$ eventually almost surely by bounded true density, a union
bound and Borel–Cantelli. The empirical cdf error is eventually
$O(\sqrt{\log n/n})$ by the Dvoretzky–Kiefer–Wolfowitz inequality.
Integrating the fraction with $|x-\mu|<e^{-t}$ from $T$ up to
$4\log n+\log 2$ after deletion gives at most $C e^{-T}+o(1)$,
with no remaining tail.

For free location we must account for the deleted observation.

* If $\delta$ is bounded below, the negative half moment bounds
  above give a uniform density bound for bounded $h$. If $\delta$
  tends to zero, $h\to0$ is excluded by the nonspiking assumptions.
* At a positive finite limiting $h$ with $\delta\to0$, the index is
  held. For positive index it exceeds $1/2$, and if below one at
  least one rate is held so $\beta$ is bounded. For negative index
  $D$ stays positive. The preceding bounds therefore give a uniform
  maximum density unless $R=\max(a,|b|)\to0$, in which case it is
  at most $C/R$. For positive index below one and large $a$, use
  just $C/a$.
* On collapse, a positive fraction on a bounded interval separated
  from the limiting location has density at most $C R^\epsilon$ for
  some $\epsilon>0$. For a divergent location choose any fixed
  bounded interval. In the positive-index and two-positive-coefficient
  cases use the polynomial bound. In the inverse gamma case take
  $\epsilon=p$ by the miss estimates, since
  $\alpha\delta^2\le C(|b|+a)$, and bounded $\alpha$ gives
  $O(\delta^{2p})$ uniformly off the center. The fraction's loss
  absorbs the single possible gain $\log(1/R)/n$ in the average.
  The spacing bound controls the rest.

Consequently for every surviving subsequence the limsup of the
average log density is at most the expected log of the limiting
density. To see this, first restrict to compact intervals away
from the limiting location, truncate logs below at $-M$ and use
local uniform density convergence. Outside use the positive-part
bounds just proved, empirical tightness and then send $M$ to infinity.
Cases with density vanishing off a possible knot give minus infinity.
The Kullback–Leibler inequality and separation leave only the true
interior parameters. This subsequence argument also confines all
upper level sets at the true likelihood to a compact interior
neighborhood eventually, giving existence. Uniform Hessian convergence
on a small closed ball follows from the derivative envelopes. Negative
definiteness there gives uniqueness, and the score expansion gives
the asserted normal law.

### Interior distances

Use $H^2=1-\int\sqrt{fg}$. In any interior chart,
$H^2(P_\theta,P_{\theta+d})=d^\top I_\theta d/8+o(\|d\|^2)$
uniformly on compact subsets. For bounded moving offsets on the
$n^{-1/2}$ scale the limiting log likelihood is the Gaussian shift
$u^\top Z-u^\top I u/2$ with $Z\sim N(0,I)$. Profiling free nuisance
coordinates projects in this metric, giving the Schur complement.
In a sufficiently small interior ball distances are equivalent to
Euclidean distances and the packing number at separation $\epsilon$
in radius $r$ has order $(r/\epsilon)^j$ for $0<\epsilon<r$ by volume
comparison. This local experiment exists even when the global
likelihood diverges.

## The skew t experiment

At a fixed right-hand face $\lambda=-p<0,\ \alpha=\beta>0,\ \delta>0$,
put $t=\alpha-\beta\ge0$. Reflect for the other side. Exclude the
symmetric Student corner $\alpha=\beta=0$ from this argument.
With $\eta=(p,\alpha,\delta,\mu)$, denote the face density by
$f_\eta$ and $M_\eta(t)=E_\eta e^{-tX}$. The exact density at gap $t$
is $f_\eta(x)e^{-tx}/M_\eta(t)$. Its right face tail is
$$
 f_\eta(x)\sim C x^{-p-1},\qquad
 C=(\alpha\delta^2/2)^p/\Gamma(p).
$$
The left tail is exponentially light. These statements and derivatives
in $\eta$ follow from the Bessel expansion. At fixed face the free
nuisance scores have positive definite information $J$ by the same
tail recovery as before. Their derivatives have at most logarithmic
growth on the heavy side and polynomial growth on the light side.
Use just the free coordinates of $\eta$. When tilt is held and
$\alpha$ free substitute $\alpha=\beta+t$ and delete the $\alpha$
nuisance coordinate.

### Rates and distances

At fixed $\eta$ the affinity at gaps $t,t'$ is
$M_\eta((t+t')/2)/\sqrt{M_\eta(t)M_\eta(t')}$. In particular,
as $t\downarrow0$ the squared distance from the face is equivalent to
$$
\begin{cases}
 (C/2)t^p\int_0^\infty(1-e^{-v/2})^2v^{-p-1}\,dv & p<2,\\
 (C/8)t^2\log(1/t) & p=2,\\
 (\operatorname{Var}_\eta X/8)t^2 & p>2 .
\end{cases}
$$
For $p\le2$ integrate the squared change before normalization, using
$v=tx$ and at two the truncated second moment $C\log(1/t)$.
The normalizing change is negligible in square-root norm since
$|1-M_\eta(t)|$ is $O(t^p)$ below one, $O(t\log(1/t))$ at one and
$O(t)$ above one. Above two use ordinary mean-square differentiation.

For $n$ observations let $t=u/B_n$, with
$$
 B_n=(nC/p)^{1/p}\ (p<2),\quad
 B_n=\sqrt{(C/2)n\log n}\ (p=2),\quad
 B_n=\sqrt n\ (p>2).
$$
Move nuisance by $h/\sqrt n$. For $p<2$ define
$$
 S_n=\sum_i X_i/B_n-nE[(X/B_n)1_{\{X\le B_n\}}],\qquad
 K(u)=\int_0^\infty(e^{-uv}-1+uv1_{\{v\le1\}})p v^{-p-1}\,dv .
$$
Then $S_n\Rightarrow S$ with $\log E e^{-uS}=K(u)$. The limiting
log likelihood relative to truth is
$$
 h^\top Z-h^\top J h/2-uS-K(u),\qquad Z\sim N(0,J)
$$
with independence. At $p=2$ replace $S$ by a standard normal and
$K(u)$ by $u^2/2$. Above two use the joint Gaussian shift with
information $I$ of the nuisance and $EX-X$ scores. If tilt is held,
add the face $\alpha$ score to the gap score above two. The extra
movement is negligible through two since $\sqrt n/B_n\to0$ there.

For details, on $x>0$ the scaled measure $nP(X/B_n\in dv)$ below
two tends to $p v^{-p-1}dv$ and is bounded by a constant times it.
The light side contributes $O(n/B_n^2)$ after compensation. Thus the
[compensated calculation](2026-12-29-gig-faces.md#below-two)
applies also here, including the characteristic functions. At two
center the sum by its full mean and use
$nE[X^2 1_{\{|X|\le B_n\}}]/B_n^2\to1$. The nuisance cross term
through two is bounded on bounded local sets by a constant times
$$
 \sqrt n E[(1+\log(1+X))\min(1,X/B_n)1_{\{X\ge0\}}]
 +O(\sqrt n/B_n)
$$
where the integrand is defined as zero on the negative half-line.
It vanishes by first moments above one, and below or at one by
$\min(1,x)\le x^r$ with $p/2<r<p$. The same bounds apply to the
shift of the normalizer, uniformly along the shrinking nuisance
segment (allow an arbitrarily small loss in the exponent). Together
with the ordinary face likelihood expansion this gives joint
convergence uniformly on compact local sets. Above two the Hessian
is continuous from the right by integrability. Positive definiteness
follows from the linear growth of the gap score on the heavy side.

For two bounded convergent local alternatives with limits $z,z'$,
$nH^2$ tends to
$$
 [\Psi(z)+\Psi(z')]/2-\Psi((z+z')/2)
$$
where $\Psi=h^\top Jh/2+K(u)$ through two and $\Psi=z^\top I z/2$
above. Indeed the product affinity is the expectation of the geometric
mean of the two likelihood ratios. These are uniformly integrable
since each converges to a ratio of mean one. Take the negative log of
the limiting product affinity. This proves that local nuisance movement
does not reduce the leading gap distance through two. Above two project
out the nuisance scores. This also gives two-point lower bounds at
scale $1/B_n$: a sufficiently small fixed local separation leaves
product total variation bounded away from one.

### Which fits select the face?

With the face compatible and the fixed-truth spike regimes excluded,
the **exact** likelihood, extended to proper faces, selects this face
with limiting probability
$$
 0\quad(0<p\le1),\qquad 1-1/p\quad(1<p<2),\qquad
 1/2\quad(p\ge2).
$$
Here the exclusion means $\lambda,\delta,\mu$ cannot all be free.
For a held negative index the fixed-truth spike regimes are absent.
The local experiment itself needs no such exclusion.

To see the global reduction, repeat the compactness argument for
interior truth. The face density is bounded with integrable log
density. Intervals of positive mass, the spacing argument and the
density upper bounds still apply. Use the true face likelihood as
benchmark, approachable on every finite sample. The only possible
maximizing limit is this same face by the tail and support arguments.
The same proof confines nearly maximizing interior sequences to any
fixed neighborhood of the face eventually. Thus maximization can be
restricted to a small closed half-ball, including only the indicated
face. Approximation from the interior makes this reduction valid
also for a competing excluded limit.

There is strict concavity in a sufficiently small such neighborhood
with probability tending to one. In the unrestricted chart the
nuisance block of the average Hessian tends to $-J$ as the neighborhood
shrinks, by the face derivative envelopes and differentiation of
$\log M_\eta(t)$. The gap curvature is $-\operatorname{Var}_{\eta,t}X$.
Through two its magnitude diverges as the true point is approached
by Fatou applied to squared differences of independent copies. Each
mixed derivative divided by this standard deviation vanishes: it is
a covariance with a uniformly square-integrable nuisance score.
Truncate that score to a compact interval, where the covariance
divided by the standard deviation vanishes since
$E|X|/\sqrt{\operatorname{Var} X}\to0$ for the approaching laws.
The latter follows by cutting off $|X|$ at a large constant, applying
Cauchy–Schwarz and using uniform tightness. Control the discarded
score by Cauchy–Schwarz as well. Above two use continuity and positive
information. The held-tilt restriction is affine, so preserves the
concavity. At $t=0$ take continuous limits.

The compact argmax and sphere argument in the
[GIG analysis](2026-12-29-gig-faces.md#global-fit-and-exact-selection)
now applies locally. The scaled optimizer converges to the maximizer
of the displayed experiment over $u\ge0$. Below two this is the
minimum of $uS+K(u)$ in the gap coordinate, at two the positive
part of a centered normal, and above two the information projection
onto the half-space. For $p\le1$ the limiting gap is strictly positive
almost surely. For $p>1$, to determine exact selection use the sign
of the inward derivative at the fitted face. The face nuisance estimate
has error $O_P(1/\sqrt n)$. Through two the sample derivative divided
by $B_n$ therefore differs by $o_P(1)$ from $(nEX-\sum X_i)/B_n$
because the face mean is smooth above one. This includes the extra
held-tilt term. Its limiting sign gives the displayed probabilities
by the [stable sign calculation](2026-12-29-gig-faces.md#global-fit-and-exact-selection).
Above two the adjusted derivative has the centered efficient normal
limit. None of the sign variables has an atom at zero. Under bounded
moving alternatives use the limiting likelihood ratio to tilt these
joint limits. This proves the gap rate is attainable locally for
these exact fits.

## Concentrated mixing distribution

The case `151/gh/extreme/83` in
[#158](https://github.com/JonasMoss/univariateML/issues/158) has
$\delta^2\gamma^2$ above the binary64 maximum, although the mode in
log variance and its exponential are both representable. Rounding the
log mode before forming $y-\beta w$ loses the displacement that
determines the log density and small tail. Compute
$h=\sqrt{\lambda^2+\delta^2\gamma^2}$ with a common exponent removed
from $\lambda$ and the product $\delta\gamma$. Keep the product
residuals in a three-word expansion. Restore the scale on $\beta w$
only after multiplying by the tilt, using $w=(h+\lambda)/\gamma^2$
for nonnegative index and $w=\delta^2/(h-\lambda)$ otherwise.

For a reference, put $L(t)=\lambda t-(\delta^2 e^{-t}+\gamma^2 e^t)/2$
and $z(t)=s(y e^{-t/2}-\beta e^{t/2})$, with $s=1$ for an upper
tail and $-1$ for a lower tail. Compare the maximum of $L$ with
the maxima of $L-z^2/2-t/2$ for density and $L-z^2/2$ for the
small tail. Each is an ordinary log GIG kernel plus a constant.
For the latter, the peak has $z>0$. The upper bound using
$L-(z_+)^2/2$ has the same peak, since $(z_+)^2$ is convex by
piecewise differentiation. Every kernel has negative second
derivative of magnitude at least $\delta\gamma>10^{155}$ away
from the join, so its integral divided by its peak height is below
one by Gaussian domination.

For these inputs all three log modes are between 0 and 30. Within
$10^{-200}$ of each mode, the second derivative magnitude is below
$10^{200}$, so the drop is below one. In the tail calculation $z$
there is positive and below $10^{120}$. The elementary Mills bound
$\Phi(-z)\ge e^{-z^2/2}z/(\sqrt{2\pi}(1+z^2))$ for $z>0$ suffices
here since $z>1$. Integrating on just this interval bounds all log
corrections including normalizers and density constants by 2000 in
total, negligible against the smallest log magnitude above $10^{127}$.
The script evaluates the peaks at 150 decimal digits. It checks both
index signs and both tail directions among the examples.

## Broad mixing distribution

For [#157](https://github.com/JonasMoss/univariateML/issues/157) take
the binary64 value $z=3.5889952566836855\times 10^{-73}$ and
$(\lambda,\alpha,\beta,\delta,\mu)=(z,2z,z,z,-z)$. At the log-variance
mode the conditional standard deviation exceeds $10^{35}$. Two upper
quantiles in the sweep are of orders $10^{-60}$ and $10^{-70}$.
When the area of the log-variance kernel relative to its peak exceeds
32, the solver expands the bracket by factors of $2^{32}$ while safe.
Within the bracket it uses $u=\operatorname{asinh}(|x-\mu|/\delta)$
when representable. A Newton step in displacement divided by
$\sqrt{\delta^2+(x-\mu)^2}$ gives the corresponding step in $u$.
The accuracy check on the step stays in observation units.

An independent check uses the index-zero law. In
$v=\log(W\gamma/\delta)$ its mixing density is proportional to
$\exp(-\sqrt3 z^2\cosh v)$. Changing the index to $z$ tilts by
$e^{zv}$. On $|v|\le1000$ this factor differs from one by less
than $4\times10^{-70}$. Beyond 1000 both kernels have negligible
integrals (bound each by its tangent exponential there, where
$\sqrt3 z^2\cosh(1000)>10^{280}$). Hence both the normalized mixing
and observation probabilities change by less than $10^{-68}$.

At index zero the elementary $K_{1/2}$ formula and
$x=-z+s z\sinh u$, $s=\pm1$, give the outward probability
$$
\frac{1}{2K_0(\sqrt3 z^2)}
\int_u^\infty \exp(-a e^t-b e^{-t})\,dt,\qquad
a=(2-s)z^2/2,\quad b=(2+s)z^2/2.
$$
For $u>0$ the integral lies between $e^{-b} E_1(a e^u)$ and
$E_1(a e^u)$. At the two test points $a e^u<10^{-130}$, so the
replacement $E_1(w)=-\gamma_{\rm Euler}-\log w+O(w)$ suffices.
The script checks the two bounds on either side of the proposed
root. These are numerical reference calculations without a claim
of directed rounding. Reproduce the original sweep with
`just dpqr-sweep --case 151/gh/extreme/24 gh`.

## Numerical checks and scope

Run `python3 -W error dev/research/evaluations/2026-12-29-gh-geometry.py`
from the repository root with mpmath. The [script](2026-12-29-gh-geometry.py)
uses 85 decimal digits (150 for the concentrated case), Bessel integrals
and direct inverse gamma quadrature. It checks three spike exponents, the off-location path,
both critical products, the two normal constructions, a separated
pair with index $0.75$ and five skew t distance regimes. With
$\alpha=2,\delta=1,p=2$ and displacements $0,1,2$, it gives a face log
likelihood of $-4.086280720285978$. The R tests also use `besselK`.
At gap $10^{-23}$ the leading logarithmic distance at $p=2$ has
relative error about 1.6 percent. These are checks of selected values.

The [fitter](../../../univariateML-cpp/include/cppunivariate/distributions/gh/README.md)
does not optimize every comparison above. Exact estimator results do
not certify local candidates. The analysis does not give a full
classification of small-sample ties or joint experiments at all
intersections, including the symmetric Student corner. The moving
alternatives keep the base index fixed. Independent proof review,
uniform inference across changing indices and formal verification
remain separate from the evidence for
[#151](https://github.com/JonasMoss/univariateML/issues/151).
