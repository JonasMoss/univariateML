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
