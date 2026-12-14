# Weak closure for eleven shape families

Written proof for laws on the real line. These rules work for **every**
subset of the reported coefficients held at admissible finite values,
including mathematical slices absent from the [base atlas](../existence-atlas/atlas.csv).
A coordinate sent to a boundary must be free. Unless specified otherwise
each remaining free coordinate ranges independently over its stated
domain. Apply holds to the reported coordinates, including the stated
location or moment as specified below. A held moment can be lost
in a weak collapse. The comparisons below concern
entries in the [pointwise map](../asymptotics-coverage/global.csv).
A missing entry can have a proof elsewhere. No maximization or numerical
transfer follows from weak convergence alone. For additional
estimator proofs see [Student at normal truth](held.md#student-at-normal-truth)
and [Huber with held nuisance coefficients](held.md#restricting-a-separated-likelihood-process).
For the remaining holds see the [SGED uniform theorem](sged-fits.md),
[two-piece normal at half-normal truth](snorm-fits.md),
[slant selection with a moving endpoint](slant-fits.md) and
[skew-Student at skew-normal truth](st-normal.md).
For the masks outside the atlas see the [eight Student fits](extra-student.md)
and [shape-only Tukey lambda](extra-single.md#tukey-lambda-shape).

For the fitted branches use the dossier bounds on estimated shapes.
The unrestricted mathematical families additionally allow all positive
GED powers, every positive ordinary Student df, and all real Tukey
shapes. Finite held values remain fixed. The extra finite members of
an unrestricted family are included simply by allowing those shapes
in the formulas. Large shape symbols such as $\nu=\infty$ denote limits.

## How to use the formulas

In each ordinary chart below $X=c+W Z$ with $W>0$. On any subsequence
where the compactified shape converges to one of the listed proper
kernels, $Z$ converges to a nonconstant random variable with a continuous
CDF strictly increasing on its support interval. The affine convergence
of types argument now says exactly what is possible.

* A nonconstant law requires finite $c\to c_*$ and $W\to W_*>0$
  and is the corresponding affine image of the limiting kernel.
* A constant law requires $W\to0$ and $c\to c_*$. It is $\delta_{c_*}$.
* Equivalently one can check all convergent shape subsequences and
  require a common resulting law, including for nonidentifiable shapes.
  Indeed two separated interior quantiles force bounded widths and
  locations under tightness. Every cluster pair then gives the indicated
  law and a fixed kernel identifies that pair by its quantiles.

For the [Hellinger closure](topology.md), keep precisely the
nonconstant limits. Indeed the densities in each nondegenerate affine
limit below converge pointwise away from limiting support endpoints
and joins. This follows from the radial density formulas (including
the Student gamma ratio limit), the normal or Student selection factor
at finite and infinite slants, and the common Huber scale. For finite
Tukey shapes use convergence of the quantile and its derivative
locally uniformly on the open probability interval, then inversion
at interior points. Outside a finite limiting support the densities
eventually vanish. Scheffé's lemma gives total variation convergence
on every such subsequence and hence on the whole sequence. Atoms are
singular to every finite trial law.

The three exceptions requiring separate analysis are GED power tending
to zero, ordinary Student df tending to zero, and divergent Tukey shape.
They can only give atoms or lose tightness. Proofs are below.

## A common moment chart

This chart covers GED, SGED, skew normal of the two-piece type,
and both moment-parameterized Students. Write $M,S$ for reported
mean and SD. Set $w=1/(1+\xi^2)$ for two-piece skew $\xi>0$,
and $w=1/2$ in the symmetric models. Let $R$ be the absolute value
of a symmetric unit kernel. Independently of $R$, use
$$
 Z=\begin{cases}
   -wR &\text{with probability }w,\\
   (1-w)R &\text{with probability }1-w.
 \end{cases}
$$
At $w=0$ the law is right-sided and at $w=1$ left-sided.
Write $H=E R$, $J=E R^2$. Direct calculation gives
$$
 A=H(1-2w),\qquad D^2=J[w^3+(1-w)^3]-A^2,\qquad
 W=S/D,\qquad c=M-WA.                                      \tag{1}
$$
Indeed the side probabilities are proportional to the widths,
$c$ is the join and $W$ is the sum of the two widths. On either
side the density is the corresponding positive radial density divided
by $W$, evaluated at distance over that side's width. This verifies
the dossier parameterizations. The kernels used here are

| Radial law | $H$ | $J$ |
|---|---|---|
| GED with density proportional to $\exp(-r^\nu)$, $r>0$ | $\Gamma(2/\nu)/\Gamma(1/\nu)$ | $\Gamma(3/\nu)/\Gamma(1/\nu)$ |
| Absolute ordinary $t_\nu$ for $\nu>2$ | $\sqrt{\nu}\,\Gamma((\nu-1)/2)/(\sqrt\pi\,\Gamma(\nu/2))$ | $\nu/(\nu-2)$ |
| Absolute standard normal | $\sqrt{2/\pi}$ | $1$ |

These follow by gamma or beta integration. Finite positive GED powers
vary continuously in law and moments, and at $\nu=\infty$ the radial
law is uniform on $[0,1]$ by dominated convergence. Student radii
converge to the absolute ordinary $t_2$ at two and to the absolute
normal at infinity by the normal over chi-square representation.
$H$ is continuous at both ends, and $J$ diverges only at two.
Coupling the side choice by a uniform variable proves joint continuity
in $w$ and shape, even at the corners.

Where $J$ is finite on a compact shape range, $D$ is bounded above
and away from zero by continuity and nondegeneracy, including at
$w=0,1$. Thus for nonconstant limits use (1) with the limiting $M$
and $S>0$. **Every such law is attainable** by taking the free shapes
to the indicated limits and keeping the moments fixed. An atom needs
free SD tending to zero and the mean tending to its location, subject
to the additional collapse paths at df two or GED power zero.

At $\nu\downarrow2$ for either Student, $D^2\sim J[w^3+(1-w)^3]$
uniformly in skew because the bracket is at least $1/4$ and $H$ stays
bounded. Positive limiting $W$ requires **both df and SD free**, with
$S=W D$ diverging. Conversely choose any $W>0$, take $S_n=W D_n$
and keep $M$ fixed, imposing a held mean as
$c=M-H_2(1-2w)W$ with $H_2=\sqrt2$. This yields exactly the $t_2$
laws below. If instead $S_n/D_n\to0$ the atom is at the limiting
mean, even with a positive held SD. Diverging $S_n/D_n$ loses tightness.

For finite radial shapes the two positive widths identify the unique
mode and the two side masses recover $w$. One-sided laws identify the
join by support. On each surviving side the log density drop is a
power or a Student log penalty, so the tail order fixes the power or
df and then the side width. Normal is GED power two after rescaling.
The sole ambiguity in this chart within a family of nonconstant laws
is the uniform limit discussed next.

## GED

For [GED](../../../univariateML-cpp/include/cppunivariate/distributions/ged/README.md)
use (1) at $w=1/2$. Estimated $\nu$ has floor one. With $\nu$ free,
$\nu\to\infty$ gives exactly the uniform on
$[M-\sqrt3 S,M+\sqrt3 S]$. This includes all four combinations of
holds on the moments, all indexed. With $\nu$ held positive, even
below one, there is no new nonconstant law. The only fitted collapse
uses free SD. See below for the unrestricted small-power path.
At the finite fitted floor one the Laplace member has no separate
entry with mean held or with both mean and SD held.

## SGED

For [SGED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md)
use the same power rule with variable $w$.

* Free skew gives both translated half-GEDs at any compatible finite
  power. Their endpoint and surviving width are $c,W$ from (1),
  including when either or both moments are held.
* Free power gives the same uniform interval as GED for **every**
  skew fraction. Indeed $Z$ is then uniform on $[-w,1-w]$,
  $A=1/2-w$ and $D=1/\sqrt{12}$. Thus simultaneous power and skew
  escape produces no further law, and oscillating skew also works.
* At finite positive power, $\xi=1$ gives symmetric GED. Power two
  gives the two-piece normal, including half-normals at the two skew
  ends. Power one gives two exponential sides or a single exponential.

The two half-law directions are indexed for every skew-free mask.
Uniform rows are missing when SD is held and power free. These are
the four masks holding `sd` alone or additionally holding mean, skew or
both. Held SD fixes the width of this uniform law. At the finite
fitted floor one, the shape-only mask holding mean, SD and skew
has no separate unit-power entry.

## SNORM

For [SNORM](../../../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md)
use the absolute normal radius in (1). Free skew gives both half-normal
limits, including with either or both moments held. The map only lists
the all-free case. The three omitted masks are equivalent to SGED with
power held at two, including its moment constraints. Symmetric skew
gives the ordinary normal.

## STD

For [STD](../../../univariateML-cpp/include/cppunivariate/distributions/std/README.md)
use $w=1/2$ and $\nu>2$. The ordinary Student scale is
$W/2=S\sqrt{(\nu-2)/\nu}$. Free df gives the normal with limiting
mean and SD and, only with SD free, ordinary $t_2$ with arbitrary
positive scale. Both $t_2$ rows are represented. The normal is missing
with mean, SD or both held. With df free a fixed positive SD still
permits collapse to the mean at two.

## SSTD

For [SSTD](../../../univariateML-cpp/include/cppunivariate/distributions/sstd/README.md)
use the Student radius in (1).

* At finite $\nu>2$, free skew gives the two half-$t_\nu$ limits.
* Free df tending to infinity gives SNORM for finite positive skew
  and, with skew also free, either half-normal. At $\xi=1$ the
  finite and normal models reduce respectively to STD and normal.
* Free df and SD give the two-piece ordinary $t_2$ face. With skew
  also free its two extreme fractions give the half-$t_2$ laws.
  There is no positive-width $t_2$ when SD is held, even along
  joint skew escape. A free df always permits collapse at two.

The all-free SNORM entry is missing. The
[normal-face theorem](../evaluations/2026-12-05-asymp-twopiece-report.md)
uses an arbitrary held set, including the empty set.
The [half-law result](../evaluations/2026-12-13-twopiece-half.md)
includes both orientations and limiting df two for free SD and df.
With only skew free (mean, SD and df held), both half faces
remain accessible. The extra mathematical mask holding df, SD and
skew permits only translation, so has no extra boundary laws.

## Ordinary scales and slant

Use independent standard normals $G_0,G_1$ and an independent
$Q_\nu\sim\chi^2_\nu$. Put
$$
 B_\nu=\sqrt{\nu/Q_\nu},\qquad B_\infty=1,\qquad
 K_{\nu,\delta}=B_\nu
 \left(\delta|G_0|+\sqrt{1-\delta^2}G_1\right),\qquad
 \delta=\alpha/\sqrt{1+\alpha^2}.
$$
Take $\delta=\pm1$ for infinite slant. The ordinary location-scale
parameters $l,b$ give $X=l+b K_{\nu,\delta}$. Indeed the normal in
parentheses has the conditional distribution of
$\delta G_0+\sqrt{1-\delta^2}G_1$ given $G_0>0$. The same conditioning
after division by the common chi-square factor gives the Azzalini
skew-$t$ density. To check it at a standardized value $x$, before
conditioning on the sign the posterior $Q_\nu$ has law
$\chi^2_{\nu+1}/(1+x^2/\nu)$ by the normal likelihood. The conditional
probability of the positive sign is therefore the $t_{\nu+1}$ CDF
at $\alpha x\sqrt{(\nu+1)/(\nu+x^2)}$, multiplying the symmetric
density by twice this probability. The normal case has factor
$2\Phi(\alpha x)$. In particular $|K_{\nu,\delta}|$ has exactly
the absolute ordinary Student law regardless of slant.

These kernels are jointly continuous in distribution up to the
slant ends and infinite df by the representation, including simultaneous
approaches. At every positive limiting df (possibly infinite) apply
the affine rule with $c=l,W=b$. The location and scale keep their
ordinary meanings, even for half laws where $l$ becomes the endpoint.
Atoms require free scale shrinking to zero, at the limiting location,
including the df-zero qualification below.

For identification, infinite slants are recognized by support.
At finite slant and finite df both tails have power $\nu+1$ in
the density. Their leading coefficient ratio is the odds of the
$t_{\nu+1}$ CDF at $\alpha\sqrt{\nu+1}$, strictly increasing in
$\alpha$. For the normal kernel the slower Gaussian tail has rate
$1/(2b^2)$ in the negative log density divided by $x^2$, and the
other rate is $(1+\alpha^2)/(2b^2)$ by the Gaussian tail formula.
The direction and ratio recover the slant, including symmetry.
A known kernel identifies location and scale by quantiles.

## LST

For [LST](../../../univariateML-cpp/include/cppunivariate/distributions/lst/README.md)
take $l=\mu,b=\sigma,\delta=0$. Free df permits exactly the extra
normal face, including with location, scale or both held. Only the
all-free normal entry is indexed. Holding both gives a mathematical
slice outside the atlas. The fitted df floor one applies with df and
location both free. The Cauchy law at df one is a finite member,
also when location is held and the restriction does not apply.

## HT

For [HT](../../../univariateML-cpp/include/cppunivariate/distributions/ht/README.md)
take $l=\mu,b=\sigma,\delta=1$. Free df gives the right half-normal
and no other extra nonconstant law. As in LST the fitted floor one
requires a free endpoint and free df. The three half-normal cases
with location, scale or both held are absent as rows but covered
by the [half-Student proof](../evaluations/2026-12-13-ht-fit.md).

## SN

For [SN](../../../univariateML-cpp/include/cppunivariate/distributions/sn/README.md)
take $l=\xi,b=\omega,\nu=\infty$. Free slant gives either oriented
half-normal. Slant zero gives the normal. The map lists the half
laws only for the all-free fit, omitting the three masks holding
location, scale or both. In particular, holding location fixes the
boundary endpoint and forces [exact half-law selection](held.md) in
both SN and ST at compatible half-law truths.

## ST

For [ST](../../../univariateML-cpp/include/cppunivariate/distributions/st/README.md)
take $l=\xi,b=\omega$. Free df has fitted floor one. A positive
held df can be below that floor. All three face rules use the same
ordinary location and scale.

| Extra law | Required free coordinates | Other restrictions |
|---|---|---|
| SN | df | finite slant, held or free |
| Right or reflected half-Student | slant | finite compatible df, held or free |
| Right or reflected half-normal | slant and df | none |

Slant zero gives LST, and then df infinity gives normal. These
face names occur only for the all-free fit in the map. Within
the remaining inventoried masks, SN is also reached holding
$\alpha$, $\alpha,\xi$, $\omega$ or $\xi$. Half-Student is also
reached holding $\nu$, $\nu,\xi$, $\omega$ or $\xi$. Both corners
are also reached holding $\omega$ or $\xi$. The free-df floor
$\nu=1$ is an additional finite stratum, with a skew-Cauchy
law, and is not singled out in the interior entries.

For the six extra masks outside the atlas, holding $\alpha,\omega$
or $\alpha,\omega,\xi$ leaves the SN face. Holding $\nu,\omega$
or $\nu,\omega,\xi$ leaves the half-Student faces. Holding
$\omega,\xi$ allows all three rows. Holding $\alpha,\nu,\omega$
allows only translations. All six hold scale, so none gives atoms.

## Huber

For [Huber](../../../univariateML-cpp/include/cppunivariate/distributions/huber/README.md)
use $c=\mu$, $W=\sigma/\min(1,\epsilon)$. The
[common-scale proof](../evaluations/2026-12-14-huber-global.md#a-common-scale)
extends the standardized kernels continuously to $\epsilon=0$
(Laplace scale one) and $\epsilon=\infty$ (standard normal).
Indeed the standardized loss for $\epsilon\le1$ is
$|z|-\epsilon^2/2+(\epsilon^2-|z|)_+^2/(2\epsilon^2)$.
For $\epsilon\ge1$ the loss increases to $z^2/2$. In both ranges
the lower bound $|z|-1/2$ gives domination. Finite positive tuning is
identified by the quadratic core and exponential tails. Their curvature
and slope recover both parameters.

Free tuning gives normal with limiting ordinary scale and, only
with scale also free, Laplace with arbitrary positive limiting
$\sigma/\epsilon$. Holding scale positive while tuning goes to zero
loses tightness. Collapse requires free scale with $W\to0$ and has
the limiting location. The map omits normal with location, scale
or both held and Laplace with location held.

## Tukey lambda

For [Tukey lambda](../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md)
use the quantile
$$
 \mu+\sigma Q_\lambda(u),\qquad
 Q_\lambda(u)=[u^\lambda-(1-u)^\lambda]/\lambda
$$
with logit at zero. Finite shape convergence gives continuous
quantile convergence on the open unit interval. Apply the ordinary
affine rule with location $\mu$, scale $\sigma$. For positive
shape the radius is $\sigma/\lambda$. There is just one alias,
the uniform interval at shapes one and two. Its radius is $\sigma$
at one and $\sigma/2$ at two. With scale held the two representations
are different laws. To see completeness, nonpositive shapes are
identified by unbounded quantile growth (logarithmic or a power).
Normalize the bounded quantile by the radius. At $u=1-t$ the
shortfall from one is $1-(1-t)^\lambda+t^\lambda$. Below one
its power identifies shape. Above one its linear coefficient is
$\lambda$, and at one the coefficient is two. The functions for
one and two coincide identically.

Fitted free shape ranges over $[-1,1]$ when location is free and
$(-\infty,1]$ when held. A held shape may be any finite real.
Thus to reach an interval at a free fitted shape one must realize
its radius at shape one. This accounts also for the extra shape-only
slice in the [Tukey guide](../evaluations/2026-12-13-tukey-guide.md).
There are no omitted nonconstant limiting families.

For $\lambda\to\pm\infty$, tightness forces all positive quantile
radii $\sigma Q_\lambda(u)$, $1/2<u<1$, to vanish. In fact the
ratio at $u<v$ tends to zero in both cases, and every fixed inner
radius is bounded under tightness by symmetry. For $L\to\infty$,
$Q_L(u)\sim u^L/L$ and $Q_{-L}(u)\sim(1-u)^{-L}/L$.
Consequently the exact requirements, in addition to location
convergence, are
$$
 \limsup (\log\sigma)/L\le0\quad(\lambda=L),\qquad
 (\log\sigma)/L\to-\infty\quad(\lambda=-L).
$$
Sufficiency follows from the same quantiles. The first path yields
atoms even at fixed scale **only outside the fitted free branch**.
The second requires free scale and is available on the fitted
branch with location held. For finite limiting shapes atoms require
scale tending to zero.

## Why small powers and small df give no extra continuous laws

A useful observation handles both degeneracies. Suppose the absolute
radius $R_n>0$ satisfies
$$
 \frac{\log R_n-m_n}{s_n}\Rightarrow V,\qquad
 s_n\to\infty,\qquad V\text{ has continuous CDF}.
$$
Then the largest probability of any multiplicative interval
$[r,Kr]$, $r>0$, tends to zero for each fixed $K>1$. This follows
from uniform CDF convergence after taking logs. It persists under
arbitrary deterministic rescaling, and for an independent finite
mixture of positive rescalings. If $X_n=c_n+Y_n$ and $|Y_n|$ has
this property, tightness forces bounded $c_n$. Otherwise bounded
observations would require $|Y_n|$ in a multiplicative interval of
ratio at most two along a subsequence. Now tightness of $|Y_n|$
and vanishing mass in any fixed $[\eta,M]$ imply $Y_n\to0$ in
probability. Thus proper convergence along this path is equivalent
to convergence of $c_n$ and vanishing of the scaled radius.

### Ordinary Student df tending to zero

For LST, HT and ST use the absolute value representation above.
As $\nu\downarrow0$,
$$
 \nu\log |K_{\nu,\delta}|\Rightarrow\operatorname{Exp}(1)
$$
independently of the slant sequence in the sense of identical
marginal laws. Indeed at $x=\exp(t/\nu)$ with $t>0$ integrate the
ordinary Student density on both tails. Uniformly above $x$, the
factor $(1+\nu/y^2)^{-(1+\nu)/2}$ tends to one, leaving tail probability
asymptotic to $2c_\nu \nu^{(1+\nu)/2}x^{-\nu}/\nu$, where the density
at zero $c_\nu\sim\sqrt\nu/2$. The limit is $e^{-t}$.
Therefore the exact atom condition is convergence of the ordinary
location and $-\nu\log b\to+\infty$. A finite upper bound on this
last quantity along any subsequence leaves positive mass above
unit radius. A fixed positive scale never works. On the fitted
branches this path is available in LST and HT when location is
held and df and scale are free.

### GED power tending to zero

This path concerns the unrestricted family. Write $k=1/\nu$.
In (1) the GED radius has law $R=G_k^k$ with $G_k$ gamma of shape
$k$ and unit rate. The gamma CLT and Taylor expansion give
$$
 (\log R-k\log k)/\sqrt k\Rightarrow N(0,1).
$$
The larger side fraction is at least $1/2$ and its selection
probability is at least $1/2$. Therefore the exact conditions
for $\delta_x$ are
$$
 M-WH(1-2w)\to x,\qquad
 (-\log W-k\log k)/\sqrt k\to+\infty .
$$
Indeed the second condition is equivalent to $WR\to0$ in probability,
and this is equivalent to vanishing of the absolute displacement,
including when the skew varies. The multiplicative interval argument
proves necessity even with arbitrary recentering.

For clarity the reachable locations under holds can be read explicitly.
Stirling's formula gives
$$
 \log H=k\log k+(2\log2-1)k+O(1),\quad
 \log\sqrt J=k\log k+\tfrac12(3\log3-2)k+O(1).
$$
Thus $H/\sqrt J\to0$ and $D$ is comparable to $\sqrt J$ uniformly
in $w$. Held SD gives an atom at the limiting mean. With free SD,
any atom is possible for free mean, and a held mean $M$ permits
precisely the following.

* Symmetry, including GED, gives only $M$.
* A held nonsymmetric skew permits $M-t(1-2w)$, $t\ge0$.
* Free skew permits every location by choosing a side.

For $t>0$ take $W=t/H$, $S=WD$.
The second displayed atom condition holds since $2\log2-1>0$.
For $t=0$ take constant SD. These unusual shifts require the
vanishing-power path, which the fitted power floor excludes.

## Intersections among the eleven families

For a nonconstant law shared by two descriptions, impose both sets
of holds after converting to the same location and width. In particular
a half law's reported mean is usually different from its endpoint.
Equation (1) gives the required conversion. All ordinary and two-piece
Students with df at least two agree at symmetry after matching the
ordinary scale (the df-two case uses the limiting chart). LST and
symmetric ST agree also at smaller compatible df. HT and extreme
positive slant in ST agree, as do their normal limits. The two-piece
Student and GED halves meet the corresponding ordinary halves whenever
their surviving kernels match. GED at power two, the infinite-df
Student and the infinite-tuning Huber share the normal. Symmetric
GED power one and zero-tuning Huber share Laplace after matching
scales. The uniform intervals also occur in Tukey lambda.

To check these reductions exhaust coincidences, compare support first.
A half line fixes its endpoint and orientation, then the power or
logarithmic tail penalty fixes the kernel. A bounded law shared with
another construction must be uniform. On the full line, asymmetric
finite-slant Azzalini densities are smooth and skew, as seen from
their unequal tails. They cannot match an unequal-width two-piece
normal or Student because the latter has a second derivative jump at
its mode. For GED power other than two, unequal side widths give a
nonsmooth derivative at some finite order, by the one-sided power
formula at the mode. Student and exponential-power tails separate
the remaining kernel types. A finite Huber density changes quadratic
curvature away from its center, distinguishing it from the other
symmetric laws, which are smooth away from the center.

Finally the logistic has exponential tails but lacks the Laplace cusp.
A negative Tukey shape $-r$ has centered upper quantile proportional
to $p^{-r}-1+O(p)$ at probability $1-p$. A symmetric Student match
would require df $1/r$ by the tail exponent. Its centered upper quantile
is instead $C p^{-r}+O(p^r)$, by integrating the leading power density
with relative error $O(x^{-2})$ and inverting. No translation can
remove the discrepancy since the medians must agree.
