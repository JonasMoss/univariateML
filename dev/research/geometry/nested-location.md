# When the best intervals can be nested

[Programme](README.md) · [General nesting theorem](nested.md) ·
[Translation experiments](symmetry.md) · 14 December 2026

For continuous conditional noise densities there is an exact answer.
**Unimodality gives optimal nested intervals. Symmetry about the
mode is the extra condition for one optimal point estimate.**
Continuity matters in the converse. There is also an exact test
with no continuity requirement on the densities.

| Full location experiment | One center at all widths | Optimal nested intervals |
|---|---|---|
| Gaussian location | Yes | Yes |
| Exponential endpoint | No | Yes |
| Random interval with exponential gaps | Yes | Yes |
| Translated Poisson intensity $C(y-h)_+^{a-1}$, $1<a<2$ | No | Yes |
| Gaussian change point in white noise | No | No |

The last row occurs in a [compact iid model](#the-same-hellinger-geometry-with-opposite-answers)
with exactly the same Hellinger geometry as the third row at
every sample size. The difference is visible already at two widths.

## An exact test under translations

Use the [scalar translation representation](symmetry.md#the-observation-and-the-question)
on the whole line. The observation is $(T,S)=(h+X,S)$ with
$S\sim\mu$ and $X\mid S=s\sim P_s$ having a Lebesgue density.
For width $w>0$ put
$$
 m_s(w)=\max_l P_s([l,l+w]),\qquad
 A_s(w)=\{l:P_s([l,l+w])=m_s(w)\}.
$$
The [separate sharp worst-case coverage](symmetry.md#one-estimate-for-all-precisions)
is $M(w)=\int m_s(w)\,\mu(ds)$. Intervals may have length at
most $w$. Taking the closed interval hull also covers arbitrary
sets of diameter at most $w$.

**Theorem.** The following are equivalent.

1. A single nested procedure attains $M(w)$ for every $w>0$,
   allowing all randomized rules.
2. For almost every $s$ there is a function $l_s(w)\in A_s(w)$
   such that for $v<w$,
   $$
    0\le l_s(v)-l_s(w)\le w-v.                                    \tag{1}
   $$
3. For almost every $s$, every finite increasing list of positive
   rational widths passes the following recursion. Start with
   $D_1=A_s(w_1)$ and put
   $$
    D_{i+1}=A_s(w_{i+1})\cap
       \big(D_i+[-(w_{i+1}-w_i),0]\big).
   $$
   The final set must be nonempty.

When they hold one can report $[T-l_s(w)-w,T-l_s(w)]$. When they
fail a finite list of widths forces a strictly positive worst-case
shortfall for every joint rule.

**Proof.** For a finite list and weights $\pi_i\ge0$ summing to
one, maximize
$$
 G_s=\max_{l_i\ {\rm satisfying}\ (1)}
       \sum_i\pi_i P_s([l_i,l_i+w_i]).                            \tag{2}
$$
Full lengths suffice. Starting with an outermost interval,
enlarge it to its budget. Moving inwards, enlarge each interval
inside the next one to its own budget. This is possible by
containment and also works with empty intervals. Exact lengths
are nested precisely under (1). The maximum exists since all
left endpoints stay within a bounded distance of the first and
the objective tends to zero at infinity. Measurability follows
by taking a supremum over a countable dense subset of the fixed
feasible set. Choosing the first near-maximizer there suffices
for the value.

The best worst-case weighted coverage is $\int G_s\,d\mu$.
The lower bound follows by reporting the reflected intervals
about $T$ using the near-maximizers. For the upper bound average
over uniform $h\in[-L,L]$ and substitute $t=h+x$. For each
fixed $t,s$ and random seed, reflecting the reported intervals
about $t$ gives nested intervals for $x$. After dropping the
restriction $|t-x|\le L$, their weighted mass is at most $G_s$.
Integrate over $|t|\le L+\sqrt L$ and charge the rest to
$\Pr(|X|>\sqrt L)$. Send $L$ to infinity. This bounds arbitrary
rules, including ones whose coverage varies with $h$.

A rule sharp at every width would force
$G_s=\sum_i\pi_i m_s(w_i)$ almost surely for every finite list
with positive weights. With equal weights this is exactly the
recursion, since $D_i$ lists all reachable left endpoints.
There are countably many rational lists. Conversely if the test
fails on a set of positive measure, some one list has a strictly
positive integrated gap, which bounds the largest shortfall from
below.

For each $s$ passing all tests the product of the nonempty compact
sets $A_s(w)$ over rational widths has a point satisfying all
closed constraints (1) by the finite intersection property.
The resulting 1-Lipschitz function extends to all positive real
widths. Joint continuity of interval mass in endpoints gives
maximality by comparison with each fixed competitor.

Here are details for the measurable choice. Restrict the endpoint
at width one to $[-k,k]$ and every other endpoint to
$[-k-|w-1|,k+|w-1|]$. In this compact product the constraints
(1) and membership in $A_s(w)$ are countably many continuous
equalities or inequalities in the coordinates, measurable in
$s$. Feasibility is measurable by minimizing the sum of violations
of each finite prefix on a fixed countable dense set (take its
infimum and test for zero), then using compactness. Take the
first feasible integer $k$. Bisect the coordinate boxes in a
fixed order visiting every coordinate infinitely often, retaining
the first feasible closed half each time. The unique limiting
point is measurable. On the null exceptional set use any nested
intervals. Extension by rational approximation is jointly
measurable. This proves the theorem.

## The endpoint swap and unimodality

For a **continuous density on the line**, a nested maximizing
family of full widths exists if and only if the density is
unimodal, meaning nondecreasing up to a mode and nonincreasing
thereafter. No differentiability of the density, uniqueness of
the intervals or strictness of the mode is required.

**Sufficiency** holds even for a unimodal density with jumps.
Its positive superlevel sets are intervals up to endpoints.
At each width take a density threshold for which the strict
superlevel set fits and the weak superlevel set fills the width.
Such a threshold follows by taking the generalized inverse of
level-set length. Use the interval between these two sets of
the prescribed length, filling ties to the left first, then to
the right. A positive threshold has finite weak superlevel length.
At threshold zero extend a bounded support in a fixed direction.
Use closures, ignoring endpoints of measure zero. Different
thresholds automatically give nesting. The same threshold uses
the same tie order. These intervals maximize mass by integrating
the lengths of intersections with all superlevel sets.

**Necessity.** Drop $s$ and write $I_w=[l(w),r(w)]$ for nested
maximizers, $r(w)-l(w)=w$. Both endpoints are continuous by
(1) and converge to one point $z$ as $w\downarrow0$. Sliding
a maximizing interval gives
$$
 f(l(w))=f(r(w)).
$$
The maximal mass $m$ is differentiable with derivative equal to
this common height. Indeed compare the optimal masses at $w$
and $w+t$ by fixing first one left endpoint and then the other,
and use continuity as $t\to0$.

**The key step is concavity of $m$.** If it failed, some chord
would lie strictly above the graph throughout an open interval
$(u,v)$ and agree at its ends. Take a component of strict
inequality for a violating chord. If both endpoints move strictly
between $u$ and $v$, exchange right endpoints, obtaining
$$
 [l(u),r(v)],\qquad [l(v),r(u)].
$$
Their widths lie strictly between $u$ and $v$ and sum to $u+v$.
Their masses sum to $m(u)+m(v)$ by additivity. Yet each mass
is at most the maximum for its width, strictly below the chord.
The sum would be strictly smaller. If one endpoint stays fixed,
nesting fixes it throughout $[u,v]$, so the common height makes
$m'$ constant there. That also contradicts strict inequality.

Thus $m'$ is nonincreasing. The endpoints traverse the two sides
of $z$ continuously, and their common height can only decrease
as they move out. The union of the intervals has full mass since
$m(w)\to1$. Any remaining exterior open rays have density zero
by continuity. This proves unimodality.

The argument also applies locally on a range of widths whose
endpoints stay in a region of continuity. For the stronger
requirement of a common midpoint see the [symmetry criterion](symmetry.md#one-estimate-for-all-precisions).

**Why retain the recursion?** Take density proportional to $3,1,2$
on successive unit intervals starting at zero, zero elsewhere.
The intervals $[0,w]$ maximize mass for every width although
the density is bimodal. For $w\le1$ this follows from the height
bound. For $1<w<3$ slide any competing interval with left endpoint
in the first block back to zero, gaining density three and losing
at most two. Intervals starting at or beyond one have unnormalized
mass at most three, and negative starts never help. The mass
curve has an upward slope jump at two. The fixed left endpoint
is a discontinuity, so the equal-height argument does not apply.

## The translated Poisson endpoint

For the [fractional endpoint experiment](symmetry.md#translated-fractional-poisson-process)
of intensity $C(y-h)_+^{a-1}dy$ with $1<a<2$, let $T$ be the
first point, $X=T-h$, and $S$ the subsequent points relative
to the first. Then **the optimal intervals can be nested**,
although no common midpoint can attain all the optima.

Indeed, conditional on the points $s_i$ of $S$ up to $R>0$,
the density of $X$ is proportional on $x>0$ to
$$
 x^{a-1}\exp\{-C(x+R)^a/a\}\prod_{0<s_i\le R}(x+s_i)^{a-1}.
                                                                    \tag{3}
$$
Multiply the first-arrival density by the conditional Poisson
likelihood. The integrated intensity contributes
$-C((x+R)^a-x^a)/a$, canceling the first-arrival exponential
in $x^a$. The log density is concave since the log terms are
concave and $a>1$.

Along integer $R\to\infty$, conditional probabilities of every
rational interval converge almost surely to those given $S$ by
bounded martingale convergence, simultaneously on a countable
list. The [conditional support calculation](symmetry.md#translated-fractional-poisson-process)
gives an atomless conditional law equivalent to Lebesgue measure
on $(0,\infty)$. Hence the conditional laws converge weakly,
with uniformly convergent CDFs. For each finite rational width
list (3) has nested maximizers. Their endpoints stay bounded
along this convergence, since a fixed interval of the smallest
width has positive limiting mass and the measures are tight.
Pass to a convergent subsequence of endpoints. Uniform CDF
convergence preserves every maximality comparison and nesting.
The recursion therefore passes for the full observation.

One can also verify the conjectured **log-concavity of the limiting
density** directly. For a positive log-concave density $f$ on
$(0,\infty)$ and $t>0$, $f(x+t)/f(x)$ is nonincreasing. Its
average against $f$ on $[z,z+d]$ is nonincreasing in $z>0$
because moving the conditioning interval right shifts the
conditional distribution stochastically right. This gives
log-concavity of the sliding interval mass as a function of $z$
by the midpoint inequality. Pass to the limit for every fixed
$d>0$ by CDF convergence. Divide by $d$ and let $d\downarrow0$
at Lebesgue points of the limiting density. On the dense full
measure set of points with positive finite value the logs obey
the concave chord inequalities for every ordered triple.
They extend continuously and concavely throughout $(0,\infty)$,
since secants between two fixed outer pairs of such points
bound all secant slopes on each interior compact interval.
Extending the density by zero off this open half-line gives
a log-concave version. No infinite product likelihood is needed.

## The same Hellinger geometry with opposite answers

Take the [interval and white noise model](stability.md#one-metric-and-many-experiments)
with linear split $a(t)=pt$, $b(t)=qt$, $q=1-p$, $0\le p\le1$.
Restrict to $t\in[0,1]$, target $t$ and normalizer $n$. Each
iid observation consists of independent components

* $[pt-E_1,pt+E_2]$ with independent unit exponential gaps,
* unit Gaussian white noise with mean $\sqrt8\,w_{qt}$, where
  $w_u$ is the signed indicator from zero to $u$.

White noise here is a countable sequence of Gaussian coordinates
in an orthonormal basis of $L^2(\mathbb R)$. All these compact,
uniformly locally doubling models have **identical distances**
$$
 H^2(P_t,P_u)=1-e^{-|t-u|},\qquad
 H^2(P_t^{\otimes n},P_u^{\otimes n})=1-e^{-n|t-u|}.
$$
The scale conditions hold because $n|t-u|=-n\log(1-d_n^2/n)$
for $d_n=\sqrt n H(P_t,P_u)$, uniformly comparable with $d_n^2$
on bounded balls for large $n$.

**Dichotomy.** At $p=1$ the midpoint attains all the sharp bounds
with nested intervals. For **every** $p<1$, even with $p$ known,
and **any specified pair** $0<v<w$, a single nested procedure
has a strictly positive shortfall at one of these widths in local
worst-case coverage at each $t$. The bound can depend on $p,v,w$.
The two models can be arbitrarily close in the split parameter.

### Why this is a full iid limit

The [exact reduction](stability.md#exact-reduction-of-the-observations)
at any center $t_n$ gives one observation of the same linear
split at label $h=n(t-t_n)$ restricted to
$[-nt_n,n(1-t_n)]$. The full real shift is accessible at every
$t$, taking interior centers tending to $t$ with both margins
diverging in these units. At each fixed interior center it occurs
along the full sequence. The separate failure bound $B(P_t,w)$
is exactly $1-M(w)$ for that full orbit. It is at least this by
accessibility. For the reverse bound apply a full-orbit rule
after the reduction at the fixed known center zero, divide its
report by $n$ and intersect with $[0,1]$. This works for all
truths. Consequently there is no slack in the [general nesting
theorem](nested.md#the-theorem) on the full orbit. For any two
real widths one can also use the finite-list lower bound there
directly with those widths included.

For $p=1$ the conditional law is uniform on the observed interval
up to reflection and translation, and $M(w)=1-e^{-w}$. For $p<1$
the Gaussian shift is indexed by a moving discontinuity. Its
likelihood as a function of the location can favor separated
regions of quite different widths.

### Random likelihoods on the orbit

Write $I$ for the observed interval divided by $p$ when $p>0$,
and put $I=\mathbb R$ when $p=0$. Under truth zero the normalized
likelihood for $h$ is proportional to
$$
 {\bf1}_I(h)\exp\{\sigma W(h)-\sigma^2|h|/2\},\qquad
 \sigma=\sqrt{8q},                                                 \tag{4}
$$
with $W$ a two-sided standard Brownian motion independent of $I$.
Indeed the interval density is constant in $h$ on $I$, using
Lebesgue measure on ordered endpoints. Relative to zero-mean
white noise the log likelihood is the noise evaluated at the
mean vector minus half its squared norm. The evaluations on
$w_{qh}$ have independent Brownian increments on each side and
variance $q|h|$ by their inner products. Use the continuous
version. The Gaussian likelihood formula also follows by taking
finite coordinate projections, whose exponential likelihoods
converge in $L^2$ for each fixed mean vector.

The integral in (4) is positive and finite almost surely. Even
without the interval constraint this follows from
$W(h)/|h|\to0$ at both infinities. The same finiteness holds
almost everywhere for the common reference above, so integrating
the observation laws over $dh$ gives a sigma-finite measure.
The full orbit is continuous in total variation by the affinity
formula. Label translation by $c$ shifts both endpoints by $pc$.
For the Gaussian part translate the noise coordinates in the
underlying $L^2$ by $qc$ and add the mean $\sqrt8\,w_{qc}$,
using $w_{q(h+c)}=w_{qc}+w_{qh}(\cdot-qc)$. These transformations
are reversible. The [normalized likelihood representation](symmetry.md#finding-the-invariant-from-the-experiment)
therefore identifies the conditional noise law with (4), normalized,
reflected and centered. Its distribution can be read under truth
zero. Reflection and centering preserve all interval tests.

### Two conflicting widths

Fix $0<v<w$. Form a continuous probability density $f_0$ from
three narrow triangular bumps of masses $0.4,0.3,0.3$. Center
the first at zero and the others at $3w$ and $3w+(v+w)/2$.
Choose their common half-width less than
$\min(v/2,(w-v)/4)$. No width $v$ can meet two bumps. Width
$w$ can cover the right pair but cannot touch the left bump
and either right bump together.

The separate maximum masses are $0.4$ and $0.6$. The largest
**sum** for nested intervals is $0.9$. If the outer interval
meets the left bump the sum is at most $0.8$. Otherwise the
inner mass is at most $0.3$ and the outer mass at most $0.6$,
attainable together. The equal-weight loss is $0.05$. For any
law within total variation $0.01$ of this density, the loss is
at least $0.03$, since the separate average and the nested
maximum each move by at most $0.01$.

**Positive probability of the conflict.** Choose $R$ containing
all three bumps strictly inside $[-R,R]$. On this compact interval
approximate $f_0$ by a strictly positive continuous function $f$
with $f(0)=f_0(0)$, arbitrarily small integral error and arbitrarily
small positive values at both ends. Adding a small positive
constant and rescaling at zero suffices. The continuous function
$$
 b(h)=\big(\log(f(h)/f(0))+\sigma^2|h|/2\big)/\sigma
$$
starts at zero. With positive probability $W$ is uniformly as
close to $b$ as desired on the compact interval. To see this,
approximate $b$ by a fine polygonal line. Its vertex neighborhoods
have positive joint Gaussian probability, and the independent
Brownian bridges between vertices have positive probability to
stay in a small tube. The latter follows by scaling the almost
surely finite supremum of a unit bridge on sufficiently short
segments. Thus the untruncated exponential in (4), multiplied
by $f(0)$, approximates $f$ uniformly there.

The two untruncated tails have integrals equal to their respective
boundary heights times independent copies of
$$
 Z=\int_0^\infty\exp\{\sigma W(u)-\sigma^2u/2\}\,du.
$$
By independent increments these copies are independent of the
path on the compact interval. Since $Z$ is finite almost surely,
choose a finite $K$ with $\Pr(Z\le K)>0$ **before** choosing the
small boundary heights. Require both copies to be at most $K$.
Independently require $I$ to contain the compact interval, of
probability $e^{-2pR}$ including the case $p=0$. Truncation then
only reduces the tail error. Together these events have positive
probability and give arbitrarily small $L^1$ error before
normalization. Normalizing costs at most another copy of that
error. In particular the stated total variation neighborhood is
reached with positive probability.

Let $E$ be this event under truth zero. Equation (2) bounds the
loss in average worst-case coverage from below by
$0.03\Pr_0(E)>0$. This is a **conditional** three-bump calculation.
The number $0.03$ alone is not a bound on the unconditional loss.
The sharp separate coverages are strictly increasing with width
here. If $I$ is longer than $w$, an optimal shorter interval can
gain positive mass by extension inside $I$, and that event has
positive probability. Thus the conflict also separates distinct
levels of the optimal coverage curve.

### Sharp order for a small Gaussian share

For $0<p<1$ the joint penalty obeys
$$
 0<\Delta_{\rm nest}\le\min(1,\sqrt{q/p}).
$$
Indeed from the interval alone simulate the Gaussian observation
using its midpoint estimate $\widehat h$ in location units.
Conditional on the endpoints the total variation cost is at most
$\sqrt{2q|h-\widehat h|}$ by Gaussian affinity. Averaging gives
at most $\sqrt{q/p}$ since $E|h-\widehat h|=1/(2p)$. Therefore
the full experiment can improve each separate coverage by at most
this amount over the interval-only optimum. The midpoint achieves
all the latter coverages simultaneously. The exact iid reduction
transfers the bound to the whole compact model.

**Matching lower bound.** Write $\Delta_{v,w}$ for the analogous
shortfall with just the two fixed budgets. For every $0<v<w$ there
is a constant $c_{v,w}>0$ such that for all sufficiently small $q>0$,
$$
 c_{v,w}\sqrt q\ \le\ \Delta_{v,w}\ \le\
 \Delta_{\rm nest}\ \le\ \sqrt{q/(1-q)}.                          \tag{5}
$$
The previous positive probability argument alone does not give
this rate because its Brownian tube moves with $q$. Instead
perturb the uniform density on a bounded interval.

Take the same three bumps $f_0$ and choose $R$ as above. Require
$[-R,R]\subset I\subset[-2R,2R]$ and
$$
 \sup_{|h|\le2R}|W(h)-(f_0(h)-f_0(0))|<1/(200w).
$$
These independent events have joint probability bounded below
by a constant $b>0$ for $1/2\le p<1$. The first has probability
$(e^{-pR}-e^{-2pR})^2$ and the second is a fixed Brownian tube
about a continuous path starting at zero. On their intersection
the unnormalized density in (4) differs on $I$ from
$$
 1-\sigma f_0(0)+\sigma f_0(h)
$$
by at most $\sigma/(100w)$ for all sufficiently small $\sigma$.
Indeed the drift and exponential Taylor remainder are uniformly
$O(\sigma^2)$ on this bounded tube.

For both the nested and the separate problems we can use full
length intervals inside $I$. Intersect with $I$ first, then
enlarge from the outermost interval inwards within $I$. No mass
is lost since $|I|>w$. Thus the constant term contributes the
same to the two objectives. The equal-weight gap for the affine
approximation is $0.05\sigma$ by the three-bump calculation.
Each maximum changes by at most $\sigma/100$ upon restoring the
exponential, so the unnormalized gap is at least $0.03\sigma$.
The normalizing integral is at most $8R$ eventually since the
density before normalization is bounded by two. Outside this
event the gap is nonnegative. Apply (2) and the iid lower bound
to get (5) with $c_{v,w}=0.03b\sqrt8/(8R)$.

Thus the cost has order $\sqrt q$ even for just two widths.
Here $q$ is the fraction of squared tangent distance carried by
the Gaussian component. The bound does not identify the leading
constant.

The [deterministic checks](check_nested.py) exercise the finite
tests and examples. They do not estimate the probability of the
Brownian event. See the [source and proof status](sources.md#nested-confidence-sets).
