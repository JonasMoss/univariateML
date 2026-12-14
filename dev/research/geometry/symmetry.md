# What symmetry buys us in a limit experiment

[Programme](README.md) · [Classical convolution results](sources.md#generalized-convolution-and-the-role-of-invariance) ·
[Stability](stability.md) · 14 December 2026

A scalar location problem can have one optimal estimate for every
error tolerance even though it has no single attainable noise law
from which all other error laws arise by adding independent noise.
The converse separation is possible as well.

We study the **whole real translation orbit**. This restriction
gives sharp answers and makes clear which symmetry is needed.
There are three questions.

1. [Can we recognize a translation experiment](#finding-the-invariant-from-the-experiment)
   if shifts are given only as statistical equivalences of labels?
2. [Does one rule minimize every absolute-error tail](#one-estimate-for-all-precisions)?
3. [Is there a least attainable error law under convolution](#when-is-there-one-unavoidable-noise-law)?

For a [Gaussian coordinate with nuisance observations](#one-rule-across-nuisance-values)
one can also say exactly which error laws are jointly attainable.
The [uniform result across centers](precision.md) gives a finite
test for simultaneous optimality even without symmetry. To use
the convolution criterion for estimator sequences one must also
verify regularity of the limit error law.

## The observation and the question

Imagine observing an interval $[L,R]$ containing an unknown location.
Move both endpoints ten units to the right. The length stays
fixed, so it is **invariant**. The midpoint moves ten units, so
it is **equivariant**. A long interval may indicate a large
midpoint error. We can exploit that information without learning
the location from the length alone.

Suppose at truth $h\in\mathbb R$ we can observe
$$
 (T,S)=(h+X,S),\qquad S\sim\mu,\quad X\mid S=s\sim P_s .           \tag{1}
$$
All observation spaces are standard Borel. Assume $P_s$ has a
Lebesgue density for almost every $s$. Translating $T$ leaves $S$
unchanged. Knowing $S$ identifies the orbit of an observation, so
$S$ is a maximal invariant. It can be informative about the error
even though its law is independent of the truth.

We estimate $h$, allowing randomized rules. A rule is **equivariant
in law** if the distribution of its error is the same at every $h$.
A **strictly equivariant** rule translates its output distribution
by $c$ when $T$ increases by $c$ at fixed $S$. Such a rule reports
$T+U$ with $U$ drawn conditionally on $S$ independently of $X$.
By [Strasser, Theorem 39.25](sources.md#what-the-structure-theorem-gives)
the set of all equivariant error laws is exactly
$$
 \mathcal R=\left\{\int (P_s*Q_s)\,\mu(ds):
                         s\mapsto Q_s\text{ a probability kernel}\right\}.
                                                                    \tag{2}
$$
Below we give a direct averaging proof. Equality here is about
output laws. It does not identify the original rule on the data.

For example, the random interval has $P_s$ uniform on a centered
interval of length $s$. In a full translation family with no other
observation, $P_s$ is just one fixed noise law.

## Finding the invariant from the experiment

Suppose we start with laws $F_h$ on a common observation space,
continuous in total variation for $h\in\mathbb R$. Assume every
translation is a statistical symmetry. For each $c$ the experiments
$(F_h)_h$ and $(F_{h+c})_h$ simulate one another to arbitrarily
small total variation error on every bounded label interval. An
action on observations is **not** assumed.

One test for this assumption is that **all finite weighted
affinities** are unchanged by shifting every label together. Require
$$
 \int\prod_i (dF_{h_i+c})^{\alpha_i}
 =\int\prod_i (dF_{h_i})^{\alpha_i},\qquad
 \alpha_i>0,\quad\sum_i\alpha_i=1,
$$
for all finite lists, including their sublists. Use common
reference densities in each integral. Necessity follows by
contraction of information under kernels (conditional Hölder
increases affinity) and total variation continuity. Sufficiency
follows by [finite-experiment identification](../evaluations/2026-12-14-tangent.md#weighted-affinities-and-compact-parameter-sets)
and finite nets on bounded intervals by total variation continuity.
The conditions involve more than pairwise Hellinger distances.

Define the measure
$$
 M(A)=\int_{\mathbb R} F_h(A)\,dh.
$$

**Theorem.** The following are equivalent.

1. At least one estimator has a probability law of its error
   independent of $h$.
2. $M$ is sigma-finite.
3. The experiment is equivalent by exact kernels with the same
   labels to (1), with the conditional laws $P_s$ centered at their
   lower medians.

In 3 we may take $s$ to be the centered conditional law itself,
so $P_s=s$. Its mixing distribution is determined by the experiment
up to equivalence. Thus at a given translation action on the labels,
two such experiments are equivalent exactly when these distributions
of centered laws agree.

**Proof.** For 1 implies 2 let $K$ be the estimator kernel.
Integrating its error representation over $h$ gives $KM$ equal
to Lebesgue measure. The sets on which $K(y,[-j,j])>1/k$ have
finite $M$-measure and cover for positive integers $j,k$.
Clearly 3 implies 1.

Assume 2. Each $F_h$ is absolutely continuous with respect to $M$
by total variation continuity. Choose jointly measurable densities
$p_h(y)$, available for dominated kernels on standard Borel spaces
(for instance by refining finite partitions under an equivalent
probability reference). For $M$-almost every $y$,
$$
 \Pi_y(dh)=p_h(y)\,dh
$$
is a probability. This is the normalized likelihood, or posterior
under Lebesgue measure on the labels.

**Why it transforms correctly.** Use a strictly positive bounded
continuous probability density $w$ as prior. Two equivalent
experiments as above have the same distribution of their posterior
probability measure under their prior predictives. Here is a proof
that allows the kernels to change with the required accuracy.
Both experiments have the same optimal expected reward under
this prior for every bounded two-action problem. Transport rules
on successively larger intervals and bound the omitted prior
tails by bounded reward. For a
bounded function $g$ and scalar $a$, the expected positive part
of $E[g(h)\mid y]-a$ is the optimal expected reward for a choice
between zero and $g(h)-a$. Thus the values agree for
all $a$, determining the whole law by right derivatives. Apply this
to linear combinations of indicators from a countable generating
algebra. This proves the posterior claim including all joint laws.

The posterior under $w$ is obtained from $\Pi_y$ by weighting by
$w$ and renormalizing, an invertible operation almost surely.
The prior predictive is $\Pi_y(w)M(dy)$, so unweighting also
gives the same pushforward of $M$ by $\Pi$ for equivalent
experiments. For the relabeled family $F_{h+c}$ the measure $M$
is unchanged and $\Pi_y$ is translated by $-c$. Hence this
pushforward is translation invariant.

Let $T(y)$ be the upper median of $\Pi_y$ and $S(y)$ the law
under $\Pi_y$ of $T(y)-h$. These are measurable and recover
$\Pi_y$. Reflection switches upper and lower medians, so $S(y)$
has lower median zero even when the posterior has a median gap.
The image of $M$ in coordinates $(t,s)$ is translation invariant
in $t$. To check local finiteness, observe that for $|t|\le j$,
$s([-k,k])\ge1/2$, at least half the posterior lies in
$[-j-k,j+k]$, giving a finite bound on each such strip. Restrict
first to these increasing classes of $s$. Uniqueness of translation
invariant locally finite measures on the line gives
$dt\,\mu(ds)$ there, hence everywhere by exhaustion, with $\mu$
initially sigma-finite.

Under $M(dy)\Pi_y(dh)=dh\,F_h(dy)$, the image in $(t,s,h)$ is
therefore obtained by taking $dt\,\mu(ds)$, drawing $x\sim s$
and setting $h=t-x$. Changing variables to $h$ shows that $\mu$
has total mass one and gives exactly (1) for almost every $h$.
The conditional law of the original observation given $(t,s)$
under $M$ reconstructs it, since $\Pi_y$ depends only on these
coordinates. Disintegration is valid by the sigma-finite image
just obtained. Both identities extend to every $h$ by total
variation continuity, using continuity of translations of each
$L^1$ density and dominated convergence in (1). This proves 3 and
the asserted uniqueness. Conversely in (1) centering each $P_s$
and forgetting duplicate shapes gives this very distribution of
centered laws.

### A criterion for a translation orbit in a tangent

Suppose $F_h$ is the restriction along a continuous real orbit
$x_h$ of a [statistical tangent](tangents.md#compactness-theorem)
of a Hellinger-compact uniformly locally doubling iid model.
Suppose shifts of $h$ preserve the experiment on bounded intervals.
Then the three properties above are equivalent to
$$
 d(x_h,x_0)\to\infty\quad\text{as }|h|\to\infty.                    \tag{3}
$$
This condition refers to the chosen target $h$. It excludes, for
example, repeatedly winding around a compact orbit.

**Necessity.** If an equivariant error law exists, translates of
that probability by a diverging sequence have total variation
distance tending to one from the unshifted law, by tightness.
But $\rho(F_h,F_0)=e^{-d(x_h,x_0)^2}$ gives a strict uniform
upper bound below one on total variation along any sequence
of bounded distances. Data processing gives the contradiction.

**Sufficiency.** The orbit metric is translation invariant by
preservation of affinities. Write $D(h)=d(x_h,x_0)$. Under (3)
the Lebesgue volumes of its balls are polynomially bounded for
radii at least one. Indeed the tangent inherits uniform doubling
from the model by transferring separated lists in fixed balls back
to the magnified models (use a factor of two slack in radii).
Cover a radius $r$ ball by polynomially many radius $1/2$ balls,
and recenter each meeting the orbit at a point on it with doubled
radius. All the resulting orbit balls have the same finite volume
as $\{D\le1\}$.

For each integer $j\ge1$ test whether the
[finite-net pilot](decisions.md#two-uses-of-a-preliminary-estimate)
lies within $j$ magnified units of the row center. Use the reverse
comparison kernels on increasing balls to make these tests on the
limit observation. For any fixed $h$, pilot error at truth $x_h$
has tails bounded by $C e^{-c u^2}$ at distance $u$, with constants
enlarged for small $u$, by the [testing bound](../evaluations/2026-12-14-geometry-testing.md#a-uniform-finite-sample-bound).
Pass to a weak-star limit of the bounded tests in $L^\infty$ of
a probability mixture over rational labels. This mixture dominates
every $F_h$ by continuity, and its $L^1$ is separable. For the
resulting $0\le f_j\le1$, the triangle inequality, vanishing
distortion and vanishing simulation error give
$$
 F_h f_j\le C e^{-c(D(h)-j)_+^2},\qquad
 1-F_h f_j\le C e^{-c(j-D(h))_+^2}.
$$
Each $\{f_j>1/2\}$ has finite $M$-measure by the volume bound.
Their union has full probability under every $F_h$ by the second
inequality. Adding its null complement proves sigma-finiteness.

This argument only needs a fixed orbit. Mere transitivity of
[the recentering symmetries](stability.md#how-far-can-the-center-move)
does not specify a real translation action or a compatible target.

## One estimate for all precisions

Work directly in (1). For $r>0$ define
$$
 p_s(a,r)=P_s([a-r,a+r]),\qquad m_s(r)=\max_a p_s(a,r).
$$
Then
$$
 \sup_{\widehat h}\inf_{h\in\mathbb R}
     \Pr_h\{|\widehat h-h|\le r\}=\int m_s(r)\,\mu(ds).             \tag{4}
$$
The supremum allows all rules. Equivalently this is the sharp
worst-case coverage for a real interval of length $2r$.

**Theorem.** One rule simultaneously attains (4) for every $r>0$
if and only if almost every conditional noise law has a density
symmetric and nonincreasing away from some center $a(s)$. In that
case $T-a(S)$ works. If the condition fails, there is a **finite
list of positive rational radii** with a strictly positive minimax
gap for simultaneous attainment, even allowing randomization and
rules without equivariance.

**Proof.** More generally take a reward
$w(e)=\sum_{j=1}^k c_j\mathbf1\{|e|\le r_j\}$ for error $e$,
with nonnegative weights summing to one. Conditional on $S=s$ the
best translation correction maximizes
$g_s(a)=\sum c_j p_s(a,r_j)$. This is continuous and vanishes at
infinity by absolute continuity. A maximizer is measurable, for
example the leftmost one. Its value is the supremum over rationals
and the event that the leftmost maximizer is at most $x$ is equality
of this value and the supremum over rationals at most $x$.
Reporting $T-a(S)$ gives constant expected reward $\int\max g_s\,d\mu$.

For the upper bound average over a uniform truth in $[-M,M]$.
In the joint integral use $t=h+x$. For $|t|\le M+\sqrt M$,
dropping the restriction $|t-x|\le M$ inside the integral over
$x$ bounds the reward at each $t,s$ by $\max g_s$. The remaining
tail contributes at most $\Pr(|X|>\sqrt M)$. Thus the average is
at most $(1+1/\sqrt M)\int\max g_s\,d\mu+o(1)$. This proves
the exact minimax formula for the weighted reward, including (4).

If all the individual bounds are attained, equality must hold
between the integral of the maximum of every finite average and
the average of the individual integrals of maxima. Hence the
maximizers for each finite list intersect almost surely. Take the
countable intersection of these events for rational radii.
Compactness of each nonempty maximizer set then gives a common
center, and continuity in radius extends to all positive radii.
If this property fails on a set of positive measure, some finite
rational list has a strictly positive gap by the same argument.
Its average gap lower bounds the largest shortfall in worst-case
coverage for every rule.

It remains to identify the densities with a common center. Shift
that center to zero. At almost every $r$ both endpoints are
Lebesgue points, so differentiation in $a$ at zero gives
$f(r)-f(-r)=0$. Thus the density is symmetric almost everywhere.
For $0<d<r$, compare the intervals centered at zero and at $d$.
Symmetry gives
$$
 \int_r^{r+d}f(x)\,dx\le\int_{r-d}^r f(x)\,dx.
$$
The integral of $f$ from zero to its argument is midpoint concave
on the positive axis, hence concave by continuity. Its derivative
has a nonincreasing version. Conversely a symmetric unimodal density
maximizes every such interval at its center, by integrating its
centered interval level sets. The center is the median, so selecting
it measurably is immediate.

In the positive case the same rule is minimax for every nonnegative
nondecreasing loss of absolute error. For a finite combination of
tail indicators this follows from the weighted proof. For other
losses approximate from below by increasing simple steps, allowing
open or closed cutoffs. Under the proposed rule there are no atoms
at the cutoffs, and the same upper reward proof works for open
intervals. Monotone convergence gives the assertion, also allowing
infinite optimal risk.

## When is there one unavoidable noise law?

Call $L_*\in\mathcal R$ least under convolution if every
$L\in\mathcal R$ equals $L_* * K$ for some probability $K$.
Attainability of $L_*$ is essential.

**Theorem.** The following are equivalent.

1. A least attainable law exists.
2. The conditional laws $P_s$ are translates of a single law for
   almost every $s$.
3. A measurable correction $T-a(S)$ has error independent of $S$.

Thus in the centered representation the criterion is that the
random conditional law be constant almost surely. In this case
the experiment is equivalent to observing just the corrected
location, since one can simulate the independent invariant and
undo the correction.

**Proof.** If 2 holds, choose the translation by matching medians.
This proves 3, which implies 2 by conditioning. In (2) a common
translated shape factors out of the integral and is attained by
subtracting its translation. This proves 1.

Conversely, realize $L_*$ via (2) as the law of $Z=X+U$ with
$U\mid S=s\sim Q_s$ independent of $X$ given $S$. For every
event $A$ determined by $(S,U)$ put
$L_A(B)=\Pr(Z\in B,A)$. The rule that adds $m$ to its report on
$A^c$ is still strictly equivariant. Consequently
$$
 L_A+\delta_m*L_{A^c}=L_* * K_m
$$
for probability measures $K_m$. Send $m\to+\infty$ along a
subsequence with vague limit $K$ of mass at most one (use the
one-point compactification). Testing against continuous compactly
supported functions gives $L_A=L_* * K$. Indeed integrating a
translated test against $L_*$ gives a continuous function vanishing
at infinity, also valid for vague convergence with bounded mass.
Repeating for $A^c$ gives $L_{A^c}=L_* * K'$.

Now $K+K'$ is a probability and $L_*=L_* *(K+K')$. The
characteristic function of $L_*$ is nonzero near zero. Hence that
of $K+K'$ equals one there, forcing $K+K'=\delta_0$ (use two
nonzero frequencies of irrational ratio). Thus
$L_A=\Pr(A)L_*$ for every such event. The error $Z$ is independent
of $(S,U)$. But its conditional law given $s,u$ is $P_s*\delta_u$.
This forces 2. The proof needs no moment or density assumption
once (2) holds.

### Why the two criteria are different

| Location observation | Least attainable convolution factor | One estimate minimax at every radius |
|---|---|---|
| Gaussian shift | Yes | Yes |
| One-sided exponential shift | Yes | No |
| Random interval | No | Yes |
| Translated fractional Poisson process | No | No |

A full scalar shift has just one conditional law. For exponential
noise of rate one, a length $2r$ interval of largest probability
starts at zero. Its center is $r$ and changes with the precision.
For the [random interval](sources.md#what-the-structure-theorem-gives)
the conditional laws are centered uniforms of random length.
The midpoint works for every radius although no least attainable
convolution factor exists. These two experiments even have [the same best coverage
curve](precision.md#identical-optimal-curves-with-different-answers).

### Translated fractional Poisson process

For this experiment the [conditional density is log-concave](nested-location.md#the-translated-poisson-endpoint).
The optimal interval can move its center with the width and
remain nested. Here we ask about a fixed center and convolution.

Consider the [endpoint experiment](../evaluations/2026-12-14-twobeta-poisson.md#coordinates-and-limit-experiment)
with intensity $C(y-h)_+^{a-1}dy$, $C>0$, $1<a<2$, $h\in\mathbb R$.
Take $T$ the first point, $S$ the configuration of all subsequent
points relative to $T$, and $X=T-h$. Then
$$
 \Pr(X>x)=e^{-Cx^a/a}\quad (x\ge0),\qquad
 S\mid X=x\sim\operatorname{PPP}(C(y+x)^{a-1}dy,\ y>0).            \tag{5}
$$
This follows by applying the cumulative intensity transform to
get a unit-rate process and using independent gaps after its first
point. All configurations here are locally finite with a first
point, up to null sets.

For any $x,x'>0$ the two conditional process laws in (5) are
mutually absolutely continuous. On bounded intervals their
intensities are positive and bounded. At infinity the squared
difference of their square roots is $O(y^{a-3})$, integrable
since $a<2$. More explicitly, on disjoint unit intervals the
affinities are exponentials of minus one half of these integrals,
by summing the Poisson series. The product is positive. For a
direct verification, the square roots of likelihood ratios on
successive initial windows have norm one in $L^2$ of the reference
process and inner products equal to the products of intervening
affinities. They are Cauchy. Squaring the limit gives an $L^1$
density agreeing with the desired probabilities on cylinder sets.
Interchange the two intensities to obtain equivalence.

The joint law of $(X,S)$ is therefore equivalent to the product
of the marginal law of $X$ and any one of those process laws,
by integrating sections in both directions. Disintegration gives
$P_s=\mathcal L(X\mid S=s)$ equivalent to Lebesgue measure on
$(0,\infty)$ almost surely, with no mass outside. This single
support calculation has two consequences.

* No such law is symmetric about a finite center. The theorem on
  [all precisions](#one-estimate-for-all-precisions) gives a finite
  set of radii at which every single rule has a positive worst-case
  shortfall at one or more radii.
* If these were translates of one common law, their identical lower
  support endpoints would force identical laws. This would make
  $X$ independent of $S$. But the probability of an empty first
  gap of length $d>0$ given $X=x$ is
  $\exp[-C((x+d)^a-x^a)/a]$, strictly decreasing in $x$.

There is even a strict squared-error improvement over **every**
constant correction of the first point. The covariance of $X$
with the empty-gap indicator is strictly negative, by comparing
two independent copies of $X$ and using strict decrease.
Thus $E[X\mid S]$ is nonconstant and
$$
 E\operatorname{Var}(X\mid S)
   <\operatorname{Var}(X)=\min_b E(X-b)^2.
$$
The left side is attained by $T-E[X\mid S]$. It is minimax over
all estimators. For squared error truncated at $K$ use the same
uniform-prior proof as for (4) with reward $(K-e^2)_+/K$.
The conditional minima of truncated losses increase to the
conditional variance. Indeed on each fiber near-minimizing
centers must stay bounded as $K$ grows, since on a fixed interval
of positive mass any escaping sequence has divergent truncated
risk. Take a convergent subsequence and apply Fatou. Conditional
second moments are finite almost surely by (5). Monotone
convergence finishes the minimax lower bound.

For example, let $C=a=3/2$ and $d=1$. Write $A$ for the event
of no further point within one unit of the first. Then
$$
 E[X^j\mathbf1_A]=\int_0^\infty a x^{a-1+j} e^{-(x+1)^a}\,dx,
 \qquad E X^j=\Gamma(1+j/a).
$$
Numerical integration gives $\Pr(A)\approx0.19107$. Subtract
$0.70028$ on $A$ and $0.95057$ otherwise (rounded conditional
means). The resulting squared risk is approximately $0.36601$
versus $0.37569$ with the best constant correction, a reduction
of about **2.58 percent**. The minimum risk using the full
configuration could be smaller. At $a=1$ the recentered process
after the first point is independent of the first gap from $h$,
so the improvement vanishes and the simple
exponential shift is recovered.

## One rule across nuisance values

Here is an extension of the averaging argument that also proves
(2). Allow vector locations $h\in\mathbb R^k$ and a nuisance label
$\eta$. Require the same rule to work for every $(h,\eta)$ in
$$
 (T,S)=(h+X,S),\quad (X,S)\sim P_\eta,\qquad
 \tau(h,\eta)=Ah+b(\eta)\in\mathbb R^m.                            \tag{6}
$$
The law of $S$ is $\mu_\eta$. Assume these marginals are dominated
by one countable probability mixture $\mu=\sum w_j\mu_{\eta_j}$
with positive weights. This holds for a total-variation separable
family. No independence of $S$ and $X$ is required.

**Theorem.** A family of error laws $L_\eta$ constant in $h$ is
attainable if and only if, for **one common kernel** $Q_s$,
$$
 L_\eta=\mathcal L_\eta(AX+U-b(\eta)),\qquad
 U\mid S=s\sim Q_s,\qquad U\perp X\mid S.                         \tag{7}
$$
The formula on its own for each separate nuisance value is weaker.
For a single nuisance label and $A=1,b=0$ it gives (2).

**Proof.** Report $AT+U$ for sufficiency. Conversely let
$K(t,s)$ be the conditional law of the original report minus $At$
at observation $(t,s)$. Average it over $t$ uniform on $[-M,M]^k$
to obtain $Q_s^M$. For each $\eta$ the rule $AT+U_M$ with this
kernel has error law approaching $L_\eta$ in total variation. Indeed
under a uniform random $h$ in that cube the original error has
law $L_\eta$. Given $X=x,S=s$, its residual kernel averages over
the cube translated by $x$. Replacing that cube by the original
one costs at most
$$
 E_\eta\min\{1,\|X\|_1/(2M)\}\to0                               \tag{8}
$$
by the relative volume of the difference on one side. This
comparison of averages avoids conditioning any original coverage
or risk guarantee on the invariant.

For each $\eta$, the laws of $U_M$ are tight along integer
$M\to\infty$ by tightness of the resulting errors and of
$AX-b(\eta)$. Thus $\mu(ds)Q_s^M(du)$ is tight by truncating
the countable mixture, in a Polish realization of the space of $S$.
Take a weak subsequential limit with unchanged first marginal and
disintegrate to $\mu(ds)Q_s(du)$. This one limit works for every
$\eta$. Indeed for any frequency $z$ test the joint measures with
$$
 e^{iz^\top u}\frac{d\mu_\eta}{d\mu}(s)
 E_\eta[e^{iz^\top(AX-b(\eta))}\mid S=s].
$$
The factor in $s$ lies in $L^1(\mu)$, so bounded continuous
approximation in that norm and the fixed first marginal justify
passage to the limit. Uniqueness of characteristic functions proves
(7). No diagonal extraction over the nuisance labels is needed.

**Decision consequence.** If the marginal laws of $X$ are uniformly
tight in $\eta$, the minimax risk for any bounded measurable loss
$\ell(\eta,\widehat\tau-\tau)$ equals
$$
 \inf_{Q}\sup_\eta E_\eta\ell(\eta,AX+U-b(\eta)).
$$
Indeed (8) then goes to zero uniformly. Apply the averaging to any
rule, even without constant error law, and bound its risk averaged
over the cube by its worst risk. The reverse direction uses $AT+U$.
This argument compares infima and needs no minimizer.

For $X\sim N(0,\Sigma)$ independent of $S\sim R_\eta$, (7) says
that the Gaussian part can be removed **exactly**. The possible
residuals are precisely the error laws for estimating $b(\eta)$
from $S$ with one rule. Gaussian convolution is injective, so
these residual laws are uniquely determined by the $L_\eta$.
For instance if two nuisance labels give the same $R_\eta$ but
different $b(\eta)$, the residuals must be translates even though
each separate slice allows any residual. For bounded loss the
remaining problem uses the loss averaged over $N(0,A\Sigma A^\top)$.

### Which tangents supply these translations?

In the [minimal Hilbert embedding](gaussian.md#the-directions-that-must-be-gaussian)
write the label set as $V_0$ with the origin included. Suppose a
finite dimensional subspace $E$ satisfies $V_0+E=V_0$.
Then $V_0=E+(V_0\cap E^\perp)$ by subtracting the projection.
The converse also holds. Equivalently, a vector belongs to the
largest such vector space exactly when the line in that direction
through **each** label lies in the set. Closure under addition
and scalar multiplication follows by composing translations.
This tests actual labels, a stronger requirement than lineality
of the closed convex hull (the integers in the real line illustrate
the difference).

For labels $h+v$ in these coordinates the earlier Gaussian
splitting result supplies $T=h+X$ with covariance $\mathrm{Id}/8$
on $E$, independent of an observation $S$ whose law depends only
on $v$. The latter family is total-variation separable by the
tangent continuity bound. Thus (6) applies to any target affine
in $h$ with the same slope for every $v$. For example in the
[mixed endpoint limit](../evaluations/2026-12-14-twobeta-poisson.md#coordinates-and-limit-experiment)
one can first invert the Gaussian block's information matrix and
then use (7) for linear combinations of its coordinates plus a
function of the Poisson labels, on the full unrestricted local
product. This reduction does not assert that a finite-sample
likelihood rule attains the bound.

Translations **of the experiment** need not be vector translations
of this embedding. The random interval has distance $\sqrt{|h-k|}$
between labels. It admits location shifts and is covered by (1),
even though its embedded image contains no affine lines. Indeed
there is no metric midpoint between distinct labels, since the
sum of two squared half-distances is too small for the ordinary
distance $|h-k|$.

## Returning to a local estimation problem

Suppose the sample experiments indexed by $h$ converge by kernels
both ways on every bounded interval to (1), with the scaled target
equal to $h$ or $h+o(1)$ uniformly there. The centering and scale
used here are known in the local problem. The following two
consequences do not presume one set of coordinates over a whole
model.

**Regular laws.** The possible common weak limits of the scaled
estimation error at every fixed $h$ are exactly (2).
An equivariant limit rule can be run after the forward kernels
on intervals growing sufficiently slowly. Conversely use the
reverse kernels on such intervals to turn any sample rules into
rules on the limit observation space. Extract a limiting rule
under a probability mixture of $F_h$ over a dense countable list,
using the [compact rule argument](decisions.md#finite-restrictions-suffice-for-the-lower-bound)
on the one-point compactification of the **estimate** space.
For each $h$ the same extraction gives weak convergence of the
reported estimate under $F_h$, by approximating its density
relative to the mixture in $L^1$. Thus the limit rule has law
$h+L$ at every $h$, with zero probability at infinity.
Formula (2) follows. The same class results if regularity is
required along convergent local label sequences, since the
forward construction has that property.

**All precisions.** Use worst-case coverage on $[-R,R]$, taking
the limit inferior in sample size and then $R\to\infty$. The best
such coverage for a fixed radius is (4), and a single sequence
achieves it for every radius precisely under the conditional
symmetry and unimodality criterion. To see the upper bounds,
apply the same reverse extraction. At each fixed $h$, the limit
rule has at least the asserted coverage by the closed-set
inequality, enlarging the radius by an arbitrarily small amount
first to absorb target errors. Replace infinity by zero, which
can only help. This gives the corresponding thresholds for every
$h$ under a single rule. The finite-list gap therefore transfers
as well. For attainment run the forward construction using the
appropriate conditional centers. Its limiting errors are
atomless, so the small target errors do not affect coverage.
This is a statement along a specified local experiment. Unknown
centers and simultaneous optimization over different tangents
are treated in the [uniform theorem](precision.md) under its
additional assumptions.

## Checks and limits

The [numerical replay](check_symmetry.py) checks the interval,
one-sided noise and the two-correction Poisson example. The
[reading guide](sources.md#generalized-convolution-and-the-role-of-invariance)
distinguishes the classical inputs from the arguments here. A
separate priority review, independent proof review and Lean
verification remain open.

A half-line of Poisson **means** has a distinguished endpoint
and no full orbit of this kind. The results do not classify all
nonhomogeneous experiments. The conditional-shape classification
uses the specified translation action, including how the target
changes under it.
