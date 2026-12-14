# Intrinsic Hellinger geometry and uniform inference

Research programme opened 14 December 2026 · [Next questions](../../roadmap/2026-12-14-intrinsic-geometry.md) ·
[Worked confidence intervals](endpoint-examples.md) · [Unified theorem](transfer.md) · [Proof audit](transfer-audit.md) ·
[Space of laws](#five-questions-about-a-space-of-laws) ·
[Scores and DQM](scores.md) · [Symmetry](symmetry.md) ·
[One estimator for all precisions](precision.md) · [Nested confidence sets](nested.md) · [Uniform decisions](decisions.md) ·
[Functionals](functionals.md) · [Rates](modulus.md) · [Expected diameter](expected-diameter.md) · [Open threads](../../roadmap/2026-12-14-intrinsic-geometry.md#open-threads) ·
[Array theorem](../evaluations/2026-12-14-tangent.md) ·
[Two moving endpoints](#two-moving-beta-endpoints) ·
[Sources](../evaluations/2026-12-14-geometry-literature.md) ·
[Pointwise MLE inventory](../asymptotics-coverage/README.md)

**The scientific goal is to understand the geometry of the probability
laws themselves.** Which models are intrinsically singular? Where do
aliasing, nuisance compensation and the choice of coordinates create the
appearance of singularity? Where in the sample space is information
concentrated as the law changes? A theorem answering one of these
questions is a result in its own right, including in families with no MLE.

**The long-term application is uniform inference.** Use that geometry to
construct confidence sets with stated coverage and meaningful size even
for sequences approaching faces or their intersections. Compare the
actual likelihood rule with what the data allow under a specified loss.
Keep the two goals separately assessable.

## Two confidence procedures to try

The [worked example and code](endpoint-examples.md#try-the-two-procedures)
use only four order statistics. Both give finite-sample lower
bounds on coverage without a likelihood fit.

* [Tukey location](endpoint-examples.md#tukey-location-with-unknown-scale-and-shape)
  with arbitrary scale and unknown shape in $[1,L]$. The optimal
  asymptotic 95 percent cap is unchanged by estimating scale.
  The optimal expected length increases by a factor of about 1.758
  compared with knowing both nuisance parameters.
* [Beta endpoints through shape one](beta-through-one.md)
  with both shapes unknown. The joint rectangle adapts to two
  different rates on compact shape boxes below two. It achieves
  the sharp pair of asymptotic caps for the displayed allocation
  when both limiting shapes are at most one. The simulation table
  records substantial excess length at moderate sample sizes.

## Reading route for uniform inference

Start with the [95 percent confidence-set result](transfer.md#what-this-means-for-a-95-percent-confidence-set).
For continuous real targets with positive local oscillation in
our compact doubling iid setting, the same growth test decides
whether the local rate is achievable and whether one procedure
can attain sharp local expected diameter with uniform coverage.

1. [Localization](transfer.md#one-theorem-for-simultaneous-risk-bounds)
   asks when procedures on fixed sampling neighborhoods can be
   combined without knowing the true center.
2. [Identification](transfer.md#identifying-the-bounds-from-experiments)
   replaces those neighborhoods by limiting statistical experiments
   when actions and losses transfer in both directions.
3. The [application table](transfer.md#which-problems-does-this-cover)
   lists what each decision problem adds. The [proof audit](transfer-audit.md)
   records two counterexamples to broader claims and outstanding
   verification work.

The earlier proofs below remain useful for details and alternative
constructions. The geometry questions also stand on their own.

## Five questions about a space of laws

Start with an arbitrary collection $\mathcal P$ of probability laws.
There are no parameters to choose. At sample size $n$, stand at one
law $P$ and multiply all Hellinger distances by $\sqrt n$. Keep the
whole neighborhood in view. At each point $Q$ in it, the statistician
can observe a sample of size $n$ from $Q$. Now let $n$ grow.
The center can stay fixed or move with $n$.

| Layer | Question |
|---|---|
| Geometry | Which laws are close? What does completion add? How many distinguishable neighbors fit in a small ball? |
| Metric tangents | What shapes appear under magnification? Do different centers or scales give different shapes? |
| Statistical tangents | What can one observe in the limit at each point of that shape? Which aspects are forced by the distances? |
| Decisions | For a given target and loss, what risk is attainable? What rule does likelihood maximization actually induce, including ties and escapes? |
| Uniform inference | Can one procedure, without knowing the center, cover the target at the stated level with controlled size across all truth sequences? |

The first two questions use only distances. The third remembers the
sampling laws as well. The last two require choices about what to
estimate and how to judge the answer.

## What the shape tells us

Consider a coin whose probability of heads can be anywhere from zero
to one half. Its two ends are mirror images in Hellinger distance.
Both magnify to the same half-line. Yet near all tails the informative
observation is a **Poisson count**, and near the fair coin it is a
**Gaussian measurement**. The [coin calculation](gaussian.md#a-coin-with-two-geometrically-identical-ends)
takes just the two probabilities. A [second example](gaussian.md#one-metric-tangent-and-a-continuum-of-statistical-tangents)
has one fixed law, one limiting half-line and a continuum of
inequivalent statistical limits along different subsequences.

There is an exact distinction. A full line forces Gaussianity.
A half-plane forces an independent Gaussian observation parallel to
the edge and permits a count in the inward direction. In general
embed the limiting shape in its smallest closed affine Hilbert space
using distances alone. **The shape forces a Gaussian shift in every
iid realization exactly when its closed convex hull fills that space.**
The statement concerns the whole magnified shape, even for questions
about a pair of nearby points.

Read the [directional result](gaussian.md#the-directions-that-must-be-gaussian)
for the reason. Square roots of Poisson intensities must stay
nonnegative. They cannot vary linearly along an entire two-sided
line. The written proofs give the precise scope.

1. [Magnifying a space of laws](tangents.md) characterizes when every
   sequence of centers and scales admits a subsequential limit. Even
   without that uniform condition, any proper metric limit supports a
   statistical limit after further extraction. A
   [full sequence criterion](tangents.md#which-experiments-occur-along-the-full-sequence)
   says which experiments can arise at a fixed law at all scales.
   Taking $k$ independent copies must be equivalent to magnifying
   the shape by $\sqrt k$.
2. [One representation on the whole tangent](structure.md) gives
   the possible experiments as independent Gaussian and Poisson
   observations subject to a norm identity and positivity.
3. [Which shapes force Gaussian limits?](gaussian.md) proves the
   convex hull test and constructs models realizing the alternatives.
   General realization uses subsequences. For cones the two alternatives,
   when available, can already occur along full sequences.

## What replaces differentiability in quadratic mean?

A full Euclidean metric tangent at a fixed law supplies
[a quadratic mean expansion with scores that can move](scores.md#reading-the-result-without-a-chart)
along its realizing sequence. It gives local asymptotic normality
and the [Gaussian convolution bound](scores.md#efficiency-and-a-fixed-influence-function).
Ordinary DQM in a given chart additionally requires that the
scores settle down in $L^2$ across scales. A
[mixed Hellinger distance test](scores.md#an-exact-distance-test-for-dqm)
detects exactly this at an interior point.

Without a chart we can still ask what a fixed summary of each
observation retains. The [partition criterion](scores.md#a-test-without-coordinates)
connects recovery of a local experiment to compactness of the
normalized root increments in the score space. In a
[Gaussian example](scores.md#a-gaussian-shift-whose-information-moves)
the efficient variance is one at every setting, but a fixed
influence function can cost any factor or fail to exist.

## Can one estimate be optimal at every precision?

For each tolerance $r$, minimize the probability of an error
larger than $r$ in local units. Can the **same estimate** attain
every one of these bounds? For a random interval with independent
exponential gaps the midpoint works. Observing just the upper
endpoint gives [the same best curve](precision.md#identical-optimal-curves-with-different-answers)
but the best correction depends on $r$.

The [uniform theorem](precision.md) gives the smallest worst
shortfall over centers and fixed positive radii for Euclidean
targets under the functional theorem's assumptions. Each limit
must admit a single rule meeting the bounds at that law. A
conflict can be witnessed by finitely many truths and radii.
The estimator need not know the center.

For a full scalar translation experiment, write the observation
as $(h+X,S)$ where $S$ stays fixed under translation. The
[conditional distribution of the noise given the invariant](symmetry.md)
answers two distinct questions.

* **One estimate for all precisions** requires each conditional
  density to be symmetric and unimodal about its own center.
* **One attainable convolution factor for all equivariant errors**
  requires the conditional distributions to be translates of
  a single law.

Neither implies the other. The [translated Poisson endpoint](symmetry.md#translated-fractional-poisson-process)
has neither property for exponent $1<a<2$. In a mixed limit,
[one correction rule](symmetry.md#one-rule-across-nuisance-values)
must work across nuisance values.

## Can optimal confidence sets be nested?

A wider interval can keep every previously covered value while
moving its midpoint. Does that freedom suffice to make the
entire optimal coverage curve attainable?

The [general nesting theorem](nested.md) gives the smallest
possible shortfall across centers and diameter budgets, including
truth-dependent scales. It has a [finite obstruction test](nested.md#a-finite-obstruction-test).
At a known common scale this gives a curve of coverage under
hard diameter constraints.

In a full scalar location experiment with continuous conditional
noise densities, [unimodality is necessary and sufficient](nested-location.md#the-endpoint-swap-and-unimodality).
A recursion covers densities with jumps. The [translated Poisson
endpoint](nested-location.md#the-translated-poisson-endpoint)
has optimal nested intervals even though it admits no single
optimal midpoint.

In the [interval and Gaussian model](nested-location.md#the-same-hellinger-geometry-with-opposite-answers)
the Hellinger distances are identical for all splits. The pure
interval admits optimal nesting. Any positive share of Gaussian
change-point information makes every prescribed pair of distinct
widths conflict. The [optimal shortfall](nested-location.md#sharp-order-for-a-small-gaussian-share)
has order $\sqrt q$ as the Gaussian share $q$ tends to zero.
This is an iid example with a full-sequence limit.

## What does stability mean?

Suppose we know the limiting experiment at a law $P$. Do we get
the same answer if the truth moves toward $P$ as we collect more
data? The [stability study](stability.md) separates three questions.

* At fixed $P$, checking convergence at powers of two and powers
  of three suffices to settle convergence at **all** sample sizes.
* Within bounded $\sqrt n H$ distance of $P$, moving the truth
  amounts to moving the origin in the limiting experiment. The
  answer stays the same exactly when its symmetries can carry the
  origin to any other point.
* For truths approaching at any speed the answer can change even
  when the metric stays identical. Yet if every fixed law in a
  complete model has a limit, [Baire's theorem](stability.md#where-is-stability-automatic)
  gives stability at every speed outside a meagre set of laws.

Exceptional laws can matter for uniform coverage. In the
[interval and Gaussian example](stability.md#one-metric-and-many-experiments),
a purely Gaussian limit at one law coexists with a random interval
limit along a sequence approaching that very law.

## Which limits can we see near one law?

Keep every limiting experiment along truths approaching $P$ at any
speed. Under the [compactness hypothesis](accessible.md#the-collection-and-its-topology),
this collection is [compact and connected](accessible.md#why-the-collection-is-connected).
If two inequivalent limits occur, a continuum must occur. The proof
changes sample sizes to connect nearby laws, so the model itself can
be disconnected.

A [rate bound](accessible.md#how-far-can-we-trust-the-fixed-limit)
describes how far we can move and still use the fixed limit with a
different origin. Beyond that range even knowing the fixed limits
at **every** nearby law can be insufficient. In the
[interval and Gaussian example](accessible.md#all-limits-in-the-interval-and-gaussian-example)
the first additional experiments appear at Hellinger distance of
order $n^{-1/4}$ from the original law. Using any one fixed-law
limit misses the optimal error by over four percentage points in
at least one of [two simple tests](accessible.md#a-difference-in-optimal-testing-error).

## What does this buy us for uniform inference?

Give the statistician a diameter budget $c/\sqrt n$ in Hellinger
distance. They must report a set of laws and pay one if the true
law is missing. How small can the worst probability of error be
as the truth approaches $P$ at any speed?

For compact, uniformly locally doubling models, the
[decision theorem](decisions.md#the-decision-theorem) gives an
exact answer. Solve that decision problem with diameter budget
$c$ in each limiting experiment in $\mathcal A(P)$. Take the
supremum of those minimax errors. This is the optimal local
worst-case limit superior, and **one procedure attains it
simultaneously at every $P$**. It does not take $P$ as input.
The same conclusion holds for a class of bounded estimation losses.

* [How localization works](decisions.md#why-growing-neighborhoods-are-allowed)
  explains why a vanishing pilot fraction suffices even when its
  uncertainty spans many local neighborhoods.
* [Choosing the diameter](decisions.md#choosing-the-diameter-without-knowing-the-center)
  gives finite-sample uniform coverage and bounds on adaptive size
  in probability. Sharpness depends on how the error curve crosses
  the target level.
* [The random interval](decisions.md#a-solvable-nonregular-model)
  gives a closed form for the optimal error, $e^{-c^2}$.
* [Finite lists of hypotheses](decisions.md#the-range-of-risks-for-prescribed-configurations)
  give a separate answer when the list is known to the statistician.

These are existence results for randomized rules. Computing optimal
patch rules remains a separate question.

## What if we only want a functional?

Take a target $\tau(P)$ such as an endpoint. Two laws might have
the same endpoint and different shapes. We keep both observations
in the experiment and record that their target distance is zero.
For a scale that depends on the law, we also retain how that scale
varies over the neighborhood. The [functional theorem](functionals.md)
makes these additions to $\mathcal A(P)$ and gives simultaneous
minimax results for estimation and for the probability of covering
the target within a specified size.

* [Squaring a normal mean](functionals.md#squaring-a-normal-mean)
  leaves the experiment unchanged while the local rate changes.
  Tightness of the normalized diameter can hold even when no fixed
  finite cutoff works with probability tending to one.
* [A power-beta endpoint](functionals.md#power-beta-with-a-moving-endpoint-and-unknown-shape)
  has a scale we can learn even through the critical shape two.
  In the full Gaussian limit, projecting an optimal joint disk
  gives a 95 percent interval about 24.9 percent longer than
  targeting the log endpoint directly.

## How small can honest sets be on average?

Charge for diameter on every report, including a miss. The
[expected diameter theorem](expected-diameter.md#the-theorem)
shows when one sequence with finite-sample coverage attains the
sharp local worst-case asymptotic values near every law. Compute
each value as the supremum over [finite limiting experiments](expected-diameter.md#the-limit-decision-problem)
with their target distances and relative scales. The procedure
does not have to learn the scale. A [localization bound](expected-diameter.md#a-bound-for-combining-local-rules)
controls rare wide reports while reusing all observations.

For the [squared normal mean](expected-diameter.md#squaring-the-usual-interval)
the image of the usual 95 percent interval is minimax for expected
diameter divided by the modulus at $1/\sqrt n$. Changing that
radius to allow a shift of one standard error changes the optimality
conclusion even though the rates agree.
The [tail comparison](expected-diameter.md#a-difference-visible-at-95-percent)
shows that the optimal average-size constant can be exceeded with
vanishing probability away from zero, while at zero every honest
procedure must sometimes exceed it.

**Can a singularity make the optimal constant worse?** The
[Gaussian and Poisson comparison](expected-diameter.md#can-the-singularity-itself-raise-the-optimum)
keeps every Hellinger distance and every target value identical.
At 95 percent the count model at zero alone requires a normalized
expected diameter of at least $1.52951$, strictly above the Gaussian
optimum of $1.38590$ over all approaches to zero. The probability
of seeing no events supplies the extra constraint.

## Can the model and target supply the rate?

Measure the largest change of the target within one sampling
neighborhood,
$$
 w_P(r)=\sup_{H(P,Q)\le r}\rho_Y(\tau(P),\tau(Q)),\qquad r=1/\sqrt n .
$$
If the neighborhood is given, this controls local minimax estimation
error by a [two-law argument](modulus.md#if-the-neighborhood-is-given).
For a procedure that must work at every truth, separate three tests.

* [Honest confidence diameters](modulus.md#an-exact-criterion-for-honest-diameter-rates)
  have this order at every fixed confidence level if and only if
  doubling small radii multiplies the oscillation by a bounded factor
  uniformly in the center. The [iid testing bound](overlap.md)
  shows that 95 percent coverage alone suffices for necessity.
  This is a separate assumption on the target.
* [Nondegenerate local limits](modulus.md#when-the-rate-gives-a-nondegenerate-limit)
  also require reliable decay under a fixed reduction in radius.
  For positive moduli, averaging over nearby radii produces a
  continuous normalization from the laws and target alone.
* [Learning the scale](modulus.md#can-the-data-learn-the-scale)
  asks for vanishing relative error. It can fail even when the
  correct order is attainable, as for the squared normal mean.

A [nuisance example](modulus.md#changing-nuisance-freedom-changes-the-rate)
recovers the change from $n^{-1/4}$ to $n^{-1/8}$ at zero width by
allowing the Gaussian scale to vary inside the Hellinger ball.

The compactness assumption remains in force. [Issue 81](https://github.com/JonasMoss/univariateML/issues/81)
records the noncompact extension for later work.

See [sources and proof status](sources.md) for the scope of the
literature and Lean checks. The earlier array arguments and individual
models below provide tools and tests for this programme.

## What to study

Work with laws modulo equality. For probabilities take a common
dominating measure, for instance $P+Q$, and use
$$
 H^2(P,Q)=1-\int\sqrt{pq}=\tfrac12\|\sqrt p-\sqrt q\|_2^2,
 \qquad 1-H^2(P^n,Q^n)=(1-H^2(P,Q))^n.
$$
Use the metric on laws, or its pullback pseudometric on parameters.
Here *intrinsic* refers to distance between laws independently of their
labels. We use the Hellinger chord distance, without minimizing path
length. The [stratified argmax note](../stratified-argmax/2026-12-06-stratified-argmax.md)
uses twice this squared distance.

The [existence atlas](../existence-atlas/atlas.csv) records what can happen
on a fixed sample. A sample-dependent contact value need not represent a
law. A weak limit need not be in the Hellinger closure either. For example,
a point mass and every continuous density have distance one even when the
densities concentrate weakly at that point. Recheck the closure in this
metric, including paths that never maximize.

Use **pairs of moving laws**. If $nH^2\to0$ their sample laws merge in
total variation. If $nH^2\to\infty$ they can be separated with both errors
tending to zero. The intermediate scale identifies candidates for limit
experiments. Affinities alone do not imply mutual contiguity or specify
the experiment. In particular, retain mass on the part of one support
missing from the other.

## What determines the limit experiment?

The [general argument](../evaluations/2026-12-14-tangent.md) treats
independent infinitesimal arrays on compact parameter sets. In the
iid case assume $nH^2(P_{n,h},P_{n,k})$ converges uniformly to a finite
continuous $D(h,k)$. The experiment converges in Le Cam distance to a
Gaussian shift **if and only if** for every fixed pair
$$
 n\int(p_{n,h}^{1/4}-p_{n,k}^{1/4})^4\longrightarrow0.
$$
Then the squared distances between Gaussian means are $8D(h,k)$.
A relative density change of appreciable size can violate this
condition even if confined to a very small part of the sample space.

The [mixed limit theorem](../evaluations/2026-12-14-tangent.md#the-mixed-limit)
gives a necessary and sufficient convergence test that retains the
joint relative changes across each finite set of hypotheses. Their
limiting measure specifies the Poisson part. The remaining squared
distances specify the Gaussian part. A
[three-hypothesis example](../evaluations/2026-12-14-tangent.md#why-even-all-binary-experiments-can-miss-the-answer)
shows that even all binary experiments together can miss information.
See the [literature review](../evaluations/2026-12-14-tangent-sources.md)
for the classical background and the limits of the source checks.

The [Hellinger energy criterion](../evaluations/2026-12-14-hellinger-energy.md)
records where the squared root differences arise. Energy accumulating
at equality gives the Gaussian part. Away from equality it recovers
the informative Poisson intensities. In a binary comparison the two
endpoints record the two possible directions of support loss. The
[theorem guide](../evaluations/2026-12-14-tangent-sources.md#infinite-divisibility-and-poisson-components)
relates these statements to Janssen, Milbrodt and Strasser (1985).
Their classification of all weak accumulation points still allows
different limits on different subsequences.

## First results

These are written arguments. The pilots use mathematical estimators.
No new package procedure, Lean proof or dependency is included.

| Question | Finding and scope |
|---|---|
| What happens as an endpoint changes regularity? | [One moving power-law edge](../evaluations/2026-12-14-geometry-edge.md) gives a two-point modulus, including nuisance changes, uniform through exponent two on compact patches satisfying explicit rank and smoothness conditions. |
| How large is a small metric ball? | [Packing and testing](../evaluations/2026-12-14-geometry-testing.md) gives the dimension of full endpoint boxes and a conservative confidence construction, including unknown power-beta shapes on any specified compact positive interval. Constants still need calibration. |
| Can we get sharp coverage through a transition? | [Power beta](../evaluations/2026-12-14-geometry-transition.md) gives compact local experiments, estimator laws, capped-loss minimax risk and uniform asymptotic coverage. Truth ranges over all endpoint scales, a compact regular range and an arbitrarily shrinking band below two. Unknown shape is fitted on a fixed compact interval strictly above one. |
| Can coordinates remove a rank loss? | [Skew-normal and skew-t](../evaluations/2026-12-14-geometry-singular.md) require a mixed slant and inverse-df term for two moving points. The resulting chart also gives a moment-based confidence construction on a sufficiently small shape patch. Its numerical extent is open. |
| Is Euclidean metric order enough for a Gaussian projection rule? | [Huber at both ends](../evaluations/2026-12-14-geometry-huber.md) has Euclidean metric order, yet its normalized shape chords converge only weakly to zero. Magnifying the informative region gives a curved Gaussian signal even in a single shape coordinate. |

A useful comparison is between skew-t and Huber. At the normal law the
skew-t root density has a full-rank derivative in the corrected coordinates.
At the two Huber faces a change of scale restores Euclidean **orders**
but the informative observations move into the tails or the shrinking
center. Check the directions of the chords as well as their lengths.

## Two moving beta endpoints

**One and two play different roles.** At an endpoint with beta shape
$p$ the density behaves like distance to the power $p-1$. Below one,
bringing the endpoint up to an observation can make the likelihood
unbounded. At two, the information for translating that endpoint
changes from infinite to finite on crossing upwards. Only the second
transition changes the form of the local distance calculation.

The [two-point theorem and packing bounds](../evaluations/2026-12-14-twobeta-metric.md)
allow both shapes to vary on any compact positive rectangle. If
$h_j$ are endpoint changes in units of the first interval's width,
then locally
$$
 H^2 \asymp \|\Delta p\|^2+\sum_{j=1}^2 \Psi_{p_j}(|h_j|),
 \qquad \Psi_a(t)=t^a+t^2\int_t^1 x^{a-3}\,dx,\quad \Psi_a(0)=0.
$$
Each endpoint has its own resolution. For fixed $a$ solve
$n\Psi_a(t)\asymp1$ to get $n^{-1/a}$ below two,
$(n\log n)^{-1/2}$ at two and $n^{-1/2}$ above. For drifting
shapes retain the integral. With both shapes free the local Assouad
dimension is $2+\sum_j 2/\min(p_j,2)$. Dimension alone loses the
logarithm at two.

For likelihood inference fit shapes in $[L,U]^2$ with $1<L<2<U$.
Keep true shapes on a compact rectangle strictly inside this box.
Locations and positive widths are arbitrary. For every convergent
sequence of true shapes the experiment separates as follows.

* Each endpoint with limiting shape below two contributes an
  independent [Poisson process](../evaluations/2026-12-14-twobeta-poisson.md).
  Changing support can create mass absent under the reference law.
* The remaining endpoints and both shapes form a
  [Gaussian experiment](../evaluations/2026-12-14-twobeta-gaussian.md)
  independent of those processes. Regular endpoints can be correlated
  with each other and with the shapes. Either shape can approach two
  from either direction at an arbitrary speed.

The [global fit and bootstrap proof](../evaluations/2026-12-14-twobeta-fit.md)
connects these experiments to the constrained global maximizer, including
a proof of localization. No preliminary regime selection is needed.
The [unrestricted likelihood problem](../evaluations/2026-12-13-beta-edges.md)
still has its own local branches.

| Confidence construction | Domain and guarantee |
|---|---|
| [Metric tests](../evaluations/2026-12-14-twobeta-metric.md#honest-sets-over-all-locations-and-widths) | All four parameters on any compact positive shape rectangle, even below one. Finite-sample lower coverage bound and matching diameter orders. Constants need calibration. |
| [Fitted-law bootstrap](../evaluations/2026-12-14-twobeta-fit.md#fit-and-statement) | Any coordinate subset under the above fitting restriction. Uniformly asymptotically exact. In the [numerical check](../evaluations/2026-12-14-twobeta-fit.md#numerical-check-of-joint-endpoint-coverage) the rectangle covered only 96 of 128 times in one nominal 95% cell, versus 121 for profile likelihood. |
| [Shape grid and moment screen](../evaluations/2026-12-14-twobeta-envelope.md) | Both endpoints jointly under the same restriction. At least nominal coverage at every sample size including simulation randomness, uniformly asymptotically exact with the same diameter orders. Potentially expensive. |

## Three comparisons

* **Can conditioning remove nuisance?** For $X/b\sim\mathrm{Beta}(1,a)$
  at the true endpoint the proportions of the $-\log(1-X_i/b)$ are
  uniform on a simplex for every $a$. The
  [conditional interval](../evaluations/2026-12-14-geometry-power-calibration.md)
  is exact before capping and can be unbounded. Its bounded version
  has at least nominal coverage and exponentially small excess on a
  fixed compact shape interval above one spanning two, with adaptive
  width. The second endpoint is held in this example.
* **What is hidden by an unknown scale?** Near zero displacement
  in folded normal and zero half-width in Bhattacharjee the
  [resolution](../evaluations/2026-12-14-geometry-compensation.md)
  changes from $n^{-1/4}$ with known Gaussian scale to $n^{-1/8}$
  with free scale. Comparing the two mechanisms on common magnitudes
  about known centers, matched second and fourth moments leave a
  sixth-moment signal at widths of order $n^{-1/12}$.
* **What does maximizing cost?** For
  [Tukey location](../evaluations/2026-12-14-geometry-tukey.md) with
  scale and shape known, $1\le\lambda\le L<\infty$, the limiting
  observation is an interval with independent exponential distances
  to the truth. The midpoint has minimax normalized squared risk
  $1/2$. At every nonuniform shape the global MLE has limiting risk
  $2$, even on sequences approaching either uniform alias. At exactly
  one and two the whole feasible interval maximizes, so selection matters.

## Evidence to record for a new result

Use one note per mechanism when several models share a proof. A complete
study would answer the questions below. Leave later questions open when
only the geometry is known.

1. **Laws.** Specify the observation space, parameters, holds, aliases,
   accessible limiting laws and estimand. Give the neighborhood and the
   constants that can be chosen uniformly.
2. **Metric.** Bound both sides of the distance between moving pairs.
   Identify nuisance directions that can compensate each other. Give
   the distance to a face after allowing all compatible nuisance changes.
   Record local packing or covering rates and any logarithmic factors.
3. **Perturbations.** Solve for the scales visible to $n$ observations.
   Include varying base truths, intermediate speeds and intersections.
   Identify the part of the observation space contributing information.
4. **Experiments.** State which likelihoods or scores converge, under
   which laws, and in which sense. Distinguish convergence at a fixed
   truth, joint likelihood ratios on finite sets, and convergence in
   Le Cam distance on compacts. Specify any singular component.
5. **Decisions.** Identify the limiting rule, a competing rule and the
   loss. Say whether a theorem covers a selected local branch, all
   global maximizers, a closure choice or a numerical procedure.
   Resolve ties at the scale that selects the winner.
6. **Inference.** State the true parameter set separately from the fitting
   domain. Give the coverage quantifier and the size of the set in both
   metric and reported units. Distinguish exact limits, conservative
   bounds and numerical checks. Include counterexamples to extrapolation.

For error probability $\beta$, estimand $\tau$ and domains $\Theta_n$,
honest asymptotic coverage means
$$
 \liminf_n\inf_{\theta\in\Theta_n}
 P_\theta^n\{\tau(\theta)\in C_n\}\ge1-\beta .
$$
Asymptotically exact uniform coverage also controls overcoverage, by
requiring the supremum of the absolute coverage error to tend to zero.
A proof by subsequences must allow **every** sequence in $\Theta_n$,
including rates outside bounded transition windows. Reduction by
equivariance must identify exactly which unbounded directions it removes.
The set containing every law always covers, so report a diameter or
risk bound as well.

## Numerical check of the power-beta transition

Run the [replay](../evaluations/2026-12-14-geometry-check.py) from the repository root
with Python 3, NumPy and SciPy.

    nice -n 10 python3 dev/research/evaluations/2026-12-14-geometry-check.py

The experiment holds the true shape $a=2+c/\log n$ fixed **in each fit**.
For nominal 95% log-endpoint intervals it checks the two signs of the
strictly decreasing endpoint score, respecting the maximum observation.
There are 4,096 draws per cell, with seed 20261214 plus sample size.
The largest binomial standard error is 0.79 percentage points.

| $c$ | Transition interval, $n=256$ | Transition interval, $n=4096$ | Ordinary Wald, $n=4096$ | Ordinary Wald limit |
|---:|---:|---:|---:|---:|
| −2 | 92.4% | 94.1% | inapplicable | inapplicable |
| 0 | 94.4% | 94.6% | inapplicable | inapplicable |
| 0.25 | 93.6% | 95.1% | 52.9% | 49.8% |
| 2 | 95.2% | 95.1% | 87.6% | 88.1% |

The same script integrates the root-density differences directly,
including the support strip, for unit local changes in **both** shape
and log endpoint. Even at $\log n=200$ the scaled squared distance at
$c=0$ is approximately 0.143 against a limit of 0.15625. The check
uses log coordinates to explore the slow convergence. Such sample
sizes describe a deterministic integral. No simulation at those sizes
is needed. These checks do not exercise unknown-shape fitting.

## Sources and formalization

Read the [literature guide](../evaluations/2026-12-14-geometry-literature.md)
for precedents and the scope of the source checks. No priority claim
is intended. The [divergences and testing audit](../evaluations/2026-12-14-geometry-lean.md)
identifies a Statlib revision with matching Lean and Mathlib versions.
The [metric entropy and experiments audit](../evaluations/2026-12-14-geometry-entropy-lean.md)
identifies existing primitives and hypotheses that still need proof.
Prioritize reusable difficult results. The immediate scientific work
does not depend on a broad empirical-process port.
