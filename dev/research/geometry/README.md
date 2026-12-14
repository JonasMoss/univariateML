# Intrinsic Hellinger geometry and uniform inference

Research programme opened 14 December 2026 · [Next questions](../../roadmap/2026-12-14-intrinsic-geometry.md) ·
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
