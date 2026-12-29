# Intrinsic Hellinger geometry and uniform inference

[Guide to the results](guide.md) · [Main theorem](transfer.md) ·
[Worked intervals](endpoint-examples.md) · [Open questions](../../roadmap/2026-12-14-intrinsic-geometry.md#open-threads)

**Paused on 14 December 2026.** This phase has written proofs, a
[review of the uniform inference argument](transfer-audit.md) and two
runnable confidence procedures. The procedures came after that review.
[Evidence and sources](sources.md) distinguish the checks from external
review and Lean verification, both outstanding. The package fitters and
`confint` are unchanged.

**Family studies added on 29 December.** The
[GIG face experiments](../evaluations/2026-12-29-gig-faces.md#moving-pairs-and-nuisance-freedom)
allow unknown gamma coordinates. The [Ferguson endpoint](../evaluations/2026-12-29-ferguson-endpoint.md)
has a moving-truth selection law and a separate one-sided procedure
with finite-sample coverage and a width bound near the uniform law.
The [variance-gamma location study](../evaluations/2026-12-29-vg-location.md)
gives Hellinger constants, a Poisson regime and Gaussian experiments
with moving transitions at indices one half and three quarters.
At known index its [interval bounds](../evaluations/2026-12-29-vg-location.md#what-the-location-scale-permits)
match in order even when the global likelihood is unbounded.
For [sinh–arcsinh](../evaluations/2026-12-29-sas-geometry.md#intrinsic-geometry)
the same affine limit gives a one-sided parameter with location held
and a signed parameter with scale held. The two fits have different
[selection probabilities](../evaluations/2026-12-29-sas-geometry.md#what-an-exact-fit-selects).
The [generalized hyperbolic experiment](../evaluations/2026-12-29-gh-geometry.md#the-skew-t-experiment)
at a nonzero skew t boundary gives three rates for the gap between
tilt and the tail coefficient, including a logarithmic transition.
For [classical hyperbolic](../evaluations/2026-12-29-hyperbolic-geometry.md)
the four boundaries give a smoothing process, two different Gaussian
projections and a Poisson experiment at the exponential corner.
For [q-Gaussian fits](../evaluations/2026-12-29-qgauss-geometry.md)
the joint endpoint law changes at the uniform and logarithmic thresholds.
The [signed square and sine examples](../evaluations/2026-12-29-singular-experiments.md)
give a simultaneous rank-calibrated interval at a pole and a threshold
for estimation on growing frequency bands.
These are written arguments outside the original transfer audit.

## Five questions about a space of laws

Start with a family of probability laws, without choosing coordinates.
Geometry is a goal in its own right. The inference question is whether
one procedure can cover a target uniformly while staying small near
each law, even as the truth moves with the sample size.

| Question | Main finding | Derivation |
|---|---|---|
| Which laws are distinguishable? | At sample size $n$, the transition occurs at Hellinger distance of order $1/\sqrt n$. This accounts for lost support and allows different labels for the same law. | [Distances](guide.md#distance-conventions) |
| What does a neighborhood look like at that scale? | Magnify distances by $\sqrt n$. Even the same limiting shape can support different observations. | [Tangents](tangents.md) and [coin example](gaussian.md#a-coin-with-two-geometrically-identical-ends) |
| What does the statistician observe? | A joint Gaussian and Poisson representation describes the possible limits. The shape determines which directions must be Gaussian. Moving truths can reveal limits missed at every fixed truth. | [Representation](structure.md), [Gaussian directions](gaussian.md), [drift](accessible.md) |
| What should we report? | The answer depends on the target, loss and nuisance freedom. Identical distances can give different optimal expected lengths or different answers about nesting. | [Expected diameter](expected-diameter.md#can-the-singularity-itself-raise-the-optimum) and [nesting](nested-location.md#the-same-hellinger-geometry-with-opposite-answers) |
| Can one rule work without knowing the true center? | Under the transfer hypotheses, one sequence of rules attains the sharp local worst-case bounds simultaneously at every law. | [Transfer theorem and scope](transfer.md#which-problems-does-this-cover) |

## Reading route for uniform inference

The [95 percent theorem](transfer.md#what-this-means-for-a-95-percent-confidence-set)
gives a concrete test. Assume iid data on a standard Borel space and
a [Hellinger-compact model](tangents.md#start-with-the-laws). This means
compactness of the square roots of densities in $L^2$ under a common
dominating measure. Assume each sufficiently small ball can be
covered by a fixed number of half-radius balls, with the same number
and radius threshold at every center. For a continuous real target
$\tau$ let
$$
 w_P(r)=\sup_{H(P,Q)\le r}|\tau(Q)-\tau(P)|
$$
be positive at every law and positive radius. This is how far the
target can move while the law stays close.

**Can we cover at least 95 percent uniformly and keep diameter of
order $w_P(1/\sqrt n)$ at the true law $P$?** This is possible exactly when
$w_P(2r)\le K w_P(r)$ for a common finite $K$ at all sufficiently
small radii. This second doubling condition concerns the target.
Here “of order” means that the ratio of diameter to this unit stays
bounded in probability uniformly over the true law.
[Squaring a normal mean](modulus.md#the-squared-normal-mean) illustrates
the change from $1/\sqrt n$ at a fixed nonzero mean to $1/n$ at zero.

A possibly randomized procedure can cover at every sample size and
attain the sharp asymptotic local worst-case **expected** diameter
in these units. To get that constant,
solve the problem in every limiting experiment accessible along truths
approaching $P$ at any speed and take the worst value. The procedure
need not estimate the unit consistently. This leaves the computation
of optimal rules open in general.

* [Localization](transfer.md#one-theorem-for-simultaneous-risk-bounds)
  combines rules for small neighborhoods without knowing the center.
  [Identification](transfer.md#identifying-the-bounds-from-experiments)
  justifies replacing the local sample problems by limiting experiments.
  An [exact cutoff](transfer-audit.md#why-a-hard-cutoff-needs-care) can
  break that second step.
* The bound concerns the worst approach to each law. It need not be
  optimal on each individual sequence. Choosing a confidence level
  after seeing the data requires a separate argument.
* The [pointwise MLE inventory](../asymptotics-coverage/README.md)
  asks what a specified estimator does at fixed truth. All 1,049
  rows have evidence. The [185 local rows](../asymptotics-coverage/README.md#what-remains-after-every-row-has-evidence)
  split into 63 global laws and 122 unbounded cases. Whether a
  numerical fitter inherits a limit is a further question.

## Two confidence procedures to try

Both [research procedures](endpoint-examples.md#try-the-two-procedures)
use four order statistics for ordinary sample sizes. Each has a direct
finite-sample lower bound on coverage for a prespecified model and shape
range. Their proofs handle arbitrary locations and scales directly.
The [general noncompact problem](https://github.com/JonasMoss/univariateML/issues/81)
remains open.

* **[Tukey location](endpoint-examples.md#what-estimating-the-scale-costs).**
  For $1\le\lambda\le L<\infty$, freeing scale leaves the optimal
  asymptotic fixed length and squared risk unchanged. At 95 percent
  the optimal expected length rises by about 76 percent relative to
  knowing both scale and shape. With known support length we can
  recognize samples that leave a wide range of possible locations.
* **[Joint beta endpoints](beta-through-one.md).** Both unknown shapes
  may cross one, where the unrestricted likelihood can diverge.
  On compact shape rectangles inside $(0,2)^2$ the side lengths
  adapt to both rates. Sharpness for prescribed side lengths requires
  both limiting shapes at most one in the present proof. The
  [comparison of four methods](guide.md#two-moving-beta-endpoints)
  distinguishes this result from likelihood inference through two.

## Reproduce the checks

From the repository root with Python 3, NumPy and SciPy, run

~~~sh
export OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 OMP_NUM_THREADS=1
for check in dev/research/geometry/check_*.py; do
    nice -n 10 python3 -B "$check" || exit 1
done
~~~

The [overlap check](check_overlap.py) verifies two rational polynomial
certificates. The [endpoint replay](check_endpoint_examples.py) checks
the formulas and simulates coverage and width. The proofs assume exact
arithmetic. Floating-point simulations cannot certify coverage.
The [detailed guide](guide.md) links the additional model-specific
checks and the [evidence checklist](guide.md#evidence-to-record-for-a-new-result).

**If resumed**, start with the [cost of unknown beta shapes](../../roadmap/2026-12-14-intrinsic-geometry.md#trigger-to-revisit).
The 95 percent converse already has a [written proof](overlap.md).
