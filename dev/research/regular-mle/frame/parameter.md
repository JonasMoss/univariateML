# A parameter-consistent ordinary near-MLE

[Lean theorem](../../../lean/Asymptotics/Intrinsic/ParameterChart.lean) · [Two-piece normal pilot](TwoPiece.lean) · [Fitted-law theorem](README.md) · [Applicability screen](screen.md)

## Statement

Use the [same normalized density versions and IID setup](README.md#the-pointwise-theorem).
Let $E$ be a finite-dimensional real normed space of dimension $d$ with
its Borel structure. Let $m_n$ be the reported increment from the true
parameter. Write $p=f_0$, $c(h)=2(\sqrt{f_h}-\sqrt p)$ and take the
following hypotheses.

* **Local patch.** On a closed ball about zero of positive radius all
  $f_h$ belong to the model $Q$. For almost every observation the density
  section is continuous on the ball. For one integrable $W$, each $h$ in
  the ball satisfies $c(h)(x)^2\le W(x)\|h\|^2$ almost everywhere.
* **First order and rank.** Almost every $c(\cdot)(x)$ is Fréchet
  differentiable at zero. If $D_xv=0$ almost everywhere then $v=0$,
  where $D_x$ denotes this derivative.
* **Complexity.** The square roots on some positive-radius parameter ball
  have finite VC subgraph dimension. The two balls can differ.
* **Fit.** Each $m_n$ is a.e. measurable and $m_n\to0$ in probability.
  For every $a>0$, with probability tending to one, $f_{m_n}\in Q$,
  truth and fit are positive at the sample, and the fit loses at most $a$
  in total log likelihood against every sample-positive trial in $Q$.
  Exceptional events use the outer probability convention.

Then `RootPatch.parameterLimit` supplies a linear equivalence
$B:E\to\mathbb R^d$ and an isometry $J:\mathbb R^d\to L^2(\mu)$ such that

$$
Dc(0)=JB,\qquad \sqrt n\,m_n\Rightarrow B^{-1}Z,\qquad Z\sim N(0,I_d).
$$

In Euclidean coordinates the information form is
$\langle Dc(0)u,Dc(0)v\rangle=\langle Bu,Bv\rangle$, so the covariance
is $(B^* B)^{-1}$. The formal conclusion is the displayed factorization
and convergence. There is no parameter dimension cutoff beyond finiteness.

## Why a local patch is enough

1. The pointwise construction and dominated differentiation use no cover.
   The proof now exposes `RootPatch.linearize` and `FirstChart.dqm_of_patch`.
   Full rank gives a lower bound for the derivative. Subtracting the little-o
   remainder gives $\|h\|\le C H(p,f_h)$ on a sufficiently small ball.
2. Use the image of a smaller ball as the comparison model. Its Hellinger
   cover follows from that bound, and its VC condition follows by restriction.
   Global comparison against this image still holds on the event that the
   fitted increment belongs to the ball. The probability lost is at most the
   sum of the probabilities of failed global comparison and leaving the ball.
3. Dominated convergence gives continuity of the chord into $L^2$ on the
   original ball. The proof uses a simultaneous envelope obtained by a
   countable dense set and section continuity. Extend the chord by zero
   outside the ball using the truth as fallback. This measurable extension
   agrees locally with the original chord. It is used only in the proof.
   The estimator and the likelihood optimization are unchanged.
4. Apply the intrinsic law theorem to the extension. Composing with
   $B^{-1}J^*$ gives derivative identity at zero. The existing
   `undoChart` argument returns to the reported increment.

This result needs parameter consistency. When only consistency of the
fitted laws is known, keep [the recovery argument](../recovery.md).
An exact MLE is included when the comparison events hold. Attainment,
uniqueness, gain limits and constrained boundary limits are separate.

## Moving-join pilot and stopping decision

[TwoPieceNormalRegular.reported](TwoPiece.lean) uses the original
[near-MLE hypothesis and consistency theorem](../../../lean/Asymptotics/Families/TwoPieceNormalLimit.lean).
For the three-dimensional two-piece normal it proves consistency and the
displayed pushforward limit for the existing `rootNError`. The proof
converts total log likelihood comparisons by subtracting the same truth
term from both sides. Positivity makes every trial sample-positive.
It uses the existing local score and density estimates via
`RootPatch.of_score`. A continuous score projection vanishing a.e.
vanishes everywhere, so the existing gradient independence proves rank.

The family-specific VC proof needs only quadratic pieces. In four strictly
alternating comparisons there must be a join between the first and last
observation, including the last and excluding the first. Otherwise each
candidate uses one fixed Gaussian piece throughout, contradicting
`normal_comparisons`. Three disjoint ordered blocks of four would need
three joins. The pair has at most two. Thus the alternating length is at
most 11 and the same bound works for VC-subgraph dimension of the roots.
Sharpness is irrelevant here.

**Keep the existing endpoints.** The pilot uses 144 code lines including
five imports and three checks. Even the combined existing Expectation
and Limit files have only 119 code lines. The pilot still uses their
dependencies and the consistency theorem in Limit. It does not prove the
matrix equality required by `Efficient` or replace the held-coordinate
suite. The proof verifies applicability without earning a deletion.
A future migration would need shared conversions and savings in the
local estimates themselves. The separate generic infrastructure grew by
222 code lines including the umbrella import (166 ParameterChart, 35
FirstChart, 12 ScoreChart, 9 PointwiseChart). The source audit's historical
family savings remain separate.

## Verification

Lean 4.36.0 checked FirstChart, Centering, ScoreChart, ChartGaussian,
ChartLimit, Frame, RegularChart, PointwiseChart and ParameterChart.
[Generic checks](CheckParameter.lean) and [pilot checks](TwoPiece.lean)
have [generic](parameter-axioms.txt) and [pilot](two-piece-axioms.txt)
axiom reports. The pilot uses Mathlib's SeparableMeasure instance for
real Lebesgue observations. The umbrella import was added without
building the full umbrella. Reproduce the two bookkeeping checks with
`python3 -B lean_compression.py --check` and `python3 -B frame/audit.py --check`
from regular-mle.
