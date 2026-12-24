# Two-piece Student and the moving join

**Decision.** Keep the four-dimensional relative-score limit. Lean now proves the shared population identity for a score with a radial Lipschitz bound. The application below uses source review at ea2a97166. The two-piece Student family files remain unchanged. File names below are relative to dev/lean/Asymptotics.

## What works

The reported model has positive standard deviation, positive skew parameter and $\nu>2$. In natural coordinates write $m$ for the mode, $u_i$ for a side scale and $t=1/\nu$. At fixed $x=m$, varying $m$ gives matching first derivatives but one-sided log density curvatures
$$
 -(1+t)/u_1^2,\qquad -(1+t)/u_2^2.
$$
This follows directly from Families/TwoPieceStudentBase.lean, sideLog_formula. The reported location shifts the mode with unit derivative. Unequal widths therefore violate the score derivative hypothesis of Basic/DominatedScore.lean. Even at symmetry, nearby widths can differ. Excluding a single null set for all parameters also fails because the mode traverses an interval. At each fixed truth only one observation needs exclusion.

First derivatives and rank survive. TwoPieceStudentLocal proves naturalSide_join, log_deriv, local_score_envelopes for every positive exponent and gradient_independent. TwoPieceStudentMoments gives information_posDef even at symmetry. A coordinate restriction inherits positive information by injectivity.

For dominatedC1 take $M=C(1+x^2)^{-a}$ and $L=B(1+x^2)^b$. Choose $0<b<(a-1/2)/4$ to integrate both $ML^2$ and $ML^4$ under Lebesgue measure. The present joint_envelopes chooses the endpoint and proves only the margin for $ML^2$. A smaller exponent is available by shrinking the ball. The obstacle is downstream. Chaining/Local.lean and Chaining/C1Near.lean require $0<d<4$ to use the fourth-moment chaining proof. TwoPieceStudentHeld.held_near_mle_limit quantifies over every embedding, including the identity. Migrating only proper nonempty slices leaves the full proof live.

## Verified population theorem

On a closed ball about $p$, assume measurable observation sections, normalized nonnegative densities, $Df_q=f_q s_q^*$, $f_q\le M$, $\|s_q\|\le L$ and $\|s_q-s_p\|\le L\|q-p\|$. Require $M(L+L^2)$ integrable and a measurable $H_p$ with $Ds_p=H_p$ almost everywhere under the reference measure. The density derivative bound gives $|f_q-f_p|\le ML\|q-p\|$, hence
$$
 \|f_q s_q-f_p s_p\|\le M(L+L^2)\|q-p\|.
$$
Differentiate normalization at each interior point to center the weighted score. Differentiate that zero integral only at $p$ using hasFDerivAt_integral_of_dominated_loc_of_lip'. This gives the mean Hessian identity. The radial bound implies $\|H_p\|\le L$ almost everywhere. The existing exponent margin $a-2b>1/2$ suffices for this route in any dimension.

Basic/LipschitzScore.lean proves `lipschitzScore` for a convex neighborhood in any finite Euclidean dimension. The Lean proof obtains integrability of the sum of Hessian and score outer product directly from the Lipschitz differentiation theorem. Subtracting the separately integrable outer product gives Hessian integrability. Both score constructors now use `centeredWeightedScore` in Basic/DominatedScore.lean. CheckLipschitz.lean records the five axiom checks in lipschitz-axioms.txt.

## Written family application

CheckJoin.lean verifies `polynomialJoinIdentities` conditionally on the chart inputs and the exact shape of `joint_envelopes` in dimension four. The axiom line in join-axioms.txt lists the standard three axioms. The check also emitted style warnings. The following last instantiation is written only. The full family and its downstream limit modules were not rebuilt.

In the reported chart take $p$ in `domain`, use `density`, `gradient`, and the section `fun x ↦ hessian x p`, and choose the mode `chart p 0`. The density-law relation holds by definition. The measurable sections are supplied by `density_continuous`, `gradient_measurable`, and `hessian_measurable`. Use `density_integral`, `density_pos`, and `density_deriv` throughout the ball from `joint_envelopes`. Apply `gradient_deriv` at $p$ only. The exceptional singleton has zero Lebesgue measure.

The density envelope is $C(1+x^2)^{-a}$ and the score envelope is $B(1+x^2)^b$. Expanding $M(L+L^2)$ gives the sum of two kernels controlled by `StudentSmallDf.weighted_kernel_integrable` with exponents $b$ and $2b$. The same specialization works at the input level for the two ambient charts, with mode `p 0` for T2Local and `chart p 0` for T2Mean. Rank, fit geometry, consistency and the limit consumer remain separate.

## Compression budget

The following inclusive blocks match line for line across three charts. Counts exclude blank lines. Prefix each file with Families/TwoPieceStudent and append .lean.

| Block | Reported | Ambient | Mean-preserving | Code per copy |
|---|---|---|---|---:|
| Private helpers and centering | Moments 74–131 | T2Local 665–722 | T2Mean 360–417 | 55 |
| Mean Hessian and rank one | Expectation 190–239 | T2Local 953–1002 | T2Mean 648–697 | 49 |

These 312 lines are a gross budget. Sharing one copy leaves at most 208 lines before adaptation if the generic argument costs one copy. Preserve public weightedScore and density_lip lemmas. Retain a replacement only if shared costs plus all adapters beat the original budget and the reported, held and face consumers still verify.

A smaller independent option uses existing results. Move integral_rankOne_eq after mean_hessian_rankOne in each chart. Assemble ScoreIdentities from the five existing conclusions, then use its matrix lemma with information_entry. Derive information_symmetric from Basic/Gaussian.information_inner_comm and real_inner_comm. The two proofs occupy 24 and 16 nonblank lines per chart. A ten-to-thirteen line adapter per chart suggests roughly 80–90 saved lines across three charts before any extra imports. This estimate excludes the earlier 312-line budget.
