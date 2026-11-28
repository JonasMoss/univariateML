# Independent review of the lean-misc2 atlas rows

TASK-578 · Base revision `9d0071d8`

Reviewed all 26 mapped declarations against the current atlas. Seven rows
receive at least one full grade, six receive partial grades only, and 13
remain inventory entries. Six claims move from written to Lean. The existing
binomial neighbor rule and all-free hypergeometric computability claim stay
at partial Lean coverage. [Reviewed fragment](../existence-atlas/lean-map.d/lean-misc2.csv) · [Atlas](../existence-atlas/atlas.csv) · [Proposed binomial replacement](2026-11-28-atlas-coverage39-data/proposed-proofs-not-joined.csv)

## Grades and scope

I used the atlas masks and current claim wording, including the distinctions
between a likelihood limit, its approach path and its winning condition.
For each joined claim I checked every branch, both directions of an iff and
the entire maximizing set where asserted. The four generic trigamma lemmas
are supporting declarations outside the 26-row fragment. [Audit standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged) · [Generic trigamma source](../../lean/UnivariateML/Generic/MC2TrigammaIntegral.lean)

| Declaration | Grade | Scope checked |
| --- | --- | --- |
| Tukey lambda `all_free_explicit_criterion` | Full criterion | Strict majority divergence, strict sub-half attainment and the exact half comparison including equality. |
| `explicit_upper_scale_exclusion`, `explicit_location_exclusion`, `explicit_spacing_exclusion`, `explicit_range_exclusion` | Inventory | Exterior estimates used to derive the box. The location estimate is conditional on the upper scale bound. The two small-scale estimates cover different shape bands and use multiplicity or spacing information. |
| Generalized beta `held_scale_first_shape_unique` | Full uniqueness, partial criterion | Singleton global argmax and strict concavity of the optimized power profile for every positive held first shape, with fixed endpoint strictly above the nonconstant positive sample. The constant nonattainment direction of the criterion is separate. |
| `neg_logBeta_second_shape_hasDerivAt` | Inventory | Normalizer derivative. |
| Triangular `all_free_knot_comparison` | Full uniqueness and criterion | Exactly all highest fitted observed knots with unique endpoint pairs, no constant winner, the heavy or balanced binary rule including (0,1), and almost-everywhere uniqueness at three or more levels on each fixed-count stratum. A highest knot exists on nonconstant data by finiteness. |
| `ae_no_separated_knot_ties`, `ae_no_interior_knot_ties` | Partial uniqueness | Ties excluded among conditional knot-chart winners for separated or interior pairs, respectively. |
| `ae_no_knot_ties`, `ae_unique_expanded_sample` | Partial uniqueness | The former excludes cross-chart ties for three or more levels given fitted chart winners. The latter proves existence and singleton cardinality on all such fixed-count strata by using a surjective assignment of observations to levels. The constant and two-level branches belong to the joined theorem. |
| `interior_knot_scores_incompatible`, `extreme_knot_score_ratio_lt_one`, `knot_charts_ae_equal_gradients` | Inventory | The first two are implications of score equations. The gradient lemma assumes chart winners and their tied heights. It supplies a necessary condition for a tie. |
| Binomial `all_free_finite_comparison` | Full criterion, partial uniqueness and failure | Finite scan retains every underdispersed co-winner, with exact constant sets and empty overdispersed or equidispersed sets. The high-dispersion branch states emptiness, leaving identification of the supremum height to earlier Lean evidence. |
| `score_coefficient_sign_reversal` | Inventory | Refutes the cited coefficient implication. It contributes no positive result about the maximizing set. |
| Hypergeometric `held_draw_comparison`, `held_mark_comparison` | Full uniqueness in held k and held m, respectively | Both strict-improvement and face-height branches identify the whole set. The strict test uses a prefix witness or a positive leading coefficient on an eligible residue. The face-height branch keeps prefix equalities and compatible identically equal affine rays. Constants and the exact binary example are included. |
| `all_free_comparison` | Full criterion, partial uniqueness | Gives both directions of the dispersion-split attainment test, all finite co-winners including face equality, the constant sets and both binary rays. The computable procedure specified by uniqueness requires an effective all-free cutoff and explicit slice assembly. |
| `poisson_grid` | Partial criterion and uniqueness | Exactly the grid argmax strictly above Poisson in the positive-mean, at-or-above-dispersion branch. The grid bound is existential. |
| `fixed_design_slice_height` | Partial criterion | Gives the face or finite-prefix height for one slice. The disjuncts assume the global slice comparison to the face. Neither a finite strict-witness test nor the slice maximizing set is stated here. |
| `bounded_design_loses_to_poisson`, `poisson_corner_cutoff`, `zero_mass_log_upper`, `log_likelihood_upper` | Inventory | Eventual strict exclusions and expansion bounds used in the comparison. The expansion assumes the small sum of design fractions. None individually supplies an attainment test. |

The Tukey lambda witnesses specify the actual sample extrema and force
(2delta) to equal the least positive spacing. With (W) the sample
range, (k=n/2) and (B) the largest half-atom height, the lower scale
cutoff is (min{W/(8e^{8n}),,delta^3 B^{1/k}/8}), the upper cutoff
is (S=B^{-1/n}), and the location interval extends the two sample extrema
by (sqrt{2S/B^{1/n}}). The shape interval is ([-1,1]). These are the
written cutoffs, with strict exclusion even on the nuisance boundaries.
The existential quantifiers select sample indices and a threshold-height
box maximizer. They leave no freedom to choose a different box. An empty
box has no such maximizer. [Lean criterion](../../lean/UnivariateML/Family/MC2TukeyLambda.lean#L835) · [Written cutoffs](2026-11-25-tl-math-report.md#compact-comparison-and-examples)

In generalized beta the likelihood call fixes (b,p) and frees (q)
and the power. The theorem assumes (p>0) and derives positivity of (b)
from interior observations. It constructs the optimizing shape function
and proves the profile property, including attainment. In triangular the
conditional chart hypotheses in the intermediate declarations are
discharged in the joined result for the stated fixed-count strata. The
almost-everywhere quantifier is over the ordered levels. [Generalized beta](../../lean/UnivariateML/Family/MC2GeneralizedBeta.lean#L510) · [Triangular](../../lean/UnivariateML/Family/MC2Triangular.lean#L976)

## Hypergeometric procedure and the remaining cutoff scope

For a held design count, the public statements existentially quantify
the cutoff and the polynomial table. The proof obtains the strict-test
table from the rational affine-tail construction, which links the sign
and zero polynomial to the actual likelihood on eligible rays. The
strict-witness branch then has a finite population cutoff, and at face
height the theorem takes the union of finite equalities and eligible
zero-polynomial rays. The offset band with denominator (hk) covers the
required offsets and may inspect more of them than the reduced written
band. Swapping the two design counts preserves the likelihood and
compatibility. The wider band and existential presentation support the
held claims as worded, which ask for the entire maximizing set in some
finite prefix or on the stated equal rays. [Held comparison](../../lean/UnivariateML/Family/MC2HyperHeld.lean#L121) · [Rational table](../../lean/UnivariateML/Family/Base7bHyperResidue.lean#L291)

For underdispersion the joined all-free statement excludes the entire
large-design region uniformly in population. It compares the best
binomial face with the suprema of the remaining finitely many design
slices and takes every compatible point at the resulting height. This
includes finite points and whole rays when they equal the face. At or
above Poisson dispersion, it gives the finite population grid,
excludes finite Poisson equality and proves attainment iff a grid
point strictly beats the face. Those are the criterion branches.
The conclusion expresses the underdispersed heights as slice suprema
and does not return a list of residue winners. The all-free cutoffs are
proved by existence arguments, including subsequence exclusion in the
Poisson branch. The remaining Lean obligation for the computability
wording is to derive bounds from the input histogram, then explicitly
assemble the grid and rational slice outputs at the winning height. The
written proof describes effective rate, corner and fixed-design bounds.
This is a gap in Lean coverage of the procedure. [Joined theorem](../../lean/UnivariateML/Family/MC2HyperGrid.lean#L363) · [Written procedure](2026-11-27-uniq-discrete-math-report.md#hyper-held-all-free)

## Binomial source verdicts

- **Coefficient discrepancy confirmed.** Wang’s equation (5.3.10) uses
  the same coefficient as Lean for orders 20 and 21. Exact rational
  recomputation at ((4,4,4,1)) gives mean (13/4), variance (27/16),
  (C_{20}>0) and (C_{21}<0). The failed implication is the propagation
  of coefficient signs. The example leaves profile unimodality undecided.
  [Wang, §5.3, Example 5.3.1](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline) · [Lean example](../../lean/UnivariateML/Family/MC2Binomial.lean#L116)
- **Open — neighbor rule and adjacent cardinality.** The existing neighbor
  theorem assumes strict middle on all feasible triples. Global
  maximization implies the two local inequalities directly. The reverse
  direction and exclusion of separated co-winners need the missing
  shape result or another argument. The integrated signed difference in
  Wang’s transform proof also has at least two changes of sign on the
  very same sample. Evaluating it at (1,3/2,3) gives
  (-1/8,3/8,-9/8), respectively. This rules out using
  variation diminution with a one-change bound on that function.
  The finite scan needs neither sign argument. The proposed proof row
  replaces the neighbor and cardinality assertions with that exact
  maximizing-set computation. [Conditional neighbor result](../../lean/UnivariateML/Family/Base7bBinomial.lean#L121) · [Finite scan](../../lean/UnivariateML/Family/MC2Binomial.lean#L53) · [Wang, §5.3](https://etd.ohiolink.edu/acprod/odb_etd/ws/send_file/send?accession=bgsu1668680593636083&disposition=inline)
- **Open in Lean — prime-power exclusion.** The written argument concerns
  adjacent likelihood equality and survives the profile-shape gap. For
  reduced mean (a/b), set (u=bN-a) and (v=b(N+1)-a). The adjacent
  identity forces (v) to have the prime support of (N+1) and (u,b)
  to be coprime and supported on primes of (N). With (N) a prime power,
  the integer-mean exclusion gives (b>1), hence (u=1).
  The valuation bounds give (bge N^N/(N+1)) and (ble N^N).
  At (N=2) integrality gives (bge2), and at (N=3) the base-three
  valuation gives (bge9). For (Nge4) the lower bound exceeds
  (Nlog_2(N+1)). In each case the forced exponents give
  (v=(N+1)^N>b+1), contradicting (v=u+b). Size one is separate:
  the forced successor exponent gives (v=2), incompatible with
  (b>1) and (v/b>1). Lean covers the adjacent identity and integer
  mean case. The bridge to the general prime valuations and the forced
  exponent argument remains to be formalized. Existence of an adjacent
  equality at a composite lower size with at least two distinct prime
  factors remains open. Even a feasible valuation example would still
  need comparison against all other sizes to establish a global tie.
  [Valuation identity](2026-11-25-binom-ties-math-report.md#which-adjacent-sizes-can-tie) · [Written exclusion](2026-11-27-uniq-discrete-math-report.md#binom-held-all-free) · [Lean profile theorem](../../lean/UnivariateML/Family/D6Binomial.lean#L300)

The pure binomial subproblem in the written hypergeometric comparison
also cites the neighboring-size rule. Its required output is only the
best binomial height, which the exact finite scan supplies. The
underdispersed beta-binomial proof can likewise compare its binomial
suffix using the scan, including the first size in that suffix when
choosing the strict witness or enlarging the cutoff. The current claim
wording for those families does not require binomial unimodality. The
binomial fitter’s first-crossing certificate remains a separate source
issue recorded on the roadmap. I found no earlier Lean grade requiring
a change in the overlapping rows checked here. [Binomial gap roadmap](../../roadmap/2026-11-29-binom-unimodality-gap.md) · [Discrete comparisons](2026-11-27-uniq-discrete-math-report.md)

## Coverage counts

| Claim group | Lean before → after | Written without full Lean before → after | Unproved before → after |
| --- | ---: | ---: | ---: |
| Criterion | 514 → 516 | 6 → 4 | 0 → 0 |
| Failure | 517 → 517 | 3 → 3 | 0 → 0 |
| Uniqueness | 425 → 429 | 95 → 91 | 0 → 0 |
| Scoped cases | 15 → 15 | 3 → 3 | 0 → 0 |
| Paths | 226 → 226 | 103 → 103 | 105 → 105 |
| Limit detectors | 152 → 152 | 201 → 201 | 81 → 81 |
| **All 2,446 claims** | **1,849 → 1,855** | **411 → 405** | **186 → 186** |

Across 520 regimes, all three questions proved exactly stays at
376 → 376. Criterion proved with uniqueness open or one-sided stays at
144 → 144. Criterion and cardinality proved with failure classification
open stays at 0 → 0, and open criterion stays at 0 → 0. These are the
generator’s groups, which count written evidence and require an exact
or iff direction for all three questions. No claim lost status, so no
exception entry was needed.

## Verification

On the workstation, two consecutive `existence_atlas.py --overview`
runs gave identical hashes for the base and modifier CSVs and overviews.
`existence_atlas.py --check` and `git diff --check` passed. The link
checker exits 1 on 19 pre-existing diagnostics that it labels new
relative to its historical baseline. One is the known beta-prime
false positive and 18 come from four Markdown files under the existing
`2026-11-28-trunc-est4-math-data` directory. All five source files
match the starting revision byte for byte. The Batteries diagnostic
did not occur in this worktree. No builds were called for in this review.
