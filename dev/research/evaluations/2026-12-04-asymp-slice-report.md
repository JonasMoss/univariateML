# TASK-660 — regular held-coordinate slices

2026-12-04 · `codex/asymp-slice` · working-copy report (no commit)

## Result

The coordinate-slice restriction is proved in two forms: explicit uniform
exclusion followed by compact separation, and a compact Wald
compactification. The local argument works both with the all-free
`WaldLocalLikelihood` witness (projecting its actual Gaussian score CLT)
and with factored `LocalLikelihood` and `ScoreMoments` witnesses.
There is also an affine restriction of the regular concave route, needed
for the location-scale and log-location-scale families.

All eleven requested held regular interior rows have separate family-level
theorems, with physical free-coordinate information. The individual
Lean checks passed; the aggregate build is recorded below.

## Generic theorem (copied statement)

Namespace `Asymptotics.Held`. Here `E = EuclideanSpace ℝ (Fin d)`,
`F = EuclideanSpace ℝ (Fin k)`, and `op = Matrix.toEuclideanCLM (𝕜 := ℝ)`.
The section variables are `{d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω]
[MeasurableSpace X] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}`.

```lean
theorem coordinate_mle_limit_waldLocal_confined {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Set E}
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L p.truth) (p.domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L p.truth)
      (K ∩ {z | ε ≤ dist z p.truth}) δ)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e)
```

The compact-Wald version is:

```lean
theorem coordinate_mle_limit_waldLocal_wald {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Type*} [TopologicalSpace K] [CompactSpace K] {embed : E → K}
    (he : IsEmbedding embed) (hw : WaldCondition ν embed p.truth L)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e)
```

`Efficient P m.estimate t I` is the repository definition: positive
definiteness of `I` and convergence in distribution of
`rootNError m.estimate t` to `multivariateGaussian 0 I⁻¹`.
The displayed individual Gaussian covariance is the inverse of the
principal information submatrix, **not** the corresponding submatrix
of the inverse all-free information.

### Proof components

| Module | Main declarations / evidence |
|---|---|
| `Held/Consistency.lean` | `excludes_preimage`, `consistent_of_excludes`, `wald_restrict`, `blockWald_restrict` |
| `Held/Affine.lean` | `chart`, `point`, `information`, `information_posDef`, `scoreMoments_restrict`, `score_clt_restrict`, `local_restrict`, `mean_hessian_restrict`, `concave_restrict` |
| `Held/Coordinates.lean` | Scalar Euclidean coordinate and affine line; scalar coordinate inclusion and information identities |
| `Held/CoordinateGeneral.lean` | Arbitrary finite coordinate embedding, isometry, free/held chart identities, adjoint projection, principal submatrix identification, `coordinate_mle_limit_confined` and `coordinate_mle_limit_wald` |
| `Held/Limit.lean` | Gaussian limits with factored local and score-moment witnesses; assembled confinement and Wald versions |
| `Held/ProjectionCLT.lean` | `map_scoreLimitGaussian`, `project_score_limit`, `mle_limit_of_waldLocal` and the two coordinate-slice theorems above |
| `Held/LocScale.lean` | `locScale_source_limit`, `locScale_mle_limit`, `locScaleFreeInformation_eq` |
| `Held/LogLocScale.lean` | `shapeScale_mle_limit`, `shapeScaleFreeInformation_eq` |

The exclusion event is pulled back unchanged: a uniform bound holding
for every all-free competitor holds for every competitor in the slice,
which still contains the true parameter. The original positive margin is
preserved. The coordinate inclusion is an isometry, so the same separation
radii apply. The two exclusions give consistency by the existing
`consistent_of_positive_excludes` assembly. No topological property of
the ambient compact set is required after uniform separation is supplied;
a closed coordinate slice also intersects a compact confining set in a
compact set. For an ordinary Wald condition, each separating neighborhood
and its envelope are inherited unchanged; the new compactification map
is the composition with the slice chart. Block Wald envelopes inherit
their a.e. uniform bound in exactly the same way.

Write the chart as \(\theta_0 + A(z-z_0)\), with \(A\) the zero-filling linear
isometry into the all-free space. The free gradient is \(A^*g\) and the
Hessian is \(A^*HA\), proved by the Fréchet chain rule. Compression is a
continuous linear map of Hessians, so measurable Hessians, continuity,
integrable domination and integration of the expected Hessian all
restrict. Its norm times the original envelope gives a valid envelope.
`includeCoordinates_adjoint_apply` identifies the adjoint with free
coordinate projection, and `includeCoordinates_information` identifies
\(A^*JA\) with the principal submatrix.

The information is positive definite by injectivity of \(A\) and strict
positivity of the original information quadratic form. The score-moment
form follows by substituting direction \(Av\) in the all-free moment
identities. In the direct Wald-local form the continuous map on the full
inverse-information score is
\[
T=(A^*JA)^{-1} A^* J.
\]
Its input is the full limit with covariance \(J^{-1}\), so its pushforward
covariance is exactly \(T J^{-1} T^*=(A^*JA)^{-1}\). This is proved using
Gaussian mean and covariance characterization, not an assumption about
the held CLT. The local theorem is applied anew to the held likelihood
and held estimator; the full maximizer's consistency field is not used.

## Family instances and routes

Each theorem below quantifies over any measurable free-coordinate
estimator sequence maximizing the indicated held likelihood with
probability tending to one. Its conclusion is consistency and efficiency
with the principal physical-coordinate information. Existence of a
measurable selector is not an additional result claimed here.

| Family | Theorem | Route |
|---|---|---|
| cauchy | `Asymptotics.CauchyLocScale.Held.mle_limit_scale` (also `mle_limit` in the affine chart) | Restrict existing `blockWald`; local derivatives, expected Hessian and score identities; slice theorem |
| gumbel | `Asymptotics.Gumbel.Held.mle_limit` | Regular concave restriction in inverse-scale coordinates, scalar delta method |
| logis | `Asymptotics.Logistic.Held.mle_limit` | Same concave restriction using public logistic score/remainder moments |
| invweibull | `Asymptotics.LogLocScale.InvWeibull.Held.mle_limit` | Inverse observation map, Gumbel affine source restriction, scalar physical-coordinate delta method |
| llogis | `Asymptotics.LogLocScale.LogLogistic.Held.mle_limit` | Inverse observation map, logistic affine source restriction, scalar physical-coordinate delta method |
| weibull | `Asymptotics.LogLocScale.Weibull.Held.mle_limit` | Reflected inverse observation map, Gumbel affine source restriction, scalar physical-coordinate delta method |

Cauchy already exposes block Wald separation and its public score
variance. Its original interior-point constructor and Hessian operator
are not exposed for reduction in other modules. Under the new-files-only
rule the local witness, its supporting derivative and envelope
lemmas, and the private score moment proofs are reconstructed in the
new family module from the existing public formulas. No new
family-specific confinement or escape hypothesis is introduced.

For Gumbel and logistic, all-free efficiency alone is not a usable
confinement witness. Instead, put the source parameters
\(a=1/\sigma, b=\mu/\sigma\). Holding the location gives the affine
line \(b=\mu a\); holding the scale gives the affine line with fixed
\(a\). Concavity and the local quadratic expansion restrict to this
line, and the Hjort–Pollard route directly establishes the
slice estimator's consistency. The scalar change of coordinates
then reports \(\sigma=1/a\) or \(\mu=b/a\).
The inverse-scale Gumbel moment witnesses were private in the all-free
module, so the new Gumbel module reuses its public weighted integrability
lemma and reconstructs the same witnesses. Logistic provides both
witnesses publicly.

For the positive families the existing `LogLocScale` observation map
removes the data Jacobian, which is a parameter-independent addition to
the summed log likelihood. Holding physical shape fixes latent scale;
holding physical scale fixes latent location. The scalar changes back to
physical shape and scale are reciprocal and exponentiation (with
reflection as appropriate). `shapeScale_mle_limit` handles arbitrary
measurable estimators even outside the positive domain on failure events:
the back-transformed and original estimates agree on the successful
maximization event, and the difference of their root-N errors converges
to zero in probability. Explicit matrix identities identify both stages
of scalar information transport with the relevant principal information
submatrix of the already-defined physical-coordinate family.

## Coverage rows

The CSV `regime` column lists **held** coordinates. All are `interior`,
`regular` and previously status `none`. The coordinator can mark them
Lean as follows; the coverage table has not been edited.

| family | regime | point | free | theorem case |
|---|---|---|---|---|
| cauchy | location | interior | scale | `mle_limit_scale` |
| gumbel | mu | interior | sigma | Gumbel `mle_limit true` |
| gumbel | sigma | interior | mu | Gumbel `mle_limit false` |
| invweibull | scale | interior | shape | InvWeibull `mle_limit true` |
| invweibull | shape | interior | scale | InvWeibull `mle_limit false` |
| llogis | scale | interior | shape | LogLogistic `mle_limit true` |
| llogis | shape | interior | scale | LogLogistic `mle_limit false` |
| logis | location | interior | scale | Logistic `mle_limit true` |
| logis | scale | interior | location | Logistic `mle_limit false` |
| weibull | scale | interior | shape | Weibull `mle_limit true` |
| weibull | shape | interior | scale | Weibull `mle_limit false` |

The existing Cauchy `scale`-held row was already Lean; it is not counted.

## Recipe for subsequent family jobs

Expose the following named public witnesses, with reducible chart/formula
definitions marked `@[expose]` when their implementation must be used
across modules:

1. An `InteriorPoint` with explicit domain and truth, observation law,
   log likelihood, gradient, Hessian, and positive definite information
   matrix in reported coordinates.
2. Uniform exclusion of `domain \ K` at a positive margin and uniform
   separation of `K ∩ {z | ε ≤ dist z truth}` at a positive margin for
   each positive ε. Alternatively expose a `WaldCondition` with its
   compactification embedding or a `BlockWaldCondition` with its
   neighborhood map and continuity. Do not state only consistency of
   all-free global argmaxes: that statement says nothing directly about
   near-competitive values on a restricted domain.
3. A `LocalLikelihood`, the expected-Hessian identity, and
   `ScoreMoments` or a canonical-Gaussian `WaldLocalLikelihood`
   (with the continuous information equivalence identified with the
   matrix). Then the coordinate theorem is the family slice proof with
   no new escape, separation, Hessian envelope or CLT work. For a
   location-scale or other reparametrized concave source, expose the
   `RegularConcaveLikelihood` witness, not just the final all-free
   limit, and identify the held chart in the source.

Exceptions: an all-free non-identifiable or unbounded model does not
supply the hypotheses just because its slice happens to be regular.
Prove the slice's identifiability, confinement and local information on
its own (or prove concavity after a suitable transformation). If held
values put truth on a face or remove the support-changing direction, the
interior or local derivative assumptions may fail; a different
support/face theorem or a direct slice proof is necessary. The same
warning applies to singular information, cusp points, non-closed
restrictions and constraints with noninterior truth. A well-behaved
coordinate slice of an interior regular all-free model is the case
covered here.

## Lean checks

All checks were run under the shared CPU reservation, `nice -n 10`,
`LEAN_NUM_THREADS=1`, with a 1,200-second timeout on individual commands.
Dependencies were emitted as oleans during iteration to permit each
new module to be checked in import order. The figures below are the
last successful direct Lean check for each module (GNU time, max RSS
in KiB); timings depend on the concurrent workstation load.

| Module | Wall clock | Peak RSS (KiB) | Exit status |
|---|---:|---:|---:|
| `Held/Consistency.lean` | 0:05.23 | 1,671,248 | 0 |
| `Held/Affine.lean` | 0:22.63 | 1,772,372 | 0 |
| `Held/Coordinates.lean` | 0:10.14 | 1,692,948 | 0 |
| `Held/CoordinateGeneral.lean` | 0:05.99 | 1,708,228 | 0 |
| `Held/Limit.lean` | 0:11.28 | 1,699,300 | 0 |
| `Held/ProjectionCLT.lean` | 0:05.70 | 1,753,348 | 0 |
| `Held/LocScale.lean` | 0:08.42 | 1,749,512 | 0 |
| `Held/LogLocScale.lean` | 0:04.95 | 1,743,256 | 0 |
| `Families/CauchyHeld.lean` | 0:05.86 | 1,858,168 | 0 |
| `Families/GumbelHeld.lean` | 0:10.87 | 1,793,724 | 0 |
| `Families/LogisticHeld.lean` | 0:03.48 | 1,666,620 | 0 |
| `Families/WeibullHeld.lean` | 0:02.44 | 1,670,884 | 0 |
| `Families/InvWeibullHeld.lean` | 0:02.16 | 1,671,024 | 0 |
| `Families/LogLogisticHeld.lean` | 0:02.20 | 1,671,980 | 0 |

No added `sorry`, `admit`, `axiom` or `native_decide`.
The no-existing-file-change rule required reconstructing inaccessible
private witnesses; all are discharged in the family modules.

### Aggregate build

**PASS** — `lake build Asymptotics` completed successfully (8,822 jobs),
with all fourteen new modules temporarily publicly imported in
`dev/lean/Asymptotics.lean`. Wall clock 1:03.26; peak RSS 1,659,744 KiB
(GNU time, maximum child-process RSS); exit status 0. The build emitted
style/linter warnings, not theorem errors. The first aggregate attempt
during iteration was interrupted after building initially missing
confinement dependencies; a later aggregate attempt put imports after
the root's final section and was corrected before the successful run.
No Mathlib rebuild or dependency update was performed.

The temporary imports were removed, and
`git diff --exit-code -- dev/lean/Asymptotics.lean` returned 0.
All tracked files are unchanged, and the only working-copy additions
are the scoped Lean modules and this report. No commits or board edits.

**Unfinished hypotheses / targets:** none for the eleven specified rows.
The generic theorem's explicit confinement/separation (or Wald),
local data, information, Gaussian limit and measurable-maximizer
hypotheses are the mathematical premises of the theorem, not
unproved family-specific obligations. All family-level theorems
discharge their regularity and consistency hypotheses using the
routes described above.

