# TASK-643 — skew-normal symmetry likelihood ratio in Lean

2026-12-02 · branch `codex/asymp-snlr`

## Result

**Completed.** At every normal truth with positive scale, the full centred
skew-normal fit against the symmetry plane (both nuisance coordinates free)
satisfies both requested conclusions, without a centred Hessian assumption:

\[
2(\ell_n(\hat\theta)-\ell_n(\hat\theta_0))
=6 Z_{n,3}^2+o_P(1)
\quad\Longrightarrow\quad \chi^2_1,
\qquad
Z_{n,3}=\frac{1}{\sqrt n}\sum_{i=1}^n\frac{H_3(Y_i)}6.
\]

The limit law is also stated explicitly as the pushforward of a standard
normal by squaring. Here \(Y_i=(X_i-\xi)/\omega\), \(\omega>0\), and
\(H_3(y)=y^3-3y\).

The statements quantify over two measurable `EstimatorSequence`s satisfying
the existing `MaximizesInProbability` interface: membership in the relevant
domain and exact maximization occur with probability tending to one.
Neither uniqueness nor a measurable finite-sample existence theorem is
assumed beyond those hypotheses.

## Files and proof route

- `dev/lean/Asymptotics/Chaining/ShellWilks.lean`:
  `ShellLocalLikelihood.optimized_error` is a generic constrained optimized
  contrast theorem. It accepts a consistent maximizing sequence on a
  constraint, a quadratic trial with a distributional limit, feasibility
  of the trial whenever it belongs to the ambient domain, and a quadratic
  growth inequality on the constraint. No concavity of the actual sample
  criterion is required.
- `dev/lean/Asymptotics/Singular/SkewNormalLR.lean`:
  defines the actual null domain, proves consistency for its fit, computes
  the quadratic optimizers, applies the generic theorem to both fits,
  subtracts their optimized values, proves the score-square limit and
  transports the result to arbitrary normal truth.

The generic proof follows the relative shell approach of TASK-638 rather
than constructing a separate bounded-ball uniform LAN interface. In
particular it reuses `ShellLocalLikelihood.peeling`,
`ShellLocalLikelihood.relative_expansion`,
`exists_quadratic_lower_bound` and `shell_quadratic_comparison`.
On high-probability events the trial is bounded by a deterministic \(R\),
the actual fit lies near the truth by consistency, and the relative
expansion applies simultaneously to both. Quadratic comparison gives
\(\|a-b\|<1\), so \(\|a\|\le R+1\) for the rescaled estimator \(a\).
This is the root-n localization step for either fit. The relative errors
are then bounded by \(\varepsilon(1+(R+1)^2)\). Since the trial minimizes
the quadratic and the fit minimizes the negative log-likelihood, the
optimized contrast error is sandwiched between the negative error at the
fit and the positive error at the trial. Letting the tolerance go to zero
proves convergence in measure of the optimized error. This uses the same
stronger expansion that implies bounded-ball LAN and does not need a
standalone tightness lemma as an input.

The restricted consistency proof uses the already-proved competitive
confinement and compact Wald separation of the full family: any successful
null fit beats the truth (which belongs to the null), hence is competitive
in the full family. The null is exactly `centeredDomain ∩ {p | p 2 = 0}`.

At standardized truth write \(z=Z_n\). The exact quadratic trials are
\((z_0,z_1/2,6z_2)\) and \((z_0,z_1/2,0)\). Completing the square proves
quadratic growth on the respective spaces using the previously verified
diagonal information \(\operatorname{diag}(1,2,1/6)\).
Both trial feasibility and growth are proved, not assumed in the family
endpoint. The negative optimized quadratic values differ by \(3z_2^2\),
so twice the likelihood difference is \(6z_2^2+o_P(1)\).

The score CLT is obtained by applying the information operator to
`scoreMoments.inverse_information_clt`. The third coordinate of the
inverse-information Gaussian has variance six; dividing it by
\(\sqrt6\) gives a standard normal. Continuous mapping under squaring
and `chiSquareLaw_one` identify the score-square law. The final LR limit
uses `limit_of_sub_tendstoInMeasure`; measurability of the actual fitted
likelihood is proved on the ambient space, including failed-fit outputs.

Affine transport reuses `normalizeSample`, `normalizeParam_continuous`,
`affineParam_normalizeParam`, `affineParam_mem` and
`normalized_sampleLog`. Both the full and null fit retain the maximizing
property after normalization, and the likelihood changes by the same
additive term \(-n\log\omega\) for valid fits. For unsuccessful fits
the possible discrepancy is handled by adding the two failure
probabilities, which tend to zero. The local normalization estimator
definition is duplicated because the previous module's `normalizeEstimate`
body is not exposed across module boundaries; no existing file was edited
to expose it.

The Hessian-based `LocalWilks.lean` is not used: the shell route avoids
the non-existent centred Hessian. `Wilks.lean` supplies
`chiSquareLaw_one`; its convex likelihood comparison is not invoked.

## Public statements

All family declarations are in `Asymptotics.Singular.SkewNormal`.

| Declaration | Conclusion |
|---|---|
| `null_truth_mem` | Standardized normal truth belongs to the actual null domain. |
| `null_consistent` | Every measurable successful null maximizing sequence is consistent. |
| `lrTrial_growth` | Exact quadratic gap identity for full or restricted trial. |
| `score_limit` | CLT for the normalized vector score. |
| `optimized_error_standard` | Optimized contrast equals its quadratic minimum up to an error converging to zero in measure, for either model. |
| `lr_equivalence_standard` | Standardized LR minus six times the squared third normalized score converges to zero in measure. |
| `lr_measurable` | Fitted LR is a.e. measurable, even for ambient estimates. |
| `score_square_limit` | Squared normalized skew score times six converges to chi-square(1). |
| `lr_limit_standard` | Standardized symmetry LR tends to chi-square(1). |
| `normalizedScore_hermite` | The third score sum is exactly the normalized Hermite sum. |
| `lr_equivalence_affine` | Requested score equivalence at every positive normal scale and real location. |
| `lr_limit_affine` | LR tends to chi-square(1) at every normal truth. |
| `lr_limit_normal_square` | The same conclusion expressed as the square of a standard normal. |

The generic theorem is in `Asymptotics.Chaining`. It supplies the
optimized error directly; the root-n bound is internal to its proof rather
than exported as a separate theorem.

## Open items

No unfinished target, placeholder, assumed score moment, or assumed
remainder bound in the new files. No `sorry`, `admit`, `axiom` or
`native_decide`.

As in the preceding TASK-638 report, the existing maximizing-sequence
interface does not cover approximate maximization with an \(o_P(1)\)
summed objective deficit, nor separately establish existence of a
measurable selector and eventual attainment. These are outside the
interface used here, not additional hypotheses hidden in the LR proof.
No standalone bounded-ball uniform expansion or separate tightness
statement is exported: the stronger relative expansion and localization
are used directly.

## Validation

All checks ran from `dev/lean/` using one Lean process at a time,
under the requested CPU-slot wrapper, nice level and
`LEAN_NUM_THREADS=1`. Module checks were measured with
`/usr/bin/time -f '%e s %M KB'`.

| Module | Last successful direct check | Peak RSS on that check |
|---|---:|---:|
| `Chaining/ShellWilks.lean` | 3.41 s | 1,716,760 KB |
| `Singular/SkewNormalLR.lean` | 2.09 s | 1,771,524 KB |

The generic module was the slowest successful direct check; the family
module used the most memory. Across iterations the largest measured
direct-check RSS was 1,775,304 KB (an intermediate family check).
The final aggregate build with both temporary imports succeeded:
`Build completed successfully (8450 jobs).` It took 5.51 s, peak
RSS 1,577,048 KB (as measured for the build command).
The ordinary existing and new style warnings were nonfatal.

The temporary imports were removed and
`git diff --exit-code dev/lean/Asymptotics.lean` exited zero.
No existing file is changed. No commit, board edit, push, other build
system or Mathlib rebuild was performed.
