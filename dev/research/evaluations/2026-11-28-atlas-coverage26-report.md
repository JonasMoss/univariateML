# Independent Lean coverage review of lean-joins6

TASK-551 · 2026-11-28

The 41 map rows cite 39 distinct declarations and address 45 claim keys. I graded 44 keys full and one partial across 40 full rows and one partial row. Every mapped line points to its declaration. The joins address all 41 distinct audit4 regrade keys and the four SGED failure keys from coverage20. Rayleigh closes the mathematical part of its regrade. The fitter-rejection clause remains open in Lean. [Reviewed fragment](../existence-atlas/lean-map.d/lean-joins6.csv) · [Author’s report](2026-11-28-lean-joins6-report.md) · [Audit4 regrades](2026-11-28-atlas-audit4-data/regrades.csv) · [Coverage20](2026-11-28-atlas-coverage20-report.md)

I used the atlas and proof inventory as worded in this worktree. Each criterion iff must cover both directions for existence of a maximizer. Each failure statement must cover the independent cases and any specified escape path. Each cardinality statement must cover the entire maximizing set on the claim’s scope. I allowed elementary consequences and changes of coordinates. No fragment row targets an indexed path or detector. [Audit1 method](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged) · [Atlas](../existence-atlas/atlas.csv) · [Proof inventory](../existence-atlas/proofs.csv)

## Audit4 gaps

| Family and held coefficients | Question and grade | What closes the gap |
| --- | --- | --- |
| Yule–Simon and zeta, all free | Criterion, full | Each iff gives existence with a count above one and excludes every finite maximum on all ones. The zeta domain is the untruncated domain. |
| Uniform, all free | Criterion and uniqueness, full | The pointwise iff excludes every candidate at zero range and identifies the whole maximizing set as the singleton of sample extremes at positive range. |
| Uniform, all free | Failure, full | Intervals from the common value to that value plus positive width give divergence as width tends to zero. |
| Uniform, min or max | Criterion, full | Each positive-likelihood iff covers the compatible positive-width branch and excludes positive-likelihood attainment at compatible zero fitted width and at incompatible bounds. The accompanying zero-likelihood clause covers every feasible interval at an incompatible bound. |
| Pareto and power, all free | Criterion, full | The two endpoint orientations both give an existence iff on positive samples, including exclusion on constants. |
| Pareto, b, and power, alpha | Criterion, full | The oriented iff includes attainment with an observation strictly away from the compatible held endpoint and nonattainment when every observation equals it. Compatibility is part of both atlas claims. |
| Pareto, a | Uniqueness, full | Membership in the maximizing set is exactly equality to the pair consisting of the sample minimum and the fixed shape. |
| Pareto, b | Failure, full | At the common endpoint the held-endpoint likelihood diverges along increasing shape. |
| Logistic, all free | Criterion and failure, full | The criterion excludes all finite winners on constants and gives one on nonconstants. The separate failure declaration specifies the common location and positive shrinking scale. |
| Negative binomial, all free | Criterion and uniqueness, full | The positive-mean branch gives actual attainment and uniqueness iff variance exceeds mean. The all-zero branch attains and the whole maximizing set within the declared domain consists of the two point-mass faces. |
| Normal, all free and mean held | Criterion and failure, full | The two iffs exclude all maximizers on the constant or zero-residual branch, respectively. Separate limits give positive shrinking-scale divergence at the common or held mean. |
| Logit-normal, all free | Criterion and failure, full | The iff excludes any winner on constant interior data. The failure statement specifies shrinking scale at the common logit. |
| Logit-normal, mu | Criterion, full | Existence is equivalent to at least one logit differing from the held location, including the exclusion when all logits coincide with it. |
| Paralogistic, shape or scale | Failure, full | Each declaration proves log likelihood tends to minus infinity at both ends of the remaining positive parameter domain. |
| Nakagami, all free and scale held | Criterion, full | The joint iff covers constants and nonconstants. The held-scale iff covers both the case where all squares equal the held second moment and the case where at least one differs. |
| Pareto III, min and min+scale | Criterion, full | The joint iff distinguishes constant and nonconstant positive excesses. The held-scale iff distinguishes all excesses equal to the held scale from at least one different excess. Both concern existence of any maximizer. |
| Nonstandard beta, max+min | Criterion, full | The iff gives existence on nonconstant strictly interior samples and excludes every finite maximizer on constant interior samples. |
| Weibull, all free and scale held | Criterion, full | The joint iff handles constants. The held-scale iff handles equality of every observation to the held scale. Each includes the positive attainment branch. |
| Transformed gamma, shape1 and shape2 | Criterion, full | Each fixed-shape parametrization gives attainment on nonconstant positive data and excludes finite attainment on constants. |
| Rayleigh, all free | Failure, partial | The statement gives zero likelihood and maximality at every positive scale. The C++ rejection behavior is outside the statement. |
| Location-scale Student, df+mu, and standardized Student, mean+nu | Criterion and failure, full | Each iff covers positive exponent and excludes attainment otherwise, including all observations tied at the held location. The zero exponent yields a finite supremum strictly above every finite value. The negative exponent gives divergence in the corresponding scale coordinate. |
| Triangular, a+b | Uniqueness, full | For compatible data, both occupied endpoints give a tie across the whole mode interval. Otherwise the maximizing set is exactly the positive-likelihood observation knots with largest likelihood among all knots. |

The Pareto III threshold-held criterion and standardized Student held-mean-and-df failure already had full coverage. The earlier Pareto III declaration has the same existence iff. The earlier Student failure declarations give the collapse branches, with positive rescaling transferring the ordinary-scale result to sd. I found no grading error in these overlapping rows. [Earlier Pareto III criterion](../../lean/UnivariateML/Family/J3Criteria.lean#L102) · [Earlier Student collapse](../../lean/UnivariateML/Family/StudentFaces.lean#L205) · [Student sd formulation](../../lean/UnivariateML/Family/Student2HeldDf.lean#L49)

## SGED failure claims

| Held coefficients | Grade | Joined statement and claim scope |
| --- | --- | --- |
| Mean | Full | The zero-residual branch gives unbounded collapse. The other branch states the finite supremum under nonattainment and places every maximizing cluster point on a face at that height. The held-mean condition centers the uniform, and the half envelope has zero join-contact penalty. The even and odd subsequences realize two specified tied winning points. |
| Mean and sd | Full | The domain retains both moments and the face formula gives either the centered fixed-width uniform with its contact-count penalty or the finite-shape half envelope with zero joint contact penalty. Under nonattainment the cluster classification and supremum are joined to tied-face interleaving. |
| Sd | Full | The statement chooses actual sample extremes. It puts half winners at the corresponding extreme and uniform winners at exact width contact with the favorable skew. The log-height penalty is the smaller extreme count times \(e^{-\gamma}\). Both constant-sample half-Laplace peaks realize the height \(\sigma^{-n}\) along one sequence and no finite fit attains. For general samples the eligible tied boundary points are realized along one sequence. |
| All free | Full | The result gives constant collapse and, on nonconstants under nonattainment, winning cluster points of the joint envelope. A positive winning uniform covers the sample and its height is inverse width to the sample size, so reducing any excess width to the range raises the height. The two-level substatement gives strict finite loss and selects uniform above smaller mass \(1/e\) and the more frequent endpoint’s half-Laplace below it. The interleaving clause covers two tied winning points. |

[J6 SGED declarations](../../lean/UnivariateML/Family/J6SGED.lean) · [Free-width face](../../lean/UnivariateML/Family/SG4FreeWidth.lean#L31) · [Held-moments face](../../lean/UnivariateML/Family/SG4HeldMoments.lean#L484) · [Held-sd uniform height](../../lean/UnivariateML/Family/SG4HeldSd.lean#L26)

## Statement limits

- The four SGED docstrings can be read as asserting that two distinct winning faces exist. The general interleaving clauses take the two points, their winning heights and a proof that the height is the finite-domain supremum as premises. Held sd adds eligibility for any uniform point, since `faceBound` assigns a common benchmark across the uniform stratum. These premises match the conditional tied-face claims. The constant-data held-sd substatement constructs its two specific winners unconditionally on that branch.
- The SGED cluster clauses classify convergent maximizing subsequences. They give no numerical method for deciding nonattainment, strict improvement, or exact finite/face equality. The all-free mass comparison concerns exactly two support points. The multilevel strict-witness screen and equality example discussed in coverage20 concern the separate criterion claim.
- The uniform `j6_joint` docstring also mentions unboundedness. Its statement excludes all maximizers at zero range. The explicit divergence belongs to the separately graded `j6_constant_collapse`. The held-endpoint criterion theorems characterize the positive-likelihood maximizing branch and show zero likelihood at incompatible holds. They do not state a divergence path for compatible zero width.
- The negative-binomial docstring’s uniqueness sentence applies to the attained overdispersed regime at positive mean. All-zero data have the stated two-face maximizing set. The proof excludes degenerate-face winners at positive mean by comparison with a strictly positive interior likelihood.
- Rayleigh’s `j6_zero_failure` is a mathematical likelihood theorem. The fitter branch and its connection to the Lean model remain open. The mapped declarations otherwise use concrete objectives and parameter domains. Their public hypotheses do not assume the profiles, attainment, or optimizer sets they are graded against. [Uniform join](../../lean/UnivariateML/Family/J6Endpoint.lean#L45) · [Negative-binomial join](../../lean/UnivariateML/Family/J6NegBinomial.lean#L19) · [Rayleigh join](../../lean/UnivariateML/Family/J6Rayleigh.lean#L24)

## Source verdicts

- **Uniform, min and max.** Both discrepancies are confirmed. The dossier says the interval produced by fitting must contain the sample and have positive width. The fitter rejects an incompatible held bound before evaluating width. The mathematical domain still contains feasible intervals on those data and all have zero likelihood. I graded the present criterion wording according to the dossier’s usable-fit meaning and proposed explicit positive-likelihood criteria and incompatible-data clauses. [Uniform dossier](../../../univariateML-cpp/include/cppunivariate/distributions/unif/README.md#existence.reason) · [Fitter](../../../univariateML-cpp/include/cppunivariate/distributions/unif/mle.hpp#L45)
- **Rayleigh, all free.** The discrepancy is confirmed. The zero guard returns `ZeroLikelihood` on otherwise admissible data containing zero, and the outcome is a failure. I proposed keeping both clauses while recording written source evidence. A formal model of the guard and a correspondence proof are still needed for a full Lean grade. [Rayleigh fitter](../../../univariateML-cpp/include/cppunivariate/distributions/rayleigh/mle.hpp#L35)
- **SGED, sd.** In this checkout the failure claim already includes the constant-sample half-Laplace clause raised in coverage20. The joined theorem proves the constant-sample height, nonattainment and two realizing subsequences, and joins tied sequences to the general cluster classification. The proposed row updates the frontier to retain the practical comparison and equality questions. [Held-sd join](../../lean/UnivariateML/Family/J6SGED.lean#L288)

The proposed rows are in the review data. [Proposed proof rows](2026-11-28-atlas-coverage26-data/proofs.csv)

## Counts and checks

| Claim group | Lean before → after | Written before → after | Unproved before → after |
| --- | ---: | ---: | ---: |
| Criterion | 462 → 487 | 52 → 33 | 6 → 0 |
| Failure | 459 → 472 | 54 → 47 | 7 → 1 |
| Uniqueness | 403 → 407 | 115 → 113 | 2 → 0 |
| Scoped cases | 15 → 15 | 3 → 3 | 0 → 0 |
| Paths | 223 → 223 | 106 → 106 | 105 → 105 |
| Limit detectors | 151 → 151 | 202 → 202 | 81 → 81 |
| **Total** | **1,713 → 1,755** | **532 → 504** | **201 → 187** |

Written counts include claims with partial Lean evidence. Of the 520 regimes, the number with all three questions proved increased from 366 to 375. The group with criterion proved and uniqueness open went from 146 to 144. Criterion and cardinality proved with failure open went from two to one. Open criteria went from six to zero. Across all 2,446 claim keys, 28 written and 14 unproved claims became Lean-backed. No status regressed and no exception entry was needed. The saved baseline matched regeneration before grading.

On the workstation, two generator runs with `--overview` yielded matching SHA-256 hashes for the base and modifier atlases and both overviews. The atlas `--check` and `git diff --check` passed. The link checker exits 1 with the same 47 inherited findings and 19 additional pre-existing findings as the baseline. These 19 are the beta-prime line 461 false positive and 18 findings in the existing truncation-study data. The Batteries false positive did not occur. This review used source and atlas checks without builds.
