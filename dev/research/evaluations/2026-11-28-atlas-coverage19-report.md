# TASK-534 · Independent review of TP3 and W1

I reviewed all 17 mapped declarations at their source lines against the
current atlas. Ten criterion, failure and uniqueness claims move from
written to Lean. The held-sd GED failure claim receives partial coverage
from two declarations, one for each of its clauses. The folded-normal
declaration adds evidence to four claims that were already Lean-backed.
The three other witness families retain written uniqueness claims with
new partial Lean evidence. [TP3 map](../existence-atlas/lean-map.d/lean-tp3.csv) · [W1 map](../existence-atlas/lean-map.d/lean-witness1.csv) · [Atlas](../existence-atlas/atlas.csv) · [Reviewed claims](../existence-atlas/proofs.csv)

I used the attained regime in the companion criterion to read uniqueness
claims. I required both directions of each criterion and all independent
clauses of each joined claim. A coordinate change, a feasible unbounded
slice or an elementary consequence counts. A clause proved in a separate
declaration does not by itself extend the coverage of the mapped
declaration. I found no earlier grade in the reviewed regimes that needed
correction. [Audit standard](2026-11-28-atlas-audit1-report.md#how-coverage-was-judged) · [Coverage 7](2026-11-28-atlas-coverage7-report.md) · [Coverage 8](2026-11-28-atlas-coverage8-report.md)

## TP3 grades

| Held regime | Declaration | Coverage | Basis |
| --- | --- | --- | --- |
| snorm mean | [criterion_maximizers](../../lean/UnivariateML/Family/TP3NormalMean.lean#L44) | Criterion and uniqueness full | The iff checks for a nonzero residual and compares a joint stationary fit against both half envelopes at every positive width. The set equality keeps every finite stationary fit at the winning value, including joins and intervals. |
| snorm mean | [failure](../../lean/UnivariateML/Family/TP3NormalMean.lean#L213) | Failure and `limit:1` full, `path:1` partial | All-zero residuals diverge along symmetric scale collapse, which suffices for the detector and supplies the symmetric specialization of the collapse path. For nonzero residuals, failure is equivalent to strict face domination of every finite fit, and an actual half width reaches the supremum. The theorem explicitly gives the terminating face for a constant away from the hold. |
| snorm sd | [criterion_maximizers](../../lean/UnivariateML/Family/TP3NormalSd.lean#L66) | Criterion and uniqueness full | The extrema attain the optimized half heights. A joint stationary point reaching their larger height is equivalent to finite attainment, with constants explicitly excluded. The equality characterizes the entire winning set in the mode and skew chart. |
| snorm sd | [failure](../../lean/UnivariateML/Family/TP3NormalSd.lean#L110) | Failure full | Both paths approach their half heights at the held sd. Constants give a tie and no finite maximum. In any nonattaining case the larger height is the supremum, so every finite fit lies strictly below it. The companion criterion expresses the comparison in stationary values. |
| snorm mean+sd | [maximizers](../../lean/UnivariateML/Family/TP3NormalMoments.lean#L15) | Uniqueness full | The equality checks both orientations wherever compatible, subtracts the penalty for every endpoint contact and retains all finite points at the highest stationary value, including joins and entire winning intervals. |
| ged mean+sd | [criterion](../../lean/UnivariateML/Family/TP3GEDMoments.lean#L16) | Criterion full | The iff covers strict containment, an exterior observation, and exact contact with every observation in the limiting interval. At contact, reaching the penalized trace at equality suffices. |
| ged mean+sd | [failure](../../lean/UnivariateML/Family/TP3GEDMoments.lean#L29) | Failure full | Nonattainment forces exact contact and gives the trace as the supremum. A convergent maximizing sequence in reciprocal shape can only converge to zero. |
| ged sd | [rational_halfRange_noContact](../../lean/UnivariateML/Family/TP3GEDSd.lean#L20) | Failure partial | The exact half-range of rational extrema is rational. The product of nonzero rational sd and irrational `sqrt 3` is irrational. Finite binary64 inputs are dyadic rationals, so this excludes exact real contact for admissible such inputs. Rounded arithmetic can still report equal widths, and the theorem supplies no rounding bound or real-contact likelihood comparison. |
| ged sd | [height_eq_exp_logLik](../../lean/UnivariateML/Family/TP3GEDSd.lean#L58) | Blank | Chart identity linking the product likelihood to the standard GED objective. |
| ged sd | [criterion](../../lean/UnivariateML/Family/TP3GEDSd.lean#L615) | Criterion full | The extrema are observations. Both sides of contact attain, including constants at half-range zero, and at exact contact the iff compares the entire finite shape and location domain to the optimized trace. |
| ged sd | [failure](../../lean/UnivariateML/Family/TP3GEDSd.lean#L628) | Failure partial | The real-case conclusion proves exact half-range contact and the sharp least upper bound. The separate rational declaration supplies the independent arithmetic clause. A joined public declaration would cover the whole failure claim. |

## W1 grades

| Regime | Declaration | Coverage | Basis |
| --- | --- | --- | --- |
| frechet sigma | [held_sigma_tail](../../lean/UnivariateML/Family/W1Frechet.lean#L86) | Uniqueness partial | All shapes at least ten on the specified bracket lose at every feasible location to the shape-one, unit-gap trial. This supplies the tail exclusion for the named witness. |
| gev sigma | [held_sigma_upper_endpoint](../../lean/UnivariateML/Family/W1GEV.lean#L30) | Uniqueness partial | At outlier 100 the feasible shape-one trial beats the entire feasible reverse-exponential submodel. |
| gev sigma | [held_sigma_contact_collar](../../lean/UnivariateML/Family/W1GEV.lean#L114) | Uniqueness partial | At positive gaps up to `exp(-1000)` the reverse fit beats every strict negative-interior shape along the specified path. The conclusion covers strictly supported fits within that collar. |
| gev sigma | [held_sigma_losing_strip](../../lean/UnivariateML/Family/W1GEV.lean#L135) | Uniqueness partial | The same comparison holds for every positive gap in the explicit shape strip just above minus one. The gap restriction in the collar and the shape restriction in the strip differ. |
| sgomp all free | [lower_endpoint](../../lean/UnivariateML/Family/W1ShiftedGompertz.lean#L51) | Uniqueness partial | A feasible positive-shape trial beats every exponential rate at the rational lower bracket endpoint. |
| foldnorm all free | [all_free](../../lean/UnivariateML/Family/W1FoldedNormal.lean#L61) | Criterion, failure, uniqueness and `limit:1` full | The statement gives attainment iff nonconstant, unboundedness on constants, almost-everywhere uniqueness at arbitrary positive counts and zero count, and pointwise uniqueness on zeros plus one positive level, including the one-third threshold. It also gives a unique real outlier above five with both types of global winner. Rescaling the sample, location and sd divides each by the same positive outlier and shifts all log likelihoods by a constant common to all candidate fits. On constant data, the displayed log likelihood at location equal to the datum is bounded below by `-log(variance)/2`, giving the collapse mechanism. The dedicated path already has separate evidence. |

The held-sd GED theorems address the mathematical supremum and do not
grade the dossier's `limit:2` fitter detector, which describes the
uncertified fallback. The free-location contact path in the proof
supplies a sharp limit at exact contact. The mapped failure conclusion
is an `IsLUB` restricted to failure at contact, so it does not establish
the full dossier `path:2` claim. [GED atlas and dossier](../existence-atlas/atlas.csv) · [Free-location contact bounds](../../lean/UnivariateML/Family/TP3GEDSd.lean#L445)

## Source verdicts and remaining obligations

**Two-piece normal.** The power-two density uses GED side widths divided
by `sqrt 2` to obtain Gaussian side scales. In the held-mean chart,
positive inverse width and interior signed skew describe the full
feasible family. Compatible half contacts have their full envelope
values, and incompatible orientations contribute zero likelihood. With
sd held, the two half traces use the actual sample extrema. With both
moments held, the trace includes the per-contact penalty and the proof
tests the derivative through observation joins. The maximizing-set
equalities justify the current cardinality wording. A certified finite
decomposition remains open in Lean. The joint charts need elimination
of the nuisance score and a finite algebraic decomposition after
splitting at joins. With both moments held, the missing step is the
finite-root or identically-zero dichotomy on each algebraic cell.
[TP3 scope](2026-11-28-lean-tp3-report.md#proof-details-and-scope) · [Written normal analysis](2026-11-25-sn-math-report.md#fernándezsteel-two-piece-normal) · [Held-moment smoothness](../../lean/UnivariateML/Family/TwoPiece2Normal.lean#L306)

**GED.** At exact contact the log approach height is
`-n log(2r) - m exp(-γ)` with mean held and
`-n log(2r) - 2 exp(-γ) sqrt(k*l)` with mean free. Here `r` is
`sqrt(3) * sd`, `m` is the total endpoint count, and `k,l` are
the counts at the two extrema. The omitted term in a closed uniform
density evaluation is precisely this endpoint penalty. The written
count-imbalance classification and explicit cutoff remain open in
Lean. They need expansion and signed remainder control for the winning
tail when `(log(k/l))²/8 >= 2 ζ(2)`, including equality, and
a quantitative strict losing cutoff below that threshold. The checked
criterion uses the sharp limit and compares the whole finite domain.
[Written GED analysis](2026-11-25-ged-math-report.md#held-standard-deviation) · [Lean contact height](../../lean/UnivariateML/Family/TP3GEDSd.lean#L440)

**Fréchet.** The held-scale summary imported the three-point sample
from the all-free witness. The held-scale proof, interval checker,
Lean definition and current atlas agree on three zeros, four copies of
`1/20` and one outlier. The least tie on `[39,40]` gives
distinct maximizing shapes across `6/5`. The number of winners
within either band is unspecified. The Lean crossing still needs
continuous compact location profiles, the opposite endpoint
comparisons and uniform loss at `6/5`. The tail bound is already
proved. [Summary](2026-11-27-uniq-shape-math-report.md#frechet-held-sigma) · [Detailed proof](2026-11-25-frechet-math-report.md#fréchet-single-holds) · [Interval checker](2026-11-25-frechet-math-data/ties.py) · [Lean sample](../../lean/UnivariateML/Family/W1Frechet.lean#L80)

**Student witnesses.** The source discrepancy assessment is correct.
The five claims ask for global ties at different fitted df, including
all positive df for the held-location `lst` comparison. The four
joint cases still need the certified nuisance-scale comparison,
df-dependent Gamma normalizer, both endpoint reversals, separator
and both tail exclusions on the replicated path. The scalar
mean-and-sd case needs the corresponding varying-Gamma comparisons
without a nuisance scale root. The AE7 fixed-df reflected witnesses
address their own atlas clauses. [Written Student paths](2026-11-27-tfree-atlas-math-report.md#exact-crossing-proofs) · [AE7 review](2026-11-28-atlas-coverage13-report.md#source-verdicts-and-remaining-proof-work)

**Cardinality and data.** Held GEV, exponentiated Weibull and replicated
Burr require separated co-winners and permit additional winners.
The all-free GEV and narrow shifted-Gompertz examples require
exactly two. A least equality or first strict-improvement transition
inside a rational bracket specifies a real outlier. Rational bracket
endpoints and numerical near ties give no rationality conclusion for
the outlier. The folded-normal uniqueness quantifier is on the
outlier, with at least two physical winners at its value. The
held-scale GEV crossing remains open in Lean at the low endpoint
and in the uniform compactness and limit passage to a second
global winner. The narrow shifted-Gompertz crossing still needs
the upper sign, the unique positive-shape profile maximum and a
strictly monotone height difference across the bracket. Its older
wide-bracket Lean witness does not settle these clauses.
[W1 scope and witness inventory](2026-11-28-lean-witness1-report.md#source-discrepancies-and-scope) · [GEV proof](2026-11-25-gev-math-report.md) · [Shifted Gompertz proof](2026-11-25-sgomp-math-report.md) · [Folded-normal proof](2026-11-25-foldnorm-math-report.md#exact-and-near-ties)

The proposed rows clarify the held-mean normal strict comparison, both
GED contact comparisons, the binary64 clause, and the Fréchet and
held-scale GEV witnesses. The Fréchet proposal puts the detailed proof
before the summary and cites the interval checker. [Proposed wording](2026-11-28-atlas-coverage19-data/proofs.csv)

### Scope of the helper declarations

- `TP3Candidates.stationaryComparison` assumes the underlying
  attainment equivalence and that every maximizer beats the abstract
  `face : ℝ → Prop` test. Those premises carry the global comparison.
  The family wrappers discharge them. The generic smoothness and weighted
  endpoint lemmas supply local calculations, including the two-radius
  power limit, and make no attainment or cardinality claims. [Stationary comparison](../../lean/UnivariateML/Generic/TP3Candidates.lean#L20) · [Endpoint limit](../../lean/UnivariateML/Generic/TP3Endpoint.lean#L119)
- `W1Crossing.first_crossing` assumes two nonempty compact windows,
  joint continuity there, endpoint reversals and strict loss on the
  overlap and exterior. It yields a least tie and the union of the
  winning sets at that tie. The premises supply the window structure
  and the global exclusion, and exactly two winners would also need
  one winner per window. `first_strict_improvement` locates an
  interior zero for an assumed continuous signed height difference.
  It does not create a profile or pass a competing fit to a limit.
  The numerical-bound declarations give analytic bounds on
  elementary functions. [Crossing lemmas](../../lean/UnivariateML/Generic/W1Crossing.lean#L37) · [Bounds](../../lean/UnivariateML/Generic/W1Bounds.lean)
- `TP3NormalSd.failure` gives reachability and the height on
  nonattainment. Its docstring's reference to a stationary comparison
  is provided by the companion criterion. `TP3GEDMoments.failure`
  localizes a sequence conditional on reciprocal-shape convergence
  and convergence of its height. `TP3GEDSd.failure` identifies the
  supremum and does not assert location convergence of all maximizing
  sequences. The public normal set equalities require no profile or
  root-count assumptions. [Normal sd statements](../../lean/UnivariateML/Family/TP3NormalSd.lean#L66) · [GED fixed moments](../../lean/UnivariateML/Family/TP3GEDMoments.lean#L29) · [GED free location](../../lean/UnivariateML/Family/TP3GEDSd.lean#L628)

## Counts and verification

| Claim group | Lean before → after | Written before → after | Unproved before → after |
| --- | ---: | ---: | ---: |
| Criterion | 470 → 474 | 46 → 42 | 4 → 4 |
| Failure | 481 → 484 | 38 → 35 | 1 → 1 |
| Uniqueness | 394 → 397 | 122 → 119 | 4 → 4 |
| Scoped cases | 15 → 15 | 3 → 3 | 0 → 0 |
| Paths | 223 → 223 | 106 → 106 | 105 → 105 |
| Limit detectors | 149 → 149 | 204 → 204 | 81 → 81 |
| **Total** | **1732 → 1742** | **519 → 509** | **195 → 195** |

Written counts include claims with partial Lean evidence. The 520
regimes keep the same overview counts before and after. There are
370 with all three questions proved, 145 in the criterion-proved
and uniqueness-open group, one with criterion and cardinality
proved and failure open, and four with criterion open. All 2,446
claim IDs were compared. There were no status regressions and no
exception entries were needed.

On the workstation, two runs of `python3 dev/tools/existence_atlas.py
--overview` produced identical hashes for both atlases and both
overviews. The generator's `--check` and `git diff --check` passed.
The fragment comparison confirmed that only coverage fields changed.
The repository-wide link checker exits 1 on the same findings as
the pre-edit run, with 47 inherited findings and 19 other
pre-existing findings. The latter are the beta-prime false positive
at line 461 and 18 relative links in the existing truncation
evaluation data. The Batteries finding did not appear. This
review checked Lean source without building it, as requested.
