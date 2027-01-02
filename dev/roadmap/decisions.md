# Decision log

Dated project decisions: what was decided, why, and where the evidence is.
Newest first. A decision that replaces an earlier one says so; the earlier
entry stays, marked superseded. Design detail lives in the linked roadmap
entries, reports and code; this file is the index of what was chosen.
Active work lives in [GitHub Issues](https://github.com/JonasMoss/univariateML/issues), not here.
Finished roadmap notes were removed on 2026-12-31; entries that cite one as "in git history" name its file.

## 2027-01-02

- **Three separate questions get three fields in `ml_distributions`** (Jonas,
  [#182](https://github.com/JonasMoss/univariateML/issues/182)). `can_fit(hold)` says whether a fit with exactly those coefficients held
  is implemented and can exist for some sample. `default` says whether `model_select` tries the
  family unasked. `support_parameters` names the coefficients that move the
  support and replaces `support_varies`. Downstream packages choose which
  coefficients to hold and at what values.
- **`model_select` leaves out families that cannot fit with the given holds.**
  `select: {default: false}` is now only for the three teaching examples, and no
  longer for g-and-k and g-and-h, which are tried once a hold allows a fit.
- **Influence is a method for `stats::dfbeta`, and scores stay internal** (Jonas,
  [#183](https://github.com/JonasMoss/univariateML/issues/183)). The default is the infinitesimal jackknife, which shares its
  checks with `vcov()`. It never falls back to refits; `type = "exact"` asks for
  them. This adds no public name. An `estfun` waits for a use.

## 2027-01-01

- **The distributions are exported in one list, `ml_distributions`** (Jonas,
  [#182](https://github.com/JonasMoss/univariateML/issues/182)). Each family has `d`, `p`, `q`, `r`, `support` and basic facts, also for
  zero-modified and truncated versions. One list gives users and downstream
  packages the functions without about 420 exported names. Ids, field names,
  coefficient names, their order and the parameterizations are now public
  commitments. Supersedes the 2026-10-30 decision "No densities are exported".
- **`univariateML_metadata` stays, and its `density` field names the public
  function** (#182), so that the released kdensity can evaluate it. Internal code
  uses `univariateML_kernels`.

- **The package keeps the name `univariateML` for 2.0.** Jonas: "we keep name".
  The breaking changes ship as a major version, and the affected packages get
  patches instead of a second package with the old interface. The
  [comparison](2026-11-23-revdep-and-package-name.md) lists them. Nothing has
  been sent to their maintainers. See
  [#128](https://github.com/JonasMoss/univariateML/issues/128).

- **Full coverage includes the modifiers.** Jonas: "we want full coverage
  eventually", as a goal across all families. Zero modification and truncation
  therefore count toward the [coverage goal](../COMPLETION.md#coverage-goal).
  This ends the [November 28 parking](#2026-11-28) of the modifier atlas as a
  matter of scope. It sets no date and does not hold up 2.0. See
  [#179](https://github.com/JonasMoss/univariateML/issues/179).

## 2026-12-30

- **Structural holds.** The [outcome rule](../COMPLETION.md#no-mle-or-unsupported)
  applies after input validation in both bindings. The R wrapper used to
  reject 21 proved cases before consulting the fitter. Explicit free
  coefficients now reach the shared decision
  ([#173](https://github.com/JonasMoss/univariateML/issues/173)).

- **One definition of completion.** [What counts as finished?](../COMPLETION.md)
  brings together the [uniqueness rule](#2026-12-21), the
  [outcome decisions](#2026-12-24) and the [test protocol](#2026-11-20).
  Use that guide for current criteria. These entries preserve the reasons
  and earlier wording. A board grade alone cannot establish package support.
  See [#169](https://github.com/JonasMoss/univariateML/issues/169).

- **Report conditional fits for the seven additions.** Record the
  [hold restrictions and evidence](../research/evaluations/2026-12-30-seven-families.md)
  separately from the 88 graded families. Use the increasing g-and-k branch
  with nonnegative tail parameter. Report unbounded unrestricted likelihoods
  for both quantile families. For finite Zipf–Mandelbrot, require an explicit
  support size or an explicit request to estimate it. Encode the two-rank
  maximizing curve by its exact empirical odds, which determine the exponent
  at every shift. See [#167](https://github.com/JonasMoss/univariateML/issues/167).

- **Try shape-only first for smooth FKML lower faces.** Below 1,000
  observations with the default sweep settings, retain a direct hybrid
  search for a simultaneous lower shape and opposite contact. This narrows
  the [December 26 exception](#2026-12-26). The four smooth lower faces
  in the [paired replay](../research/fkml/shape_stress.md) now fit within
  100,000 checks. Keep the shared retry budget and the uncertified
  outcome for incomplete searches. See [#114](https://github.com/JonasMoss/univariateML/issues/114).

## 2026-12-29

- **Add the signed squared normal to the teaching families.**
  The [density pole](../research/evaluations/2026-12-29-teaching.md#signed-squared-normal)
  gives proved nonexistence with free location. With location held at
  a datum, the same outcome protects model selection from an infinite
  score, including when scale is held. This completes the two proposed
  transformations in the November note. See
  [#150](https://github.com/JonasMoss/univariateML/issues/150).

- **Include two teaching examples by explicit selection.** The
  [likelihood arguments](../research/evaluations/2026-12-29-teaching.md)
  distinguish a finite unattained supremum
  ([#148](https://github.com/JonasMoss/univariateML/issues/148)) from an
  attained maximum with an inconsistent estimator
  ([#149](https://github.com/JonasMoss/univariateML/issues/149)).
  These two cases supersede the November deferral. Neither enters
  automatic model rankings or conventional likelihood inference.

## 2026-12-26

- **Use finite-sample pivots for FKML inference across regimes.**
  The [research interface](../research/fkml/inference.md) uses invariant
  spacings for shape-pair tests and order statistics for conservative
  simultaneous projections. Neither depends on fitting accuracy.
  See [#114](https://github.com/JonasMoss/univariateML/issues/114).

- **Use hybrid directly for FKML candidates with a shape of −1.**
  Superseded for smooth faces on [December 30](#2026-12-30).
  This exception to the small-sample rule below lets the search refine
  nuisance parameters in the heavy tail. The [five replays](../research/fkml/lower_face.md)
  retain the default budget for ordinary calls. See [#114](https://github.com/JonasMoss/univariateML/issues/114).

- **Try shape-only first in the FKML research fitter below 1,000 observations.**
  A stalled proof can retry with hybrid using the remaining node budget.
  Retain hybrid where the rank proof applies or a stepped sweep was requested.
  Strict shape-only missed two hybrid certificates in the
  [paired stress test](../research/fkml/shape_stress.md). Hybrid alone missed
  ten shape-only certificates. The retry can take longer and cannot promise
  the coverage of two full searches. [Issue #114](https://github.com/JonasMoss/univariateML/issues/114).

## 2026-12-25

- **Written proofs of exact tie exclusions stand; no Lean work is planned on them (Jonas)**. This covers GPD, folded
  normal, beta prime, Lomax, double Pareto, shifted Gompertz and Tukey lambda. Why: the
  [uniqueness rule](#2026-12-21) is already met for these families and no fitter depends on the exclusions. Evidence:
  the [comparison table](../research/transcendence/README.md#evidence-by-comparison).
  Issues: [#68](https://github.com/JonasMoss/univariateML/issues/68) to
  [#74](https://github.com/JonasMoss/univariateML/issues/74) and
  [#76](https://github.com/JonasMoss/univariateML/issues/76), closed as not planned.
- **`gev` and `gpd` keep the rounded upper endpoint at `xi = -1`**. The binary64 value of `mu + sigma` counts as the
  endpoint: the quantile at one returns it, the distribution function there is one, and the density is `1/sigma`.
  Alternative considered: compare with the exact sum. That would give the quantile at one zero density whenever the sum
  rounds up, and a fit whose endpoint is the sample maximum could lose its likelihood. Cost: at that one double, within
  half a unit in the last place of the exact endpoint, the result can differ from the exact formula.
  Issue: [#126](https://github.com/JonasMoss/univariateML/issues/126).

## 2026-12-24

- **`confint()` warns when regularity fails (Jonas)**. The interval is still the parametric bootstrap percentile
  interval and its numbers do not change. A classed warning names the regime, the affected coefficients and the reason
  when the standard conditions fail at the fit. A second class says that regularity is not established, which currently
  means censored fits and geometric and negative binomial fits in a known window. Why a warning and not a refusal: the
  refits are still informative, and good intervals in nonregular settings are left as research. This narrows issue #83
  and replaces the refusal proposed in the
  [interval report](../research/evaluations/2026-11-25-infer-math-report.md#what-this-changes-for-confintbootstrap).
  The predicates are a `regularity` field in each dossier
  ([schema](../../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md#regularity)). They are not
  derived from `inference_numeric`, because `available: false` there also covers regular regimes without a covariance
  implementation. The check sees only the estimate, so a truth near a boundary goes unnoticed.
  Issue: [#83](https://github.com/JonasMoss/univariateML/issues/83).
- **Which of several maximizers a fit returns (Jonas: "Let's go with your suggestions")**. One rule replaces the
  per-family habits. (1) If all maximizers are the same distribution, return the simplest member, named in the
  dossier. (2) If they differ and a symmetric choice exists, return it: the midpoint of an interval, or the middle
  integer of an integer range, the lower of two. (3) If none exists, return the first in declared coordinate order and
  say that the choice is arbitrary. (4) For unbounded sets and unions of different pieces the dossier names the point,
  which is equivariant whenever an equivariant choice exists. "Midpoint" is read where the family's symmetry is
  affine: double Pareto's symmetry is $x\mapsto1/x$, so it uses the geometric midpoint. The full set is still reported
  and inference is still refused. Why: reflecting a sample should reflect its fit. `laplace` returned 3 for (0,1,3,10)
  and $-1$ for its negative. Changed: `laplace`, `dlaplace`, `ged`, `st`, `dblpareto`, `gpd` at held uniform shape
  (rule 2), and `cauchy`, `sn`, `snorm`, `sged`, `triang`, `dblpareto` pairs (rule 3). Rejected: a likelihood or
  random tie-break. Design: [maximizer sets](../design/maximizer-sets.md#representatives-and-message).
  Issue: [#104](https://github.com/JonasMoss/univariateML/issues/104).
- **Near-ties end in one of five cases (Jonas, same message)**. (1) A certified single maximizer: `certified = TRUE,
  unique = TRUE`. (2) A certified maximum value with unsettled cardinality: `TRUE, NA`. (3) Proved multiplicity with
  the complete set: `TRUE, FALSE`. (4) Candidates that cannot be ordered: `FALSE, NA`. An accurate search fit is still
  returned and the enclosures are diagnostics; it is a failure only when no accurate fit is in hand. (5) A certified
  limit only after every finite candidate is excluded. Case 5 concerns certified limits. A limit decided by a margin
  stays a limit stop with `certified = FALSE`, as decided in November. No likelihood tolerance picks the winner,
  because adjacent binary64 inputs can swap the winner at gaps near $5\times10^{-19}$. Changed: a proved `ged` tie
  reported `FALSE, FALSE`, which no case allows, and now reports `TRUE, FALSE`. Checked and left alone: the modified
  and truncated binomials already return an accurate finite candidate as case 4, so their unresolved failure is
  reached only without one. `sged` at `xi = 1` stopped as
  unresolved on these ties until 2026-12-25 and now returns what `ged` returns
  ([#122](https://github.com/JonasMoss/univariateML/issues/122)). Evidence: [ties report](../research/evaluations/2026-11-25-ties-math-report.md).
  Issue: [#84](https://github.com/JonasMoss/univariateML/issues/84).

## 2026-12-22

- **Above $2^{53}$ the tie fuzz moves a discrete quantile by at most one double (Jonas: "Let's go")**. Amends the
  `64 * DBL_EPSILON` rule of 2026-11-13 and keeps the smallest-representable-crossing rule of 2026-11-08. A crossing
  above $2^{53}$ in magnitude is found exactly. The double just before it is returned instead when it is in the band
  and its probability is nearer to `p`. At or below $2^{53}$ nothing changes. Why: neighbouring doubles there have
  nearly equal tail probabilities, so the band skipped back over up to $1.2\times10^{5}$ of them (`yulesimon`,
  `bnbinom`). In a test of about 2,480 resolvable round trips above $2^{53}$ the band broke 1,424 and the new rule
  none. The old answers met the $10^{-9}$ contract; the gain is precision. Rejected: keeping the band at every size,
  and dropping it everywhere, which would break exact ties. Evidence:
  [ulp distances](../validation/dpqr-ulp/README.md).

## 2026-12-21

- **When uniqueness is settled (Jonas)**. The mathematical uniqueness question for a base regime is closed when three
  things hold, for real-valued data. Behaviour that occurs on an open set of samples has an exact criterion (iff).
  Behaviour that occurs only on a null set has a proof that the set is null; which samples belong to it need not be
  described, and an example is optional. For counts there is an iff or a finite procedure that finds every maximizer
  (**this sentence is superseded by the next entry**).
  A statement for almost every sample above an explicit number of distinct values is enough, and samples with fewer
  need not be classified. Null means Lebesgue-null in the distinct values, with their multiplicities fixed. More detail
  is welcome in the repo but never required: that Lomax can have up to $k-1$ maxima on $k$ distinct values is a bonus.
  Why: there was no rule for when to stop, and nothing said why the exact set of Lomax samples with several maxima is
  not pursued. The rule does not ask for Lean, and it says nothing about binary64, which is a separate question.
  Rejected: describing every exceptional set. Status by regime:
  [uniqueness audit](../research/evaluations/2026-12-21-uniqueness-audit.md).
- **Counts need uniqueness or a tie (Jonas)**. Replaces the counts clause above. A count regime is closed when either
  every attained fit is proved unique, or an explicit sample has two different global fits and a finite procedure finds
  every maximizer. Simple samples whose maximizing sets are listed exactly, such as constants and zero-one data, are set
  aside first and do not count as the tie. Fits that differ only by a label swap with the same law count as one.
  A finite procedure alone leaves the regime open. Why: it also passed where uniqueness is true or unknown, and uniqueness
  decides what an optimizer has to check. For discretized gamma it means that one verified sign change of the profile
  score gives the global fit. The rule is about global fits. Whether there is a single stationary point is a stronger
  property that optimizers also want. It should be tracked separately and is not required here.

## 2026-11-30

- **NIG scheduled; coefficients `alpha, beta, delta, mu` (Jonas)**. Normal inverse Gaussian, id `nig`,
  classic Barndorff-Nielsen coefficients as in the literature and the GeneralizedHyperbolic and fBasics R
  packages: $\alpha>|\beta|$, $\delta>0$ scale, $\mu$ location. Rejected: dimensionless shapes
  $(\alpha\delta,\beta\delta)$ and $(\zeta,\rho)$ (cleaner for the role schema, unfamiliar to users); the shape
  triangle stays internal. Order: d/p/q with several independent p/q implementations, the ML mathematics in
  parallel, then the fitter, then Lean; asymptotics later. Overrides the pause on new families for this one
  family. Geometry: [NIG shape triangle](../research/nig-asymptotics.md); board TASK-601.

## 2026-11-28

- **Lean effort per family is bounded; written proofs stand where it stalls (Jonas)**. Every base existence-atlas
  claim has a reviewed written proof. Lean formalization of the remaining claims runs as one broad pass per family
  group and then at most one deep pass per family. Claims still open after the deep pass rest on their reviewed
  written proof, and the job report records the missing Lean step. Almost-everywhere uniqueness is one separate item
  at the end. The modifier atlas (truncation, zero modifiers) is parked. Why: the step-3 broad pass proved 4 of 53
  positive-shape claims; the missing piece is almost always a family-specific escape-exhaustion proof (upper
  envelopes near every face of a three- or four-parameter chart). *Status 2026-11-30: no longer the bottleneck. After the
  rounds up to atlas-coverage45 the failure (exhaustiveness) claim has full Lean in 520 of 521 regimes and the criterion
  in 518; the exception in both is the new nig all-free regime (TASK-601). See the
  [existence atlas](../research/existence-atlas/README.md) for the current state.* The plan,
  `2026-11-28-proof-completion-plan.md`, is in git history.

## 2026-11-25

- **Certified value, unproved cardinality: `unique = NA` (Jonas)**. A fit whose global maximum value is certified
  but whose number of maximizers is not proved keeps `certified = TRUE` and reports `unique = NA`. `unique = TRUE`
  requires a singleton proof on the route taken (a universal theorem or a per-input certificate, e.g. one strictly
  concave root region beating every other cell, face and limit strictly). This settles question (b) of the
  [claims inventory](../research/evaluations/2026-11-24-claims-inventory-report.md) in favour of per-input evidence;
  the outcome type needs a state for it, since `FitOutcome::undetermined()` also clears `certified`. Which routes
  prove uniqueness: [uniqueness from certificates](../research/evaluations/2026-11-25-uniq-cover-math-report.md).
  Rejected: keeping the default `TRUE` (claims more than the evidence; the sn and snorm reflected ties of TASK-254
  showed it is sometimes false). Implementation: TASK-255.

## 2026-11-22

- **Non-unique maxima carry a typed maximizer set (Jonas)**. A fit whose maximizers are proved to form more than one
  point returns an estimate with `unique = FALSE` and the whole set as a typed value: a union of pieces, each a finite
  list of points (exact or enclosed), a box (fixed coefficients plus intervals with open or closed ends, integer
  flags and linear constraints between integer coordinates), or a named relation (product or ratio level sets).
  Representative rows in `maximizers` and the text of `outcome_message` are derived from the set, and strict compares
  the returned set with the proved one. This refines the entry below (which stays: flag, no warning, maximizers);
  free-text descriptions of the set are an interim form. Alternatives rejected: flag only (the set is unknown to the
  user); refusing as unidentified (discards a valid estimate, against principle 1); listing every point (impossible
  for intervals and rays). Design first: `dev/design/maximizer-sets.md` (TASK-234), then one implementation job
  (TASK-229). Situations: [zero-unique inventory](../research/evaluations/2026-11-22-zero-unique-report.md).
  Design accepted with Jonas's choices (closed list of four relation forms incl. the Cauchy semicircle; public
  `unique` is three-valued, `NA` for undetermined; binary64 boundaries labelled approximate; two implementation jobs):
  [maximizer-set design](../design/maximizer-sets.md#decisions-2026-11-22).
- **Non-unique maxima are reported by the outcome flag only (Claude, for Jonas to confirm; refined above)**. Fits with established non-uniqueness return `unique = FALSE` without a warning. The fit carries its maximizers and the shared print method reports non-uniqueness. When a maximizing family is too large to enumerate, the fit carries representative points and describes the set in `outcome_message`.

## 2026-11-20

- **Exact integer searches take `iterlim` only** (Claude, for Jonas to
  confirm): the 2.0 controls are `tol` and `iterlim` for iterative fits and
  none for closed forms (2026-11-14). nhyper's search (TASK-214.5, merged as
  fc747872) is exact in its integer coefficients, so there is no accuracy to
  request, but its population bisection and line enumeration need a work limit
  that the work-budget rule lets the user raise. It therefore takes `iterlim`
  alone; the JS generator and site data accept that set. Alternatives
  rejected: a `tol` that does nothing (a fake control), or no control (a fixed
  cap, against `dev/design/work-budgets.md`).
- **Test protocol for agent jobs** (Jonas): a job ends with targeted checks
  (`just test-changed --no-long-double`, its own families' snapshots and the
  checks its brief names); full suites only when its diff touches shared code
  (`core/`, `special/`, shared binding files, code generators, test
  infrastructure). The coordinator runs the full validation (four snapshot
  modes, strict layer, every suite) once per batch of merges. `just test-full`
  replaces `just test` wherever both ran (the full tier contains the dev tier).
  Why: on 2026-11-20 three jobs finished their code in about an hour each and
  then queued for one to two hours on the single four-slot group, repeating
  the suites the merge validation runs anyway (about 70 min of four-core time
  per job; costs of each step in the 2026-11-16 validation: snapshots 14 min,
  strict 41, cpp-test 14, no-long-double 13, test 10, test-full 14, JS and
  site 9). The project ccache was full (7.4 of 8 GB, 45 % hits) and is now
  16 GB (`Justfile`).

- **Codex model for agent jobs, revised** (Jonas): gpt-6.2-sol at low effort
  is the default for every Codex job. Jonas expects it to match roughly what
  gpt-6.1 gave at high effort, especially on mathematics. Supersedes the
  2026-10-30 entry below (gpt-6.1-sol or gpt-6.1-terra at low effort, with
  gpt-6.1-terra at high effort for the hard jobs). If a job shows that
  low effort is not enough, raise the effort for that job.

## 2026-11-14

- **Controls for 2.0 (step 5c)** (Jonas, TASK-214.23). `iterlim` keeps its
  per-family defaults ("Keep per-family iterlim"); unifying to 100 would have
  lowered the budget of 42 families. Closed-form families stay without
  controls ("Fine with special case, it can go in options anyway"): `tol` and
  `iterlim` are named entries in `...`, so signatures need not be uniform.
  `zero` and `truncate` become explicit formals after `...`
  ("zero and truncate will not go in options. We will not be fully
  explicit"): `mlpois(x, na.rm = FALSE, ..., zero = "none", truncate = NULL)`,
  `truncate` alone on families without a zero setting; held coefficients,
  `tol` and `iterlim` stay in `...`. Breaking changes are allowed. Inventory
  and job split: [controls inventory](../research/evaluations/2026-11-14-controls-inventory.md).
- **Strict-layer rules: the five recommendations** (Jonas: "Lets go with
  recommendations", TASK-214.24): near-constant data never end in
  no-convergence, evaluation, invalid-input or unsupported (conditioning,
  tolerance, unresolved allowed; kumar a declared exception); one observation
  ends like constant data, `unsupported` only below a declared `min_n`; two
  observations with three or more free coefficients have one recorded answer
  per family, never a numerical failure; a likelihood that is zero for every
  coefficient is `invalid-input`; ties follow the declared tail exponent
  `sigma^(alpha (n - k) - k)`. Memo:
  [strict rule questions](../research/2026-11-14-strict-rule-questions.md).
- **Pathological families held for later** (partly superseded 2026-12-29, Jonas: "Let's hold this for
  later", TASK-214.25). Design note with the `sinexp` and `ssqnorm` proposal
  and the finding that the literal sine family has maximizers on binary64
  data: [pathological families](../research/2026-11-14-pathological-families.md).


- **`logLik` is the log likelihood at the returned coefficients** (Jonas:
  "sounds reasonable ... so we can use your suggestion for this version, at
  least"). When the exact maximizer is not representable, the returned point
  can lie measurably below the supremum: for the normal on `(1, 1, 1 + 2^-52)`
  the mean rounds by `delta = -2^-52/3`, and the returned point is
  `n delta^2 / (2 sd^2) = 0.75` below it (117.86 against 118.61). `logLik`
  reports the value at the returned point, so `logLik(fit)` equals the summed
  `dml(x, fit, log = TRUE)` and the strict layer's density check applies.
  This narrows the contract's "maximized value" rule; its documented cusp and
  endpoint allowances (SGED, GED) stand until reviewed. Alternative considered: report the supremum (right for model
  selection, but not reproducible from `coef()`); it can return later as a
  separate field if model selection needs it. It matters only for data whose
  relative spread is near `1e-11` or below. Rule:
  [accuracy contract](../design/accuracy-contract.md#log-likelihood);
  families that break it today: TASK-214.15 (norm in branch
  `claude/norm-loglik`, unfinished).

## 2026-11-13

- **The family status enums stay, as family detail under the shared outcome**
  (Jonas: "lets keep in"). Each fitter keeps its `<Id>Status` and gains an
  `outcome()` mapping to the shared type; bindings and generic code read only
  the outcome. This amends "it replaces the per-family status enums" of
  2026-11-12: the outcome is the one cross-family vocabulary, and the enum is
  the family's own explanation of how it got there. Reason: about 34,000 lines
  of C++ tests assert on the enums, and a status such as `ScaleCollapse` says
  more than `Nonexistence(Unbounded)`. Cost accepted: an enumerator can still
  be mapped to the wrong outcome, which the snapshot's `--outcomes` check and,
  later, the strict layer have to catch.
- **The draft kinds and reasons of `core/outcome.hpp` are accepted** (Jonas:
  "lets keep"): five kinds, the reasons of the pilot, flags `certified` and
  `unique`.
- **The 16 retiring families are removed before the outcome mapping reaches
  them** (Jonas: "remove first"). Replacement calls and the removal list:
  [modifiers-2 report](../research/evaluations/2026-11-12-modifiers-2-report.md).
- **`zero` and `truncate` become explicit formals** of the generated fitters
  (`zero = "none"`, `truncate = NULL`) instead of entries in `...` (Jonas:
  "explict entries i think, breaking changes are fine"). Done with the uniform
  controls, step 5 of the [consolidation plan](../design/consolidation.md).
- **q-Gaussian adopted as proposed; `lst` stays** (Jonas: "we keep the lst
  and adopt this"; not high priority). Coefficients `(mu, sigma, eta)` with
  `eta` the signed inverse degrees of freedom (normal at 0, Student t with
  `df = 1/eta` above, Pearson II below, uniform at -1), not Tsallis `q`; id
  `qgauss`, quantile `qqgauss`; all-free domain `-1 <= eta <= 1` (below -1
  endpoint spikes make the likelihood unbounded; above 1 the Student scale
  collapses, exempt when `mu` or `sigma` is held); no restriction at `-1/3`.
  `lst` remains its own family although it is `qgauss` with `eta > 0`
  held. Analysis: [qgauss theory](../research/evaluations/2026-11-12-qgauss-theory-report.md).
  Work (TASK-202, TASK-203) waits for step 8 of the consolidation plan.
- **Discrete quantiles resolve ties with the left-continuity fuzz of `stats`**
  (Jonas: "lets do 1"): the smallest support point whose computed tail reaches
  `p` reduced by a relative `64 * DBL_EPSILON`. A `p` inside that band above a
  jump returns the lower value, as in `stats`. Alternatives considered:
  comparing on the scale `p` was given (the round trip holds, exact ties stay
  wrong), and a band equal to each CDF's error bound (narrowest, but needs a
  bound per family). Evidence:
  [quantile ties](../research/evaluations/2026-11-13-discrete-quantile-ties.md).
  Not implemented yet (TASK-215).

## 2026-11-12

- **Consolidation before breadth** (Jonas: "cleanup first, then add fuzzers,
  then have two layers of testing while developing"; "We can hold off (at
  least partly!) new breadth"). Order amended in discussion: a snapshot fuzzer
  comes before the cross-family refactor, as its safety net. The stricter
  layer keeps a list of known failures that may only shrink. Plan and steps:
  [consolidation](../design/consolidation.md); evidence:
  [repository audit](../research/evaluations/2026-11-12-repo-audit-report.md).
  The entries below are targets; none is implemented yet.
- **One outcome type for every family** (Jonas: "I strongly agree enum output
  should be the same"). It replaces the per-family status enums and lives in
  the core, so classification no longer happens in the bindings.
  `AGENTS.md` Principle 1 now lists the outcomes, including the uncertified
  estimate of the 2026-11-09 decision.
- **A limit decided only by the margin is a limit stop with
  `certified = FALSE`** (Jonas: "i dont know", then "lets go" on the
  recommendation). Its message says that no improvement above the margin was
  found, not that none exists. Alternative considered: an "unresolved" stop,
  rejected because naming the limit model is the useful answer when the gain
  is below anything a likelihood-ratio test could detect.
- **Proved non-unique maxima are estimates with `unique = FALSE`, returned in
  full** (Jonas: "shouldn't we return all with a flag?"). A finite set is
  listed, a continuum described; each family states its representative for
  `coef()`; `vcov` and `confint` refuse. Supersedes the tie stops of SGED,
  ZINB and bnbinom ("proved distinct tied maxima still stops", 2026-11-09).
  Candidates a certificate cannot separate remain the uncertified case.
- **`tol` is a ceiling on the coefficient error** (Jonas: "this is kinda
  arbitrary and much stricter than what im used to"). A fitter may deliver
  more accuracy than asked, so clamping is within the contract. The default
  stays `1e-10` and is revisited when the strict layer shows how often default
  fits stop on tolerance or conditioning.
- **Pathological families use the shared outcome type; no mixtures for now**
  (Jonas: "Its probably cleanest to do without mixtures"). Families where ML
  fails for every sample, such as the sine family, are added after the outcome
  type as its acceptance test and as teaching examples.
- **PGW is ordinary PGW** (Jonas: "Going with recommendations"). Id `pgw`,
  coefficients `scale`, `shape`, `exponent`, all positive, with
  $H(x)=\{1+(x/a)^b\}^c-1$. Adapted PGW is a different family and, for
  negative `kappa`, defective; not added. Evidence:
  [pgw-theory report](../research/evaluations/2026-11-11-pgw-theory-report.md);
  work: TASK-182, TASK-183.
- **Underflowed natural outputs round** (Jonas: "Going with recommendations").
  Natural densities and probabilities below the normal range return the
  correctly rounded subnormal or zero, exempt from the relative requirement;
  log outputs keep it. Design:
  [accuracy contract](../design/accuracy-contract.md#dpq); TASK-199.
- **R evaluates all families through the generated d/p/q** (Jonas: "we go
  with routing, the rule was made under assumptions"). `dml`, `pml` and `qml`
  of the 14 families that called `stats` move to the C++ d/p/q, so one
  contract covers every family and `logLik` agrees with the summed `dml`.
  Supersedes the 2026-10-30 rule that kept `stats` for those families.
  Evidence: [dpqr-extreme](../research/evaluations/2026-11-11-dpqr-extreme-report.md)
  (386 `stats` misses), seam check (`stats::dbeta` relative 1.9e-7 at an
  archived fit); work: TASK-198.
- **Volkov is out of scope** (Jonas: "Yeah, lets bank volkov out"). The
  neutral-theory likelihood is a joint law for one community's abundance
  vector (it sums to $J$), not an iid univariate family; GUILDS (Etienne's
  sampling formula, `maxLikelihood.ESF`) and untb serve it. MZSM stays
  banked at low priority as an iid model whose dossier must call the fit a
  composite approximation. Reasons and the unresolved $m\to1$ discrepancy:
  [MZSM and Volkov](2026-11-12-mzsm-volkov.md#volkov-neutral-local-community-with-immigration).
- **Family coverage: parity with extraDistr, actuar and flexsurv** (Jonas:
  "we want parity with it for eligible distros i think? along with actuar and
  flexsurv?"). Every in-scope univariate family of the three is included;
  aliases and reparameterizations map to an existing family, truncated and
  zero-modified variants are modifiers. Checked 2026-11-12 (extraDistr,
  actuar 3.3.7, flexsurv): parity holds. The mapping is in the
  [parity table](2026-10-28-new-distributions.md#reference-package-parity).
- **Defective distributions are out of scope** (Jonas: "yeah, this sounds out
  of scope"). Members with mass at infinity, such as flexsurv's Gompertz with
  negative shape, are not supported; our gompertz keeps both coefficients
  positive and escapes to the exponential.
  When the likelihood of a proper family is maximized only along a
  defective limit (possible with complete data: Geyer 1990, Examples
  4.4-4.5, [TASK-171](../research/evaluations/2026-11-10-defective-limit-lit-report.md)),
  the fit stops with a nonexistence error that names the escaping mass; it
  never names a defective model to use instead (Jonas: "we would rather have
  errors with explanation").
- **Retiring families go as soon as their replacement lands** (Jonas: "we'll
  remove all redundant truncated and zero-mod/trunc/infl distributions once
  they land"). Each of the 16 families in
  [family-reductions.csv](../validation/family-reductions.csv) is removed once
  `zero`/`truncate` on its base reproduces it in the retirement audit, not
  held back for a single 2.0 cut. The half families (hnorm, hcauchy, ht) and
  other families that are not windows of a parent stay. Design:
  [modifiers](../design/modifiers.md); work:
  TASK-191.

## 2026-11-11

- **`logLik` is the maximized value** (Jonas: "Lets do option A"; and a
  general rule). At a non-Lipschitz maximizer (a power cusp below one, an
  endpoint reached through transformed coefficients) no representable
  coefficients attain the supremum; `logLik` reports the supremum, the
  summed density at the returned coefficients is below it by a dossier-stated
  allowance, and seam checks there are one-sided. Elsewhere `logLik` agrees
  with the summed density to `1e-10`. Design:
  [accuracy contract](../design/accuracy-contract.md#log-likelihood).
- **Two accuracy-failure kinds** (Jonas: "sounds reasonable"). A `tol`
  below the binary64 spacing at the maximizer is a `tolerance` stop; noise
  over curvature above a representable `tol` is a `conditioning` stop. One
  shared classification replaces the per-family `AccuracyFailure`,
  `accuracy_failure` flag and `NumericalFailure` variants; R keeps
  `univariateML_numerical` as their parent class. Design:
  [accuracy contract](../design/accuracy-contract.md#contract); work:
  TASK-150.4, sequenced with TASK-150.1.
- **d/p/q accuracy over the whole parameter domain** (Jonas: "lets go").
  Every `dpqr.hpp` function meets the truth tables' tolerances for the exact
  binary64 inputs at every parameter value, not only at the tabulated points,
  or returns `NaN` in a region its dossier names. Forward accuracy was chosen
  over a conditioning-relative bound because fitted parameters are exact
  doubles. A quantile also passes if its probability matches the input to
  relative `1e-12` on the input's own tail and scale (Jonas: "sure, ok"), which
  covers quantiles that cancel to nearly zero. Design:
  [accuracy contract](../design/accuracy-contract.md#dpq); work: TASK-189,
  Fréchet TASK-187.
- **Uncertified fits meet the accuracy contract** (Jonas: "lets go with a").
  `certified = FALSE` withdraws only the global-optimality claim. Every `Ok`
  fit, certified or not, is within `tol` of a local maximizer, justified by its
  stopping rule; fallback searches get a contract-conforming final step, and a
  fit whose `tol` is unreachable reports a numerical-accuracy failure. Design:
  [accuracy contract](../design/accuracy-contract.md); work: TASK-150.2.5.

## 2026-11-09

- **Uncertified fallback instead of refusals** (Jonas). When a certificate
  cannot close a case on ordinary data (an unproved face or candidate
  comparison, an unresolved sign, an exhausted certificate allowance), the fit
  returns the search's successful result marked uncertified (C++ `certified`,
  R logical attribute, JS 0/1). A fit stops only when the certificate proves
  that result wrong, the search itself fails, or the mathematics proves a stop
  (winning limit model, nonexistence, exact tie). "Legacy carries no weight"
  means legacy results need not be kept as golden truth, not that they may be
  replaced by refusals. Existing tests are not deleted or rewritten to fit new
  stops. Families written before this rule are converted on the board
  (TASK-168).

## 2026-11-08

- **Discrete quantiles beyond 2^53 return the nearest representable value**
  (Jonas: "Lets choose B"): choose the smallest double reaching the target CDF;
  evidence: [qdiscrete-round report](../research/evaluations/2026-11-08-qdiscrete-round-report.md).

## 2026-11-07

- **Tukey lambda: no further certification or speed work** (Jonas: "lets keep
  them won't do, yeah. very low priority"). ML for the symmetric Tukey lambda
  is rarely used; the family stays as it is (`certified: partial`). Open items
  are listed on the board (TASK-151); evidence in the
  [tlambda-impl report](../research/evaluations/2026-11-07-tlambda-impl-report.md).
- **One accuracy contract and uniform controls for 2.0** (Jonas: "we should
  aim for the same sort of tolerance across everything, compatibility is not
  important. this is a version bump++"). Every `Ok` fit is within relative
  `1e-10` of a maximizer in each free coefficient, justified by its stopping
  rule; every fitter takes only `tol` and `iterlim`. Supersedes D3 (CRAN
  argument names, 2026-10-28). Design: [accuracy contract](../design/accuracy-contract.md).
- **Agent instructions** (Jonas: "i dont want old stuff there, and this has
  clearly drifted"): one lean `AGENTS.md` replaces `CLAUDE.md` and the old
  `AGENTS.md`. It states the purpose (a proof of concept for solid maximum
  likelihood) and four principles: no silent failures, fitters follow the
  likelihood's structure, legacy carries no weight, claims name their
  evidence. Procedures moved to the dossier schema and validation guide
  (TASK-147).
- **Original univariateML algorithms carry no weight.** Goldens no longer
  justify keeping inherited algorithms; the beta free fit was rebuilt after it
  failed silently (TASK-148).
- **Goldens are frozen samples with independent references** (Jonas chose all
  three options; TASK-149). (1) Existing samples are frozen fixtures, decoupled
  from README `simulate` (76 of 99 had been drawn at older values); `just
  goldens` only creates missing ones. (2) Stored estimates are independent
  50-digit MLEs from the README density (`just golden-reference`), with local
  and global evidence, so fitters are tested against correct values and
  improvements need no regeneration. (3) Stress cases from the fit audit
  (TASK-101.7.1) join `golden.json` as a `cases` list.

## 2026-10-31

- **Test tiers** (Jonas: "we dont need supertesting all the time"): R and
  C++ tests run in tiers. `cran` (R CMD check without NOT_CRAN: API, one
  golden fit per family, sampled truth rows, about a minute); `dev`, the
  default for `just test` and agent jobs (all goldens, conformance on
  core held subsets, more truth rows; 1-2 minutes with four workers);
  `full` (`just test-full`, before merges and releases: everything); audits
  on demand (quality, no-long-double, standalone check, relations,
  dpqr-truth). Tiers follow measured cost. testthat runs in parallel and
  the C++ doctest cases run through ctest in parallel.
- **Family taxonomy before theory articles** (Jonas: organisation and
  classification first; "make something plausible"): families are tagged by
  support, coefficients and existence profile (derived), and by group,
  construction, relations, fitting method and certainty, and application
  areas (written, controlled vocabularies). Special-case and
  transformation relations are checked symbolically. The theory articles
  (TASK-101.6.3) wait and will explain these tags. Schema:
  [README_SCHEMA.md](../../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md).

## 2026-10-30

- **Website and JS binding** (Jonas set the goals and left the machinery
  to Claude): the JS library is the C++ core compiled to WebAssembly
  (Emscripten, `bindings/js/`), checked by the same goldens and truth
  tables; the site is an Astro project in `site/` reading the README
  dossiers directly, with Svelte islands for interactivity and MathML at
  build time. Family pages are micropapers with generated notices, usage
  tabs for R, C++, Python and JS, and folded implementation detail and
  decision history. Supersedes the Quarto preference. Code:
  [site](../../site/), [bindings/js](../../bindings/js/README.md).
- **Dossier prose schema adopted** (Jonas; TASK-101.2): family READMEs
  carry the fitting method in `## Details` and an optional
  `## Decision history`, which stays source-only (dossier and future
  site, not R help). Pilot: exp, gamma, gb2; proposal
  `dev/research/evaluations/2026-10-30-dossier-schema-proposal.md`; schema in
  `README_SCHEMA.md` ("Prose"). The per-family classification is finished
  while filling dossiers (TASK-101.6) and the numerical inventory before
  the simplification reviews (TASK-101.7).
- **Migration layout** (TASK-101.3; Jonas: "do what you think fits the
  vision best"): the plan's layout. `univariateML-cpp/` is the C++ library
  (include paths and namespace stay `cppunivariate/`); each family folder
  keeps the canonical dossier, `mle.hpp`, `dpqr.hpp`, `test.cpp`, golden
  and truth table. R adapters and R tests move to
  `bindings/r/distributions/<id>/`, with the authored R sources in
  `bindings/r/`; the installable package is generated into the ignored
  `univariateML-r/`. Status, roadmap, research notes, validation harness,
  tools and the logo sources move under `dev/`. Why: a standalone C++
  export cannot carry Rcpp adapters or testthat files, and a Python
  binding will mirror `bindings/r/`. Per-family folders survive in each
  layer, so D2 holds per layer.

- **User-facing defaults are standard members** (TASK-104): README
  `simulate:` values, which `mlX()` uses for unspecified coefficients,
  follow the scipy/distributions3 convention: location 0, scale 1, and the
  standard or symmetric member where a family has one (GEV/GPD $\xi = 0$,
  skew-normal $\alpha = 0$, Fernandez–Steel $\xi = 1$, GED $\nu = 2$);
  otherwise a simple interior value. Because such members are often special
  code branches, truth-table sampler checks also run at the golden-fit
  point, a generic interior point. Named simulation scenarios can be added
  later as a README list if needed.
- **No densities are exported.** (Superseded 2027-01-01 by `ml_distributions`.) The package exports fitters,
  `dml`/`pml`/`qml`/`rml`, model selection, bootstrap and plots. Every
  d/p/q/r is internal, including the 18 families that had exported d/p/q/r
  before any release (v1.5.0 exported none). A companion density package
  remains possible later. Supersedes the 2026-10-29 state "18 own families
  exported". Evidence:
  `2026-10-28-r-package-scope-revisited.md` (in git history), merge 8471607.
- **Frozen distributions through the fitters** (agreed direction, TASK-99).
  Without data nothing is estimated and unspecified coefficients take their
  README `simulate:` values (`mlgamma()`, `mlgamma(shape = 3)`); with every
  coefficient held and data, `logLik` is evaluated at those values with
  df = 0. Replaces `simulate_default` (never released) and
  `univariateML:::` in examples. Fixed
  models are checked against `domain`, not `fit_domain`, because fitting
  restrictions exist for the MLE and not for the distribution.
- **Examples** use real data only where the family is a plausible model;
  otherwise they simulate from a frozen model. Every README has
  `examples:`. Part of TASK-99.
- **extraDistr and actuar dropped** (TASK-78.9, merge 8471607). The 66
  families that used them run on the package's own generated d/p/q/r;
  runtime repair registries deleted; Imports is Rcpp only. Defects found
  in those packages stay on record in [defects.md](../research/upstream/defects.md) and
  `dev/research/upstream/`. Supersedes the plan of 2026-10-29 to
  repair them at runtime.
- **logitnorm's `...` dropped** from its d/p/q/r: the functions were never
  released, and `...` swallowed misspelt arguments.
- **Generated d/p/q/r entrypoints share each family's adapter translation
  unit** at assembly (`src/dist_<id>.cpp`); repository sources stay
  separate files (Jonas: separate files, merged before compiling if
  needed). Library headers come before `Rcpp.h`, because `Rmath.h`
  #defines names such as `pnorm` and `log1mexp`. Evidence: clean
  single-core install 546 s with 184 translation units, 378 s with 100
  (simbox, no ccache); commits 4b5f60f, a7cd7d0.
- **Multistart selection follows R6** (`core/multistart.hpp`): a candidate
  counts only if it converged or its total free-coordinate score norm is
  below 1e-3; the best objective among those wins. Applied to every BFGS
  and Nelder–Mead multistart (burr/invburr, betapr, lst, std, ged, emg,
  bhatt, bnbinom, sstd, sged). Evidence: `mlinvburr` failed on a well-posed
  sample (seed 3, n = 200); reports
  `dev/research/evaluations/2026-10-30-switchfix-multistart-report.md`,
  `...-bounds-report.md`.
- **Attained boundary parameters and R7a endpoints are exact in d/p/q/r.**
  Any value a fit can return (closed domain ends, holds, attained limit
  laws) evaluates the limiting law in closed form, as do densities at
  parameter-dependent support endpoints. Truth tables cover interior
  parameters only, so these cases carry closed-form doctests. Evidence:
  `dev/research/evaluations/2026-10-30-bounds-report.md`, merge d32bc62.
- **Fixed, finite parameter lists only**: the vector-parameter tier (dcat,
  dmixpois, dmixnorm) is dropped (commit 8c800e5).
- **Hold exceptions are kept, not guessed.** A hold subset is implemented
  only with a proved existence result and stopping rule, or with a
  documented numerical search that stops with a status when its budget
  runs out (never a capped or unchecked estimate). Otherwise it stays
  `not-implemented` with the precise blocker in `holds:`; `no-mle` needs a
  proof for every sample. Reports must separate proved from numerical
  results. Four P4 `no-mle` labels (hyper {}, {k}; nhyper {}, {r}) were
  wrong, since constant samples attain likelihood one, and became
  `not-implemented`. Evidence: `dev/research/evaluations/2026-10-29-p2b-*-report.md`,
  `2026-10-30-holds-{bbinom,cmb,hyper}-report.md` (TASK-93, TASK-97).
- **Parameter rules P0–P5 are implemented** (TASK-79 to TASK-84, TASK-93,
  TASK-97). P4 (merge d10eb61) made C4 to C6 concrete: `scale` instead of
  `rate` for gamma, invexp, invweibull and llogis; hnorm, hcauchy and ht
  translated by a required threshold `mu` through `r.shift`; hyper and
  nhyper report the population size `N` as a design coefficient. C5 and
  C6 had been picked in the design; Jonas approved P4 as written. Holds
  left: 15 `not-implemented` (TASK-98 and later cards), 60 `no-mle`.
- **C++ d/p/q/r take the README coefficients in README order**
  (`codegen_dpqr.R` checks every family; TASK-94 aligned the P4 families,
  merge 387dd05).
- **Golden tolerances follow the fitter's own convergence tolerance**
  (TASK-75, 7e6af75): finite-difference BFGS fitters compare at 3e-5,
  about three times the largest observed cross-machine drift (2.5e-6 in
  C++, 9.4e-6 in R, simbox against local), with the fitters' gradtol
  1.22e-4 as the upper bound; frozen-reference quantiles at 1e-9; status
  fixtures keep margin. Supersedes D4 (1e-6). Confirmed on simbox: no
  machine-dependent failures remain. Evidence:
  `dev/research/evaluations/2026-10-29-task75-report.md`.
- **Backup branch `cpp-core` on origin** (Jonas, 2026-10-30): local master
  is mirrored with `git push origin master:refs/heads/cpp-core`; CI runs
  only on `main`/`master` and PRs into them, so the branch triggers none.
  Pushing `master` or publishing stays gated on an explicit request.
  Merged and stale remote branches (actions, cran-release, devel,
  more-dist, probability-plots) were deleted; local copies are under
  `refs/archive/*`.
- **Codex model for agent jobs** (Jonas, 2026-10-30; superseded 2026-11-20): gpt-6.1-sol at low
  effort, or gpt-6.1-terra at low effort, for everything not expected to be
  genuinely hard; gpt-6.1-terra at high effort only for work that is
  genuinely hard and needs substantial judgement (existence proofs, limit
  faces, stopping rules, documentation that needs judgement). Evidence for
  terra high on such work: four TASK-84/97 jobs finished without resumes
  and kept uncertified cases open; sol (P2b, P4, TASK-94, TASK-78) was
  reliable on implementation and plumbing.
- **Package structure and documentation plan banked** as a direction, with
  implementation after the density and parameter work (landed; the plan
  `2026-10-30-package-and-documentation.md` is in git history); inference regularity
  plan `dev/roadmap/2026-10-30-inference-and-dqm.md`.

## 2026-10-29

- **Own d/p/q/r for every family, in C++**: implement and fix the
  densities and remove external dependencies first; whether to offer a
  density layer was left for later (closed on 2026-10-30, above). Board
  TASK-78.
- **Families on stats stay on stats** (14). Not banked: this can change
  with the project's direction (an exported density layer, the Python
  shell, one parametrization source).
- **New R d/p/q/r are internal**; the namespace does not grow.
- **Test oracle: high-precision truth tables**, computed with mpmath from
  each README's `log_density` (`distributions/<id>/truth.json`,
  `just dpqr-truth <id>`), not the former reference packages. Checked from
  C++ (`mltest::check_dpqr_truth`) and R (`test-generated-dpqr.R`).
  Tolerances: 1e-10 on the log scale for d and p, 1e-9 relative for q,
  adjacent-double brackets accepted. Design:
  `dev/research/evaluations/2026-10-29-dpqr-truth/README.md`.
- **Numerical contract for d/p/q** (`special/tails.hpp`): compute the
  smaller tail in log space and complement with `log1mexp`; quantiles from
  the accurate log tail; log-probability input to -1e4 and beyond;
  endpoints exact at p = 0 and 1. Double precision only, with range
  guarded by log-space algebra; `long double` may add precision but never
  range, because it equals `double` on some CRAN platforms.
- **Discrete conventions**: p uses the floor of its argument; q is the
  smallest support point with $P(X \le x) \ge u$ (lower tail) or
  $P(X > x) \le u$ (upper tail), on the log scale where needed; a
  non-integer x has density zero, with a warning in R.
- **Iterative failure is an error** (R6, A6; CLAUDE.md "Wrapper failure
  handling", bdd7735): a failed solve is kept only when its free-coordinate
  score norm is below 1e-3 or passes the family's documented gate; invalid
  starts and nonfinite results stop; a rescue must meet its own criterion.
  Replaces the nlminb-style rule that let `mlstd` return its start values
  (TASK-77).
- **Parameter rules R1–R8 and amendments A1–A7**:
  `dev/roadmap/2026-10-29-parameter-rules.md` (board TASK-79 to TASK-86).
- **Density coverage and exclusions** (Jonas: "cover all of extraDistr and
  actuar"). Every density gets a fitter, an equivalent family or a recorded
  exclusion. A family whose unrestricted MLE never exists still gets a fitter:
  the coefficient that breaks the likelihood must be held, and the message says
  why. Excluded: multivariate laws, discretization utilities, random-only
  helpers and phase-type laws (many non-identified representations).
  [Parity table](2026-10-28-new-distributions.md#reference-package-parity).
- **Suggests trimmed** to jsonlite, testthat, knitr, rmarkdown; fGarch,
  logitnorm, nakagami and sads replaced by own d/p/q/r (TASK-76).

## 2026-05-10

- **`fatigue` uses the standard Birnbaum-Saunders estimate** (Jonas accepted the
  regenerated goldens). The profiled shape is $\alpha^2=\bar x/\beta+\beta/H-2$ with
  $H$ the harmonic mean. The inherited fitter left out the $-2$, so its estimate
  was biased even in the limit. Commit 11c618afc.

## Earlier


- **D1–D7** (escape policy, per-distribution layout, R argument names,
  cross-machine goldens, Nakagami shape, GED/SGED shape bound, mlhnorm and
  mllst): board TASK-6 to TASK-10, TASK-17, TASK-25; analysis in
  `dev/research/ml-behaviour.tex` (retired; in Git history). D4 (golden tolerance 1e-6) is superseded by
  the 2026-10-30 tolerance rule; D6 is now part of R5; D7's hnorm mapping
  (`extraDistr::dtnorm`) is superseded by C5 and the own d/p/q/r.
- **R argument names follow CRAN** (`reltol`, `abstol`, `gradtol`,
  `iterlim`, `<param>0`). Superseded by the 2026-11-07 rule of `tol` and
  `iterlim` only.
- **One folder per distribution** (2026-10-28), with one `README.md` as its
  declarative source. The 2026-10-30 migration layout applies it per layer.
- **C++ core as source of truth** (2026-05-08): fitting and probability code
  lives in C++, and each language binding is a thin shell over it.
