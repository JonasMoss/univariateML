# Status and open items

Track scheduled work in [GitHub Issues](https://github.com/JonasMoss/univariateML/issues).
See [the exact-tie milestone](https://github.com/JonasMoss/univariateML/milestone/1)
and [theorem coverage](research/transcendence/README.md) for the current research.
Earlier `TASK-…` numbers refer to the former local board.

The validation snapshot below dates from 2026-12-06 at `beba6f45`. Sections
after Status date from 2026-10-30 through 2026-11-25. See the
[decision log](roadmap/decisions.md) and [deferred ideas](roadmap/).
Validation methods and coverage limits: [validation guide](validation/README.md).
Validation runs up to 2026-11-27, formerly listed here:
[status history](research/evaluations/2026-12-06-status-history.md).

## Status

- **Existence and uniqueness.** [Lean covers attainment and failure modes](research/evaluations/2026-12-13-held-failures-report.md)
  for all 523 base regimes. The [atlas](research/existence-atlas/overview.md)
  grades 417 as complete on all three questions and 106 as one-sided on
  uniqueness. The [uniqueness audit](research/evaluations/2026-12-21-uniqueness-audit.md)
  compares each regime with the [stopping rule](roadmap/decisions.md#2026-12-21). See
  **[the board](BOARD.md)** for the current count and what is left.
  The latest written classifications cover
  [seven Pareto and Burr regimes](research/evaluations/2026-12-16-pareto-peaks.md),
  [all four free-cutoff Huber regimes](research/evaluations/2026-12-16-huber.md),
  [two slash fits](research/evaluations/2026-12-16-slash.md) and
  [three fixed-shape SGED fits](research/evaluations/2026-12-16-sged-joins.md).
  For 30 of those 106, [separate procedures](research/transcendence/exp-atlas.md)
  can count maximizers on the stated arithmetic inputs. 24 of them use real
  Schanuel, which is [now proved](research/transcendence/README.md) and is a
  hypothesis in our Lean theorems. See [the counting conventions](research/evaluations/2026-12-13-cardinality-audit.md)
  and [#80](https://github.com/JonasMoss/univariateML/issues/80).

- **Holds (Jonas).** C++ and fitter work is on hold since 2026-12-02. The Lean
  asymptotics programme is paused since 2026-12-06 and will resume later.
- **Families.** 88 dossier families, one folder each; pgw has d/p/q/r only
  (dossier `stage: dpqr`). Zero modification and truncation are `zero` and
  `truncate` settings of the base families
  ([modifiers](design/modifiers.md)), not separate families.
- **Consolidation** (TASK-214, [plan](design/consolidation.md)) is closed: the
  shared `FitOutcome`, every family's core deciding its outcome, the public
  controls, and `just strict` with certificate replay. Step 7 (pathological
  families) stays deferred as TASK-214.25.
- **Last full batch check:** master `a452bccb` plus `dc119bc3` (2026-11-27):
  `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 68060 ]`, `just cpp-test`
  136/136, `just cpp-test-no-long-double` 181/181, `just js-test` 601/601,
  `just strict` clean, `just relations` and `just site-check` green. Later C++
  merges (NIG d/p/q/r and fitter, the binomial Taylor certificate, truncation
  routes, tnorm held-mean face, and the two 2026-12-06 merges) were checked per job
  with `just test-changed` only; the next validation batch should cover them.
- **Known wrong answers:** the strict layer's known list has been empty since
  2026-11-24. Every `unique = FALSE` fit carries a typed maximizer set; fits
  whose maximizer count is not proved report `unique = NA` with candidates.
  `confint` percentile intervals for fitted endpoints (uniform, Pareto, power)
  have zero coverage by construction (TASK-269, To Do).
- **Merged 2026-12-06 from the C++ hold:** certified hypergeometric fits
  (TASK-606, `beba6f45`) and the Student fitters at the normal seam
  (TASK-629, TASK-630, `b79f4a8a`), each validated with `just test-changed`
  after merging master. Superseded branches deleted the same day:
  `codex/sstd-cert` (tip `a24a7673`, redone by TASK-116.16, `7c52f905`),
  `park/std-free` (tip `eea82d1d`, finished as TASK-116.45, `13af0f8d`).
  The simbox mirrors `umvl-wt/hyper-cert` and `umvl-wt/lst-seam`, if they
  exist, still need removing (simbox unreachable).
- **Asymptotics.** The [coverage map](research/asymptotics-coverage/README.md)
  has 1,049 rows, with 770 `lean`, 151 `lean-local`, 94 `written` and
  34 `written-local`. The [global verdicts](research/asymptotics-coverage/global.csv)
  classify 842 estimator laws (including closures and quotients), 178
  unbounded cases, 27 incompatible entries and two held-width supremum
  cases. These counts concern the mapped base regimes only. The
  [law closure audit](research/law-closure/README.md) covers 496 mathematical
  masks including 45 outside the atlas. Its [review list](research/law-closure/review.csv)
  tracks additional pointwise cases separately, including the
  [infinite-mean theorem](research/law-closure/levy.md). The
  [22 estimator comparisons](research/law-closure/README.md#the-22-estimator-comparisons)
  flagged in the first pass now have written resolutions. The
  [45 extra masks](research/law-closure/README.md#the-45-extra-slices)
  have written global pointwise results in [118 cases](research/law-closure/extra.csv).
  These are mathematical restrictions outside the original fitter inventory.
  The [unit-edge Pareto theorem](research/evaluations/2026-12-13-pareto-unit.md)
  and [beta endpoint theorem](research/evaluations/2026-12-13-beta-edges.md)
  classify nearby maxima and saddles. A [density theorem](research/evaluations/2026-12-13-edge-density.md)
  gives sufficient conditions for the branch equations. Seven [global boundary limits](research/evaluations/2026-12-13-soft-faces.md)
  cover uniform and half-normal truths in GED, SGED and skew-normal fits.
  The [new global results](research/asymptotics-coverage/README.md#from-rate-bounds-to-global-estimator-laws)
  cover Tukey lambda with location alone free, both convolution boundaries
  for EMG and Bhattacharjee, and double Pareto at either one-sided truth.
  The [Tukey guide](research/evaluations/2026-12-13-tukey-guide.md)
  covers all 30 mapped cases plus shape-only fits. The
  [half-law and GB2 results](research/asymptotics-coverage/README.md#tukey-lambda-half-laws-and-gb2)
  include global consistency and exact boundary decisions. The
  [NIG guide](research/evaluations/2026-12-13-nig-guide.md) covers
  all twelve previously open NIG rows and the additional inverse
  Gaussian case with location held. The [generalized beta guide](research/evaluations/2026-12-13-genbeta-guide.md)
  covers the four remaining generalized beta rows, including the
  random exponent of the fitted power at second shape one.
  The [half-t and Pareto IV guide](research/evaluations/2026-12-13-ht-pareto4-guide.md)
  covers six further rows, including the exact half-t shape decision
  with scale held and the limiting probability of Pareto selection.
  The [Huber, skew-t and transformed gamma guide](research/evaluations/2026-12-14-asymptotics-guide.md)
  gives written proofs for the final five previously open rows. The [185 rows with local labels](research/asymptotics-coverage/README.md#what-remains-after-every-row-has-evidence)
  now have 63 global laws and 122 unbounded verdicts. The new arguments
  are written. The [jump theorem](research/asymptotics-coverage/jump.md)
  and [GEV](research/asymptotics-coverage/gev.md) and
  [Fréchet](research/asymptotics-coverage/frechet.md) proofs clarify
  active bounds. Lean sources are in
  `dev/lean/Asymptotics/`.
- **Intrinsic geometry and uniform inference.** Paused 2026-12-14.
  The [research overview](research/geometry/README.md) links the written
  results and reproducible checks. The [95 percent theorem](research/geometry/transfer.md#what-this-means-for-a-95-percent-confidence-set)
  characterizes attainable confidence diameter rates for real targets
  under the stated compactness, covering and oscillation assumptions.
  The [proof audit](research/geometry/transfer-audit.md) predates the
  [Tukey and beta procedures](research/geometry/endpoint-examples.md).
  These are research implementations. Package fitting and `confint`
  are unchanged. The [roadmap](roadmap/2026-12-14-intrinsic-geometry.md)
  keeps the beta width question and other deferred work.
- **CI and machines.** GitHub Actions run only on manual dispatch since
  2026-11-06 (quota spent), so there is no macOS or Windows result for later
  merges. Second compiler and platform not run.
- Nothing from this tree is published to CRAN; the last CRAN release is tag
  `v1.5.0`. Since 2026-12-13 the only working branch is `main`, which is also
  GitHub's default branch (the old `master` and the `cpp-core` backup branch
  were folded into it).

## Decisions for Jonas

- Whether and when to push or publish (AGENTS.md: never without an
  explicit request).
- GitHub issues #52 and #7: every density listed there is now
  implemented; the boxes can be ticked (not edited from here).
- Upstream reports for the extraDistr and actuar defects in
  `dev/KNOWN_ISSUES.md`. Ready-to-post drafts with verified reproducers:
  `dev/research/upstream/extraDistr.md` (12 grouped issues; extraDistr
  1.10.0.5) and `dev/research/upstream/actuar.md` (7 issues; actuar 3.3.7),
  checked by `dev/research/upstream/verify.R` (output in `verify.out`). The
  extraDistr maintainer has been unresponsive; a draft actuar patch for
  `dpoisinvgauss` is in `dev/research/evaluations/2026-10-29-pig/`. Nothing has
  been posted.
- Parameter rules (R1–R8, amendments A1–A7 adopted):
  `dev/roadmap/2026-10-29-parameter-rules.md`.
  - Done: P0 (existence analysis, `dev/research/evaluations/2026-10-29-p0-summary.md`),
    P1 (schema, required defaults, conformance test; TASK-80), P2 (holds,
    ten group jobs; TASK-81; reports `dev/research/evaluations/2026-10-29-p2-*-report.md`)
    and P3 (restrictions, closure, domains, failed-optimizer stops; four
    jobs; TASK-82; reports `dev/research/evaluations/2026-10-29-p3-*-report.md`),
    P4 (parametrization, TASK-83, `dev/research/evaluations/2026-10-29-p4-report.md`:
    scale for gamma, invexp, invweibull, llogis; hnorm, hcauchy, ht
    translated by `mu`; hyper and nhyper with `N`) and P2b (TASK-93,
    `dev/research/evaluations/2026-10-29-p2b-{skew,binom}-report.md`: all 24
    sstd/sged subsets, tbinom free size, cmb {prob, nu}). TASK-94 aligned
    the eight C++ d/p/q/r signatures with the P4 parameters.
  - TASK-97 (terra high, 2026-10-30) analysed the rest: reports
    `dev/research/evaluations/2026-10-30-holds-{bbinom,cmb,hyper}-report.md`.
  - Left: 11 `not-implemented` holds, and 60 `no-mle` entries:
    - bbinom {}, {alpha}, {beta} and cmb {}, {prob}, {nu} with free size.
      Held-beta bbinom has a proved finite maximizer, but its tail bound
      decays like 1/log N, too loose to search. The others lack a full
      list of limit faces and a tail bound: fixed-size two-point and
      point-mass faces, NB, Poisson, CMP and geometric limits, and
      mass escaping to infinity.
    - hyper {}, {k}, {m} and nhyper {}, {r}: the population can grow
      without bound; each needs a tail certificate against its binomial,
      Poisson or negative-binomial face. The finite grids (hyper {N},
      {m, N}; nhyper {N}, {m}, {m, r}, {m, N}) are implemented by exact
      enumeration (TASK-98). The four former `no-mle` labels were wrong:
      constant samples attain likelihood one.
  - P0b corrections are recorded in `dev/research/evaluations/2026-10-29-p0b.md`
    (P5) and in the TASK-97 reports.
  - P5 docs (TASK-84) are done: README_SCHEMA, CLAUDE.md,
    NEWS, `dev/research/ml-behaviour.tex`.
  - Refinement: the missing-coefficient message offers `NULL` even where
    estimating is unsupported (e.g. pareto2); derive that from `holds:`.
  - TASK-78.14: R7a endpoint closure and attained boundary parameters in
    every `dpqr.hpp` (pig shape 0 and ZINB size 0 done); NB size 0 in
    `special::dnbinom`; legacy `special/cmp.hpp` API; sstd/sged multistart
    gate (`core/multistart.hpp`).

## Coverage

The [discretized gamma uniqueness proof](research/evaluations/2026-12-13-dgamma-uniqueness.md)
settles TASK-278 for all samples, including arbitrary zero fractions. The
free fitter still uses its existing numerical checks.

The vector-parameter tier (`dcat`, `dmixpois`, `dmixnorm`) was dropped on
2026-10-30: out of scope (AGENTS.md, "Out of scope").

## Robustness

- TASK-85 and its leftovers (TASK-87) are done:
  - the binomial size search has no cap (a large-size cancellation bug
    was fixed);
  - GEV/Fréchet compare the k = n/2 tie case with the collapse face.

  Open: the zib/ztbinom size searches remain numerical (unimodality
  unproved).
- d/p/q accuracy at extreme parameters is unchecked outside the t/GED
  families, expweibull and gengamma: truth tables span about 0.1 to 10
  times each default. At large shapes, `shape*(log(x) - log(scale))`
  loses about `shape * eps * |log(scale)|`; against 60-digit mpmath at
  `scale = 1000`, `x = scale*(1 + 0.5/shape)`, Weibull's log density is
  off by 2.7e-9 at shape 1e8 and 1.5e-6 at 1e12, its upper log tail by
  4.4e-5 at 1e12, log-logistic and inverse Weibull by up to 9e-7 at 1e12.
  GEV and GPD near `xi = 0` are accurate. Audit and contract: TASK-189;
  Fréchet: TASK-187.
- TASK-77 (scale equivariance) is fixed: f9e1222, with
  `test_scale_equivariance.R`.
- TASK-75, cross-machine fragility, is done: golden tolerances follow
  each fitter's convergence tolerance (finite-difference BFGS fitters
  3e-5, about three times the observed drift), status fixtures have
  margin, and frozen quantiles compare at 1e-9. The simbox-only failures
  are gone (C++ and R, 2026-10-30).
- Performance (TASK-89, `dev/research/evaluations/2026-10-29-perf-report.md`):
  GB2 at n = 1e6 is now about 169 s (was 329 s); the remaining time is in
  the burr, invburr, betapr and trgamma seed fitters it calls.
  Bhattacharjee at n = 1000 is about 7 s, bounded by a long-double
  `erfc` in `bhatt/dpqr.hpp` (TASK-78's file).

## Write-up

- `dev/research/ml-behaviour.tex` (19 pages, TASK-90) now covers:
  - the 31 families added on 2026-10-29;
  - existence under holds and restrictions: the R5 mechanisms, a
    proposition that $c \ge 1$ is the weakest restriction excluding
    collapse for every $n$, R7a, R7, and the P0 counterexamples;
  - bugs B1–B8 and TASK-77;
  - the open mathematics.
- Failure gallery (TASK-91): `dev/research/failure-gallery.tex` (11 pages), ten
  phenomena, each with condition, reproducer, frequency and a profile
  figure (`dev/research/failure-gallery/fig*.R`).

## Code cleanup

- Done: test argument switches replaced by golden `fit_args` (P1); the
  `mlhnorm` special case removed (P3); actuar `dgumbel(x, alpha, scale)`
  equals `extraDistr::dgumbel(x, mu, sigma)` with alpha = mu, scale =
  sigma (`dev/research/upstream/dgumbel-mapping.md`). `bootstrapml` rebuilds a
  held `N` (checked in P4).

## Open mathematics (from the job reports)

Refreshed 2026-11-25 from the [claims ledger refresh](research/evaluations/2026-11-25-ledger-refresh-report.md) (TASK-281), which also lists the fitter changes the reports call for.

- **Free-size beta-binomial.** The [fixed-size theorem](research/evaluations/2026-12-13-bbinom-uniqueness.md)
  and [size bounds](research/evaluations/2026-12-13-bbinom-tails.md) reduce
  the search to finite comparisons. With both shapes free, unconditional
  comparison with the fitted negative-binomial face and the existence of
  nonconstant cross-size ties remain open. With beta held, the
  [first switch on (7,8,13)](research/evaluations/2026-12-14-bbinom-beta.md)
  has exactly two winners. Later switches remain to be enumerated.
- **Beta negative binomial.** At the [held-alpha crossing](research/evaluations/2026-12-13-bnbinom-swap.md#exactly-three-labeled-maxima-at-a-crossing)
  three labels give two winning laws. The [held-beta or held-size example](research/evaluations/2026-12-13-bnbinom-uniqueness.md)
  still needs a complete count. The [all-free search](research/evaluations/2026-12-13-bnbinom-search.md)
  proves a tie between different laws for real weights. The integer-sample
  question, general multiple-root isolation and exact height comparisons remain open.
- **Skellam (TASK-246).** Global ties for rational histograms need an exact equality example or a separation theorem for interior/interior and interior/Poisson competitors. Degenerate stationary roots and zero first and second face derivatives need higher-order tests. [Integer ties](research/evaluations/2026-11-25-skellam2-math-report.md#open) · [Degenerate certificates](research/evaluations/2026-11-25-skellam-math-report.md#open)
- **Slash.** The stationary-value criterion covers zero reciprocal sum, with examples of all three outcomes. A sample-only inequality or practical exact equality certificate for a general half tie remains open. [Open](research/evaluations/2026-11-25-slash-math-report.md#open)
- **Generalized beta (TASK-280 for faces).** The held-endpoint candidate face list is complete. Supply a signed held-`q` gamma neighborhood and higher-order bounds on the all-free cancellation seam. Resolve general finite/face equality and finite root cardinality. [Open](research/evaluations/2026-11-25-genbeta-limits-math-report.md#open) Separated finite power maxima are proved; simultaneous quadratic and quartic seam zeros need further expansion. [Outer power profiles](research/evaluations/2026-11-25-gbshape-math-report.md#open)
- **GB2, Feller–Pareto and generalized gamma (TASK-261).** Exhaust the outer profiles and isolate or compare roots on general inputs. For held-power GB2 and fixed-threshold Feller–Pareto, broad or nearly symmetric log samples, vanishing tail coefficients and exact finite/face ties remain outside the narrow-skew test. [Transfer](research/evaluations/2026-11-25-transfer-math-report.md#open) · [Held power](research/evaluations/2026-11-25-fpareto-math-report.md#open) The all-free GB2 power profile is not unimodal (exact trough), and generalized gamma has separated finite power maxima; balanced two-point generalized-gamma data have no finite MLE (dispatch: TASK-285). [Outer power profiles](research/evaluations/2026-11-25-gbshape-math-report.md#open)
- **Free threshold (TASK-268).** Most previously unsupported Pareto and beta masks now have existence decisions. The bounded fixed-scale/free-upper-tail-shape comparison needs an exact tie and degenerate-root procedure, plus a practical cover budget. A different closure for simultaneous zero/infinite beta endpoint factors would need its own definition. [Open](research/evaluations/2026-11-25-thresh-math-report.md#open)
- **Tukey lambda U branch.** The free-scale scalar isolator has explicit multiple-root and equal-junction witnesses. General exact multiple roots, finite critical-value ties and equality with the junction still need exact predicates. [Open](research/evaluations/2026-11-25-tlroot-math-report.md#open)
- **Tukey lambda fitted branch (TASK-259 for the cutoff).** Exact half-tie equality with the collapse value needs a critical-value comparison. Free shape needs a correlated location/scale bound or a quantitative modulus. General cardinality and nonuniform positive-dimensional sets remain open. [Open](research/evaluations/2026-11-25-tl-math-report.md#open) · [Follow-up](research/evaluations/2026-11-25-tlroot-math-report.md#open)
- **FKML GLD on the fitted square.** [Issue #114](https://github.com/JonasMoss/univariateML/issues/114) has a [standalone fitter and validation](research/fkml/README.md), [generic uniqueness proof](research/fkml/subsets.md) and written [mixed-rate](research/fkml/asymptotics.md) and [contact](research/fkml/contact.md) laws. Resolve arbitrary exact half-tie equalities and tighten interior-tie cutoffs and measured cover budgets. Secondary shape maxima are proved, including on the distinct pair. [Open](research/evaluations/2026-11-25-gld2-math-report.md#open)
- **FKML GLD outside the square.** Classify the full fixed-shape log-concavity locus and broader negative-shape escapes. For the separated extension, settle its tie boundary and whether a nonuniform GPD face can win alone. Moving two-endpoint mixed rates and held-parameter calibration outside DQM remain open. [Open](research/evaluations/2026-11-25-gld-math-report.md#open)
- **Student shape covers and translated half-t (TASK-257 for Student holds).** Resolve exact mode and face equalities, degenerate roots, moving-location subunit fixed-shape equality, asymmetric nuisance preconditioning and extreme public-coordinate restoration. Translated half-t with free location still needs isolation beyond the positive-gap certificate on its restricted domain. [Student](research/evaluations/2026-11-25-tcert-math-report.md#open) · [Half-t](research/evaluations/2026-11-25-uniq-cover-math-report.md#value-gap-covers)
- **Skew Student and skew GED (TASK-270).** Critical Student collapse and SGED held-width contact values are known. Uniform signed normal and half-face comparisons, moving exact half contacts, and practical joint skew/df or SGED near-contact covers remain open. [Open](research/evaluations/2026-11-25-sstdsged-math-report.md#open) · [Student variants](research/evaluations/2026-11-25-tcert-math-report.md#5-variants)
- **Azzalini skew-normal and two-piece normal (TASK-255 for flags).** Count roots at singular cells and clustered joins, compare accidental equal finite/face values, and verify whether any unrelated branch can tie a reflected pair. [Mathematics](research/evaluations/2026-11-25-sn-math-report.md#open) · [Reflected pairs](research/evaluations/2026-11-25-sn-ties-report.md#open)
- **Azzalini skew-t.** Validate the fixed-df collar and equality-layer comparisons. At free df, settle signed normal-tail dominance uniformly through cancellation and certify constrained half-t faces. [Open](research/evaluations/2026-11-25-sn-math-report.md#open)
- **Paralogistic and inverse paralogistic.** Exact real joint and held-scale ties refute universal uniqueness. An exact joint tie in binary64’s finite positive range, broader cheap singleton tests, and exact tie checks on represented inputs remain open. [Open](research/evaluations/2026-11-25-paralogis-math-report.md#open)
- **Burr, inverse Burr, shifted Burr, folded normal and Fréchet.** Free-shape comparisons still need universal root ordering or exhaustive strict exclusion against relevant faces. Fixed physical folded-normal location also needs its own profile proof. [Open](research/evaluations/2026-11-25-transfer-math-report.md#open)
- **Singleton provenance and typed sets (TASK-255, TASK-256).** Bound displaced Lomax roots, transport comparisons to original input, and count all GPD roots tied with the uniform in the exact example. Trace mixed held/fallback rows to their actual producers. [Open](research/evaluations/2026-11-25-uniq-cover-math-report.md#open)
- **Negative hypergeometric (TASK-98).** The inverse-sampling design with unknown population size remains unsupported.
- **Truncated binomial (TASK-279).** Exhaust the integer-size profile with free probability and prove the comparison with truncated Poisson, including equality.
- **Nonregular inference (TASK-269 for dispatch).** Prove localization and negligible optimization error for fitted endpoints, cusps, cones and singular charts. Resolve SGED named-mean holds, Tukey boundary faces, singular-ridge nuisance, transition calibration, refit failure atoms and post-limit selection. [Open](research/evaluations/2026-11-25-infer-math-report.md#open)

## Deferred families (roadmap)

[Useful density proposals](roadmap/2026-10-31-useful-density-proposals.md) banks
exponentiated Weibull, GIG, PGW, sinh–arcsinh and unified Prentice gamma, with
priorities and preliminary ML/dpqr risks. No implementation is underway.

Card: TASK-110.

`dev/roadmap/2026-10-29-classical-failure-families.md`: threshold
(three-parameter) Weibull, gamma and lognormal; skew-t; Prentice's
extended generalized gamma; Student t continued into Pearson type II.
