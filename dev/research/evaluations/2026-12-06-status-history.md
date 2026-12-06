# Status history: validation runs to 2026-11-27

Moved verbatim from the "Status" section of `dev/STATUS.md` on 2026-12-06,
when that page was cut down to the current state. Commit hashes and counts are
as recorded at the time; nothing here was re-run.

- Tests on master 810653f8 (workstation, GCC 15.2, 2026-11-16, after the
  2026-11-15 and 2026-11-16 merges: certificate replay, strict rules, face,
  margin and unique-flag fixes, step 5c jobs 1, 2a, 2b, equivariance
  batches A to F (TASK-214.42), near-constant maximizers and limits
  (TASK-214.39)): fresh fit snapshots of all four modes equal the stored
  [2026-11-15 baselines](2026-11-15-fit-snapshot-report.md)
  as patched after each merge (11905 cases in each of native and double,
  1950 in each route mode);
  `just strict` passes against `dev/validation/strict-known.json`;
  `just cpp-test` 110/110; `just cpp-test-no-long-double` 154/154;
  `just test` `[ FAIL 0 | WARN 29 | SKIP 157 | PASS 36337 ]` (the warnings
  are hyper/nhyper non-unique messages, TASK-214.45); `just test-full`
  (with `just truth-check`) `[ FAIL 0 | WARN 29 | SKIP 1 | PASS 65737 ]`;
  `just js-test` 586/586; `just relations` and `just site-check` green.
  The known list has 87 entries, each with a card.
  Not run: any second compiler or platform.
- Batch check of master 1252894e (2026-11-20, workstation, after step 5c
  jobs 2c, 2d and 3: [ctrl-c](2026-11-20-ctrl-c-report.md),
  [ctrl-d](2026-11-20-ctrl-d-report.md),
  [ctrl-r](2026-11-20-ctrl-r-report.md)): fresh snapshots
  of all four modes equal the patched baselines (0 differing cases);
  `just strict` passes after two updates in 23f4b523: the dweibull replay
  now checks the `tol = 1e-10` claims of job 2d (84 root records hold),
  the 8 burr refine entries are fixed and pruned, and fpareto archive
  001625 and 001628 (native numerical, double-only unresolved) are listed
  under TASK-214.13. The known list has 81 entries. The suites of that run
  were stopped to free CPU for the running jobs; ctrl-js (job 4, merged as
  bab2a84e) ran them on 1252894e plus its change: `just cpp-test` 110/110,
  `just cpp-test-no-long-double` 154/154, `just js-test` 587/587,
  `just site-check` green. R `just test-full` was not rerun on this batch.
- Batch check of master dda89f62 (2026-11-20, workstation, GCC 15.2, after
  step 5c job 4 ([ctrl-js](2026-11-20-ctrl-js-report.md)),
  [refine-fix](2026-11-20-refine-fix-report.md),
  [root-ulp](2026-11-20-root-ulp-report.md) and
  [route-acc](2026-11-20-route-acc-report.md)): fresh
  snapshots of all four modes differ from the stored baselines only as the job
  reports describe (rounding-level moves up to 1.9e-13 in 14 families and the
  limit payloads of betapr, fpareto, gb2; 23 tnorm route failures now
  certified estimates; tbinom 7325 a certified tpois limit), and the baselines
  were patched from them (b3f1e1ad). `just cpp-test` 110/110;
  `just cpp-test-no-long-double` 154/154; `just test-full`
  `[ FAIL 0 | WARN 29 | SKIP 1 | PASS 65782 ]`; `just js-test` 587/587;
  `just relations` and `just site-check` green. `just strict`: 50 known
  entries fixed (40 root widths, 6 nhyper/tbinom nesting, 4 pareto3 refine)
  and pruned; 4 new nesting entries list TASK-214.46 (a tnorm limit payload
  that predates the batch and became visible once the held-sd fits
  converged). The known list has 35 entries, each with a card.
- Batch check of master 66a1d9a7 (2026-11-21, workstation, GCC 15.2, after
  [ew-limits](2026-11-21-ew-limits-report.md),
  [test-refs](2026-11-21-test-refs-report.md),
  [tnorm-limit](2026-11-21-tnorm-limit-report.md) and
  [strict-par](2026-11-21-strict-par-report.md)): fresh
  snapshots differ from the stored baselines only as the reports describe
  (native and double: 20 expweibull records, 18 of them numerical stops that
  are now flagged uncertified limits, estimate moves up to 2.7e-15; each route
  mode: 19 tnorm truncated-exponential limit payloads re-solved, largest
  nonzero rate move 2.3e-4 at 7657, and 7779 now a certified limit), and the
  baselines were patched from them (3dcce713). `just strict` (four workers,
  cold cache, 77 min) passes; 8 known entries are fixed and pruned (the 4
  TASK-214.46 tnorm nesting entries and 4 expweibull near-constant and
  two-point entries of TASK-214.33), none new. `just cpp-test` 110/110;
  `just cpp-test-no-long-double` 154/154; `just test-full`
  `[ FAIL 0 | WARN 29 | SKIP 1 | PASS 65793 ]`; `just js-test` 587/587;
  `just relations` and `just site-check` green; `capabilities.csv` regenerated
  (expweibull limit count 3 to 5). The known list has 27 entries, each with a
  card.
- Batch check of master 10caef8e (2026-11-21, workstation, GCC 15.2, after
  [mode-kind](2026-11-21-mode-kind-report.md),
  [strict-33](2026-11-21-strict-33-report.md),
  [loose-tests](2026-11-21-loose-tests-report.md) and
  [gb2-acc](2026-11-21-gb2-acc-report.md); the first run
  in the memory-capped `umvl-work.slice`): fresh snapshots differ from the
  stored baselines only as the reports describe (168 native and 177
  double-only records in 15 families, per-family counts equal to the reports;
  about 60 fpareto/GB2 archive stops now estimates within 2.7e-12 of 100-digit
  references; outcome changes in bhatt, dgamma, snorm, st, gompertz, kumar,
  sgomp, gengamma, sstd; routes only a zinb iteration count), and the
  baselines were patched from them (9ac216ad). `just strict` (warm cache,
  10 min) passes; 23 known entries are fixed and pruned (all 11 of
  TASK-214.13, all 12 of TASK-214.33), none new. fit-refine's cached run
  lists 26 cases without a stored reference; a full refine run judged them
  too (3848 cases, no failure); why they are not stored is noted on
  TASK-214.48. `just cpp-test` 110/110; `just cpp-test-no-long-double`
  154/154; `just test-full` `[ FAIL 0 | WARN 29 | SKIP 1 | PASS 65854 ]`;
  `just js-test` 587/587; `just relations` and `just site-check` green. The
  known list has 4 entries (tlambda, TASK-214.17).
- Batch check of master 175d507d (2026-11-22, workstation, GCC 15.2, after
  [tlambda-ties](2026-11-21-tlambda-ties-report.md),
  [loose-2](2026-11-21-loose-2-report.md),
  [margin-2](2026-11-21-margin-2-report.md) and
  [speed-e](2026-11-21-speed-e-report.md)): fresh
  snapshots differ from the stored baselines only in 4 tlambda records per
  base mode (ties now `N:unbounded`, distinct pairs a certified uniform
  estimate) and one zinb route iteration count, and the baselines were
  patched from them (40e7d731). `just strict` passes with **no known entry
  left**: the 4 tlambda entries are fixed and pruned, none new. Its replay
  and seam caches were cold (speed-e changed modules in the replay key and
  the seam grouping), 75 min. `just cpp-test` 134/134 and
  `just cpp-test-no-long-double` 179/179 (speed-e registers expensive cases
  as their own tests; same cases and assertions); `just test-full`
  `[ FAIL 0 | WARN 29 | SKIP 1 | PASS 65860 ]`; `just js-test` 587/587;
  `just relations` and `just site-check` green.
- Batch check of master 89b214ed (2026-11-22/23, workstation, GCC 15.2, after
  [nhyper-zero](2026-11-22-nhyper-zero-report.md),
  [mod-gaps](2026-11-22-mod-gaps-report.md),
  render-fu (TASK-214.18), zero-unique (TASK-227), short-window (TASK-228),
  flat-cont, [qged-affine](2026-11-22-qged-affine-report.md)
  and flat-count): fresh snapshots differ in 56 records per base mode, all
  explained (hyper 29, nhyper 3, triang 7, sged 15, binom 1, cmb 1), plus
  112 new flat-maximum records per base mode and 53 per route mode; routes
  otherwise unchanged. Baselines patched (7ce38eb0). `just strict`:
  fit-consistency 70 known entries fixed and pruned (db70789a), none new;
  114 `phenomenon:flat-maximum` entries remain, all TASK-229 (flat maxima
  without a maximizer payload, mostly zero-modified and inflated count
  routes; the typed maximizer set fixes them). The certificate replay
  failed on new records only on the replay side (bbinom nothing held,
  cmb prob held at 1, cmp lambda held at 0, pig shape held at 0; fixed in
  049256a8, 7748 cases, none new). fit-refine still has pre-existing
  reference crashes (triang, zero-modified binom, nhyper, cmp, dgamma),
  TASK-232. `just cpp-test` 134/134; `just cpp-test-no-long-double`
  179/179; `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 66848 ]`;
  `just js-test` 588/588; `just relations` and `just site-check` green.
- Batch check of master 83ed77a9 (2026-11-23, workstation, GCC 15.2, after
  shift-payload (TASK-214.30),
  [refine-crash](2026-11-22-refine-crash-report.md)
  and [maxset-core](2026-11-22-maxset-core-report.md),
  typed maximizer sets part A): fresh snapshots differ only by the new
  nullable `maximizer_set` field, typed payloads on 25 pilot records per
  base mode, 11 unproved `unique = FALSE` now `NA` (fatigue 10, triang 1)
  and two new cauchy fixtures; no estimate, limit or kind changed.
  Baselines patched (33a473f4). `just strict` passes: 114 known
  (TASK-229, unchanged), none new; fit-refine judges 3274 with no
  reference exception (the 42 gpd references were refilled, 7cf212f8);
  cert-replay 7752 cases. `just cpp-test` 135/135;
  `just cpp-test-no-long-double` 180/180; `just test-full`
  `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 66915 ]`; `just js-test` 593/593;
  `just relations` and `just site-check` green.
- Batch check of master 2d3a806d (2026-11-23, workstation, GCC 15.2, after
  [maxset-cont](2026-11-23-maxset-cont-report.md) and
  [maxset-count](2026-11-23-maxset-count-report.md),
  typed maximizer sets part B): per base mode 122 records changed and 13
  new (typed payloads replacing legacy rows; `unique` FALSE -> NA for 26
  hyper swap fits, 18 of them also uncertified, the triang subnormal class
  and the bnbinom golden), routes 84 changed and 3 new; no estimate, limit
  or outcome kind changed. Baselines patched (789cfc68). `just strict`:
  all 114 TASK-229 entries pass, none new; **the known list is empty**
  (6b9d3b2c). `just cpp-test` 135/135; `just cpp-test-no-long-double`
  180/180; `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 66973 ]`;
  `just js-test` 593/593; `just relations` and `just site-check` green.
  The follow-up [maxset-legacy](2026-11-23-maxset-legacy-report.md)
  (f7cf7045, after this check) removes the legacy non-uniqueness path;
  its snapshots equal these baselines in all four modes and its own
  `just test-full` passed (67,025).
- Batch check of master a529330e (2026-11-24, workstation, GCC 15.2, after
  maxset-legacy and [payload-offsets](2026-11-23-payload-offsets-report.md),
  TASK-233): per base mode 150 fpareto/gb2 records gain face payloads in
  fields that were empty and 21 nonzero-threshold fixtures are new; routes
  unchanged; baselines patched (e807ef23). `just strict`: fit-density now
  evaluates face candidates and finds 66 findings that already existed
  (TASK-236, added to the known list, dd86aea1; 36 are uniform candidates whose
  support excludes observations); the pareto2 transfer rule did not know the
  shifted exponential at nonzero `min` (replay fixed). `just cpp-test`
  135/135; `just cpp-test-no-long-double` 180/180; `just test-full`
  `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67041 ]`; `just js-test` 593/593;
  `just relations` and `just site-check` green.
- Batch check of master 55463f6c (2026-11-24, workstation, GCC 15.2, after
  [cand-bounds](2026-11-24-cand-bounds-report.md),
  TASK-236): **one certified wrong outcome fixed**: GED class near-constant
  returned a certified Laplace-shape estimate (logLik 125.0623) though the
  uniform limit attains 126.8459 (the rounded midpoint fell on an endpoint
  and doubled the face width); it now returns the certified uniform limit.
  Otherwise candidate likelihoods and supports at their published
  coefficients: native 94, double 93 records; routes unchanged. Baselines
  patched (a9581049). `just strict`: all 66 TASK-236 entries pass, none
  new; the known list is empty again (9ea18e5e). `just cpp-test` 135/135;
  `just cpp-test-no-long-double` 180/180; `just test-full`
  `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67041 ]`; `just js-test` 593/593;
  `just relations` and `just site-check` green.
- Batch check of master c8381ffa (2026-11-24, workstation, GCC 15.2, after
  [ged-speed](2026-11-24-ged-speed-report.md), TASK-225,
  and [dblpareto](2026-11-24-dblpareto-report.md),
  TASK-235): 86 families. New family dblpareto (28 cases per base mode); 11
  gb2/fpareto double-Pareto escapes per base mode now carry dblpareto
  payloads (names only; outcome, certification and values unchanged); routes
  unchanged; the GED speed-up moves nothing. Baselines patched (61e8589f).
  `just strict`: nothing new, known list still empty. `just cpp-test`
  136/136; `just cpp-test-no-long-double` 181/181; `just test-full`
  `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67514 ]`; `just js-test` 599/599;
  `just relations` and `just site-check` green.
- Batch check of master c27bef30 (2026-11-24, workstation, GCC 15.2, after
  [claims inventory](2026-11-24-claims-inventory-report.md),
  TASK-237, and [label-fixes](2026-11-24-label-fixes-report.md),
  TASK-238): 25 records per base mode, all flags: Skellam joint interior
  estimates and near-face selections no longer certified by a likelihood gap
  (16 + 2), fatigue's analytic constant pair and six constant-sample
  lomax/invpareto/pareto2 exponential limits now certified; routes
  unchanged. Baselines patched (bc13fd40). `just strict`: the pareto2/
  invpareto transfer-flag replay rule still expected certified=false on
  constant samples (8 NEW, rule fixed); rerun clean, known list still empty.
  `just cpp-test` 136/136; `just cpp-test-no-long-double` 181/181;
  `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67528 ]`;
  `just js-test` 599/599; `just relations` and `just site-check` green.
- Batch check of master 19b2fb7b (2026-11-25, workstation, GCC 15.2, after
  [select-cond](2026-11-24-select-cond-report.md),
  TASK-239, the 1.x `attr(support, "type")` shim (68550caa), the
  cert-replay transfer-rule fix and the revdep PR proposals): no record moves
  in any snapshot mode. `just strict`: nothing new, known list still empty.
  `just cpp-test` 136/136; `just cpp-test-no-long-double` 181/181;
  `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67733 ]`;
  `just js-test` 599/599; `just relations` and `just site-check` green.
  Merged afterwards, documents only: five math reports of 2026-11-25
  ([transfers](2026-11-25-transfer-math-report.md),
  [uniqueness from certificates](2026-11-25-uniq-cover-math-report.md),
  [skew-normal](2026-11-25-sn-math-report.md),
  [Student t](2026-11-25-tcert-math-report.md),
  [Tukey lambda roots](2026-11-25-tlroot-math-report.md);
  TASK-249 to TASK-253) and the bifrost PR proposal (TASK-247).
- Batch check of master c02f9e81 plus 4c1e8658 (2026-11-25, workstation,
  GCC 15.2, after [uniq-na](2026-11-25-uniq-na-report.md)
  (TASK-255), sn-ties (TASK-254), wasm-leak (TASK-266), the Lean library and
  the day's math reports): the only snapshot changes are the intended
  `unique` TRUE to NA moves (native and double-only 1,222 each, modifier
  routes 337 each; checker `2026-11-25-uniq-na-data/compare.py`, 0
  unexpected). `just strict` first flagged the snorm singleton site changed
  by sn-ties after uniq-na branched; its TASK-254 exemption was updated
  (4c1e8658) and the rerun is clean. `just cpp-test` 136/136;
  `just cpp-test-no-long-double` 181/181; `just test-full`
  `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 67773 ]`; `just js-test` 601/601;
  `just relations` and `just site-check` green. Snapshot baselines
  refreshed from this run (2d89fd4a).
- Batch check of master a452bccb plus dc119bc3 (2026-11-27, workstation,
  GCC 15.2, two lanes on a temporary 12-slot pool, after the seven
  wrong-answer fixes TASK-330, 349, 363, 364, 365, 367, 368, the outcome
  fixes TASK-285, 299, 315, the Lean modules TASK-369 to 372 and the dossier
  wording pass TASK-320/296): the only snapshot moves are the intended ones,
  17 records in each ordinary mode (dgamma 14: 11 gain `unique = TRUE` from
  the curvature certificate, `ties`, `n7-s0` and `n7-s1` lose `certified`
  because the legacy likelihood comparison no longer certifies the free fit;
  nsbeta 3: corrected shapes, the near-constant class was 33% off) and none
  in the modifier-route modes. `just strict`: no failure outside the known
  list. `just cpp-test` 136/136; `just cpp-test-no-long-double` 181/181;
  `just test-full` `[ FAIL 0 | WARN 0 | SKIP 1 | PASS 68060 ]`;
  `just js-test` 601/601; `just relations` and `just site-check` green. The
  run regenerated `bindings/js/modifier-metadata.mjs` (stale zeta note,
  committed as dc119bc3).
- GitHub Actions run only on manual dispatch since 2026-11-06 (quota spent);
  there is no macOS or Windows result for anything merged after that date.
- simbox was unreachable on 2026-11-12 and 2026-11-13; the jobs of those
  days were validated on the workstation only. `dev/tools/simbox-test.sh <label> [tree]`
  runs the suite there when it is back.
- Known wrong answers on master: none listed by the strict layer; its known
  list is empty since 2026-11-24 (batches 15 to 17). Every `unique = FALSE` fit
  carries a typed maximizer set (rule `unique-false-needs-set`); fits whose
  maximizer count is not proved report `unique = NA` with candidates.
  Exception found 2026-11-25 (TASK-254): free sn and snorm fits report
  `unique = TRUE` on samples with an exact reflected global tie, e.g. sn on
  (-1, 0, 0, 0, 0, 0, 1) ([proof](2026-11-25-sn-math-report.md));
  fixed in a1b53b58. `confint` gives percentile intervals for uniform, Pareto
  and power endpoints that exclude the true endpoint by construction (zero
  coverage, [proof and simulations](2026-11-25-infer-math-report.md);
  confirmed on master; TASK-269). The seven certified wrong answers found on 2026-11-25 are fixed and
  validated in batch 20: binomial exact adjacent-size ties (TASK-330,
  9203f7bf), discrete Weibull refit at a rounded probability (TASK-349,
  6e25dfb8), log-gamma Jensen gap (TASK-363, 2ad515f3), Huber flat location
  interval (TASK-364, 952b9ef4), nonstandard beta far endpoint (TASK-365,
  66be68a8), Pareto IV/III distant threshold (TASK-367, 1f4be3b5) and
  discretized normal scale and subnormal location (TASK-368, 6f9bd655); see
  the 2026-11-26 job reports. Their route sweeps fixed further certified
  errors on the same families (dnorm adjacent cells, five Pareto IV hold
  masks, dweibull grid). Open,
  flagged rather than wrong: fpareto archive 001625/001628 end `unresolved`;
  they are now proved to have no finite MLE (inverse transformed-gamma limit,
  [report](2026-11-25-fpareto-math-report.md)), and the
  fitter change is a To Do card. The sged held-sd two-point location is solved
  in closed form since TASK-150.9
  ([check](2026-11-25-sstdsged-math-report.md)).
