# Validation guide

Use [Checks for a change](../COMPLETION.md#checks-for-a-change) to decide
which checks are required. This guide explains how to run and interpret them.

The checks below test specific inputs, not entire parameter spaces. A pass can
contain skips; inspect them and any permitted failures. Source and tolerances in
the linked code govern when they differ from a report. Mathematical proofs,
independent numerical comparisons, internal identities and regression fixtures
are different kinds of evidence.

| Check | Command | Kind of evidence | Runs in |
|---|---|---|---|
| [Ten recent families](recent-families/README.md) | `just recent-families`, add `--r` or `--wasm build/js/univariateML.mjs` | evidence inventory, hold patterns and targeted outcome checks | explicit |
| [Core diagnostic sweep](diagnostics.md) for the [included families](diagnostics-audit.cpp), holds and invalid or degenerate samples | `just cpp-test` | status and domain regression | monorepo dev/full |
| C++ fit goldens | `just cpp-test` | agreement with independent references where present, else regression | ordinary |
| C++ family cases: holds, limits, closed forms, score residuals | `just cpp-test` | internal identities; closed forms where derived | ordinary |
| C++ truth tables | `just cpp-test` | independent numerical, given the README density | ordinary |
| [d/p/q ulp distance to the truth tables](dpqr-ulp/README.md) (2026-12-22, before and after the accuracy pass) | see its README | independent numerical, tabulated points only | manual |
| [Beta tails and quantiles with two large shapes](beta-large/references.py) | references: see the script; test: `just cpp-test` | independent numerical, 24 points | ordinary |
| [Silent failures found and fixed in December 2026](silent-failures/README.md) | references: the scripts there; tests: `just cpp-test` | independent numerical, regression points and sweeps | ordinary |
| [Suprema for two and three observations](small-sample-suprema.py) behind the limit comparisons of vg, gh, sas and gk | `python3 dev/validation/small-sample-suprema.py`; tests: `just cpp-test` | independent numerical, one closed form | explicit |
| [Slash uniqueness derivative bounds](../research/evaluations/2026-12-29-slash-curvature.md) | `python3 dev/research/evaluations/2026-12-29-slash-curvature.py` | exact integer comparisons for the finite part of the proof | explicit |
| [Random d/p/q sweep](dpqr-sweep/README.md) of every base family; a clean run is not proof of accuracy | `just dpqr-sweep [--seed S --budget SECONDS] [family ...]` | random contradictions judged by a high-precision referee | ordinary, five minutes on one core |
| [Correctly rounded d/p/q of exp, weibull and logis](../research/evaluations/2026-12-22-rounded-dpqr.md), usable as an oracle | `just cpp-test` | written proofs; independent numerical | ordinary |
| C++ shared targets: BFGS, sampling, no-throw, CMP, tails | `just cpp-test` | internal identities, finite examples | ordinary |
| R golden regression, conformance | `just test` | independent reference comparisons; interface contracts | ordinary, tarball check |
| R generated d/p/q/r against truth tables | `just test` | independent numerical, given the README density | ordinary, tarball check |
| R reference values (fGarch, logitnorm, nakagami, sads) | `just test` | another implementation, with its own defects | ordinary, tarball check |
| R scale equivariance, restrictions, parameter infrastructure | `just test` | internal identities; contracts | ordinary (generator test: checkout only) |
| Codegen signature, control and example checks | `just gen` | contracts, not numerics | every regeneration |
| Self-contained R package | `just check-standalone` | self-containment under CRAN-like conditions | extended |
| Quality harness on stored golden estimates, including likelihood, score, observed information and eight starts | `just quality` | independent numerical comparisons without rerunning the fitter | extended, needs Python tools |
| Truth-table regeneration | `just dpqr-truth` | produces the oracle; rewrites tracked files | extended, needs Python tools |
| C++ export without R; assembly reproducibility | `dev/tools/` scripts | portability; reproducibility | extended |
| Existence, uniqueness and limit results | dossier `## Details`, [atlas and supplement](../research/existence-atlas/README.md), [board](../BOARD.md) | follow each claim to its proof | separate mathematical review |

From the repository root, keep temporary files in the worktree:

```sh
export TMPDIR="$PWD/build/tmp" XDG_RUNTIME_DIR="$PWD/build/tmp" JUST_TEMPDIR="$PWD/build/tmp"
mkdir -p "$TMPDIR" build/scratch
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
```

Fit the worker counts to the machine.
The [Justfile](../../Justfile) defines the recipes; the
[tier timing report](../research/evaluations/2026-10-31-test-tiers-report.md) records
the paired workload, counts and measured limitations. Targeted examples below
assume the build or generated package already exists. Family names in doctest
filters match case names, so inspect `--list-test-cases` before interpreting a
filtered run.

## Test tiers

`just test` and `just test-full` start four testthat workers.
`CMAKE_BUILD_PARALLEL_LEVEL` sets the jobs for compiling and for ctest, one by
default. Set
`JUST_TEMPDIR="$PWD/build/tmp"` as well as the temporary variables above.
`just regen` and `just test` disable pkgbuild's debug compiler flags;
regeneration recreates the generated source tree, preventing reuse of an old
`-O0` DLL. The workstation R compiler flags supply `-O2`; ccache remains active.
The local runner checks that the package DLL has been built before starting
testthat workers, which inherit a single make job each.

`UMVL_TEST_TIER=cran|dev|full` selects coverage. The common testthat helper
uses `cran` when `NOT_CRAN` is absent or false and `dev` otherwise;
`just test` explicitly defaults to `dev`, and `just test-full` selects `full`.
R rejects invalid tiers. CTest uses the value as a label filter, so check
the selected test count. R CMD check uses serial tests unless the caller
sets `TESTTHAT_PARALLEL=true`; local recipes use four testthat workers.
The package's `Config/testthat/start-first` field brings the costly test files
forward in the existing queue.
Edition 3 enables scheduling; the setup file retains edition 2 comparisons and
condition handling so the existing expectation contracts remain comparable.

| Tier | R workload | C++ ctest labels |
|---|---|---|
| `cran` | API, errors, faces, identities, frozen references, one golden fit per family; one deterministic truth parameter point and 2 value/1 quantile rows per group | `cran`: ordinary family/shared checks |
| `dev` | CRAN checks plus transformation/face/profile stress sweeps and conformance with none held, each single coefficient and all regular coefficients held; 3 deterministic truth points and 5 value/3 quantile rows | `dev`: ordinary family/shared checks |
| `full` | Every pre-tier expectation, exhaustive held subsets, all baseline truth points/rows, independent optimizer comparisons and large-sample replication | `full`: ordinary and expensive family shards |

All unlisted/new tests default to all tiers; use `skip_unless_tier("full")`
inside expensive test bodies, preserving inexpensive checks in the same file.
[Measured inventory](test-tier-inventory.csv) classifies every baseline test by
cost and purpose. Its measured labels retain their original names; retired-law
kernel tests now live in the modifier test files. Oracle comparisons and replication stress checks run in full;
Cheap API/identity/face checks remain in all tiers even in expensive family files.
The measured GB2/shifted-Pareto face sweeps, CMB profile grid and shared scale
transformation sweeps start in dev.
`UMVL_TEST_TIER=full just cpp-test` selects exhaustive C++ checks.
C++ source shards use complementary case filters for oracle, multistart and
replication/large-sample, exhaustive held-subset and slow-reference names;
full runs both. CTest runs selected expensive cases as separate shards within
their existing tiers. These shards share the same distribution executable and
precompiled headers. Audits (`quality`, no-long-double, standalone,
relations and truth regeneration) remain explicit commands.

## C++ tests

Both `just cpp-test` and `just cpp-test-no-long-double` compile every test
target with `-g -O2 -DNDEBUG` and GNU C++17, matching R's optimization,
assertion and language modes on GCC.
The latter disables extended intermediates and runs all ctest shards;
`UMVL_TEST_TIER=full just cpp-test` runs all shards in native precision.
The C++ truth checker evaluates every stored row in every tier; the R truth
checker samples rows in cran/dev and evaluates all rows in full.
For debugging, configure a separate CMake directory with
`-DCPPUNIV_TEST_OPTIMIZE=OFF` (and `-DBoost_INCLUDE_DIR=...` when needed),
then build and run ctest there. This switches every test target to `-g -O0`
with assertions enabled, without changing the default validation builds.
Test optimization flags are
private to the executables and do not affect header-only consumers.

`nice -n 10 just cpp-test` builds the family/shared binaries and monorepo diagnostic sweep, and runs the selected ctest shards. For a family, run, for example:

```sh
univariateML-cpp/build/tests/distribution_tests --test-case='exp*'
```

The [target list](../../univariateML-cpp/tests/CMakeLists.txt) globs all
family `test.cpp` files. A passing ctest target exits zero; doctest reports
cases, assertions, skips and any `may_fail` cases. Read the individual cases.

- Family fit goldens replay stored data and fit arguments from each
  `golden.json`. The samples are frozen fixtures (2026-11-07): `just goldens`
  only creates missing ones, and resampling one takes
  `UMVL_GOLDEN_IDS=<id> UMVL_GOLDEN_RESAMPLE=1`. Goldens carrying a
  `reference` block store independent 50-digit references from the README
  density ([reference.py](quality/reference.py), `just golden-reference`):
  damped Newton with a score and curvature check, closed forms for median and
  support endpoints, and exhaustive integer profiles with a finite range or
  an explicit tail bound. Every golden carries such a reference.
  Held and otherwise unrefined coefficients retain explicit reasons. Local
  score/curvature evidence, dossier uniqueness statements, and numerical
  eight-start oracle comparisons are recorded separately; numerical multistart
  agreement is not proof of global optimality. Laplace records the entire
  median interval and stores its midpoint, which is what the fitter returns.
  Shared [tolerances](../../univariateML-cpp/tests/test_support.hpp) measure
  default-fit coefficient error against these references, including native,
  double-intermediate and WASM observations. Wider allowances name the
  relevant stopping rule; they are empirical tolerances, not universal error
  bounds. See the [rollout report](../research/evaluations/2026-11-09-golden-ref-port-report.md)
  for measurements and their limits. Samples and fitting inputs remain frozen;
  do not regenerate them merely to make a test pass.
- Family cases also exercise held subsets, status and limit decisions,
  support, endpoints, analytic cases, independent optimizers and score
  residuals where implemented. For examples see [exp](../../univariateML-cpp/include/cppunivariate/distributions/exp/test.cpp),
  [gamma](../../univariateML-cpp/include/cppunivariate/distributions/gamma/test.cpp),
  [gb2](../../univariateML-cpp/include/cppunivariate/distributions/gb2/test.cpp),
  [sstd](../../univariateML-cpp/include/cppunivariate/distributions/sstd/test.cpp)
  and [hyper](../../univariateML-cpp/include/cppunivariate/distributions/hyper/test.cpp).
  A density integral or $p(q(p))$ is an internal identity; shared errors may
  cancel. A closed form can supply mathematical evidence only when its
  derivation and assumptions are established separately.
- The shared [truth consumer](../../univariateML-cpp/tests/test_support.hpp)
  compares log densities, both CDF tails and quantiles to `truth.json`;
  natural probabilities below its floor are omitted. Quantiles also accept
  oracle-provided brackets or adjacent lattice values. The C++, R and JS truth
  consumers also accept a finite continuous interior quantile that fails the
  existing forward rules when its own CDF, on the input's tail and scale,
  matches within relative `1e-12` (log inputs:
  `1e-12 * max(1, abs(input))`). The default tolerances
  allow binary64 arithmetic error; brackets handle representational ambiguity.
  The family call can override them. Two seeded parameter points receive
  empirical CDF checks with a five-binomial-standard-error allowance plus
  a finite-sample term. This is independent numerical evidence conditional
  on the declared density and route, not a proof of accuracy everywhere.
- The other [shared tests](../../univariateML-cpp/tests/) check BFGS on
  known objectives and gradient/reparameterization identities, RNG primitive
  support and moments, no-throw behavior on selected errors, CMP analytic
  submodels and high-precision fixtures, and tail arithmetic. Their test-local
  tolerances reflect the specific identity or numerical reference; absent a
  stated rationale, the original choice is unknown. Run one target with
  `ctest --test-dir univariateML-cpp/build -R '^tails_tests$' --output-on-failure`.
  These are finite examples, not universal error bounds or distributional tests.

## R tests and assembly

`nice -n 10 just test` regenerates the
package and runs testthat. To run one assembled family file after generation:

```sh
env NOT_CRAN=true UMVL_DISTRIBUTIONS_DIR="$PWD/univariateML-cpp/include/cppunivariate/distributions" PKG_BUILD_EXTRA_FLAGS=false Rscript -e 'options(pkg.build_extra_flags=FALSE); source("bindings/r/scripts/run_local_tests.R"); run_local_tests("univariateML-r", filter="dist-exp")'
```

Use `filter="golden_regression"`, `"conformance"`, `"generated-dpqr"`,
`"parameter_infrastructure"`, `"restricted"` or `"scale_equivariance"`
for a shared file. These loops generally cover all families and do not expose
a family selector. Testthat reports failures, warnings, skips and passes.
`run_local_tests()` also stops for failures outside `test_that()`, which
`stop_on_failure` misses. `just test-runner-check` tests this.

- [Golden regression](../../bindings/r/tests/testthat/test_golden_regression.R)
  compares the rerun fit with stored estimates and likelihood. Tolerances are
  family-specific where numerical search warrants them, with cross-machine
  evidence documented there and in the C++ helper. Agreement is regression
  evidence only.
- [Conformance](../../bindings/r/tests/testthat/test_conformance.R) checks
  adapter formals, required diagnostics and holdable subsets against metadata
  and one golden sample per family. A successful held fit must retain held
  coefficients and have finite output and likelihood no worse than the golden
  beyond a per-observation allowance for finite-difference stopping error.
  Declared structural hold exceptions or limit messages can explain an error.
  It does not establish existence or optimality for other data.
- [Generated d/p/q/r](../../bindings/r/tests/testthat/test-generated-dpqr.R)
  samples rows from the same truth tables, checks dispatch, both tails and
  quantiles, and checks seeded draws for repeatability, length, support and
  integrality. It omits stats-dispatched families and missing tables; the R
  sampler checks are not distributional accuracy tests. Its numerical tolerances
  mirror the C++ consumer. Family [reference comparisons](../../bindings/r/tests/testthat/helper-reference.R)
  use frozen `reference.json` values from fGarch, logitnorm, nakagami and
  sads, with case-specific tolerances and provenance in
  [reference_values.R](../../bindings/r/scripts/reference_values.R). Quantile
  comparisons allow more rounding drift than direct d/p values. These are
  independent implementation comparisons, subject to reference defects; see
  [the defect list](../research/upstream/defects.md). Regeneration requires those optional R
  packages and rewrites tracked fixtures.
- [Restricted fits](../../bindings/r/tests/testthat/test_restricted.R),
  [parameter infrastructure](../../bindings/r/tests/testthat/test_parameter_infrastructure.R),
  family R tests and other testthat files check specific interface contracts,
  restrictions, diagnostics, likelihood identities and examples. Synthetic
  generator checks require the repository sources. [Scale equivariance](../../bindings/r/tests/testthat/test_scale_equivariance.R)
  transforms seeded samples and held endpoints and compares pulled-back fits,
  likelihoods or errors; search tolerances account for finite-difference and
  profile variation. This identity can detect unit sensitivity, not prove
  numerical accuracy. The [special-function comparison](../../bindings/r/tests/testthat/test_special.R)
  uses Rmath on a fixed grid; its case tolerances are in the test, with no
  separate rationale recorded.
- `just gen` and `just regen` run the generation checks: [d/p/q/r signatures](../../bindings/r/scripts/codegen_dpqr.R)
  must match coefficient order and types, while [wrappers](../../bindings/r/scripts/codegen_wrappers.R)
  check controls, required/default arguments and examples; [metadata](../../bindings/r/scripts/codegen_metadata.R)
  checks expression and shift mappings. Pass means generation completes;
  signature compatibility does not establish numerical correctness. No
  family selector is provided.

`nice -n 10 just check-standalone` builds an R source
package and checks it with repository reads denied by Linux Landlock; see the
[script](../tools/r-standalone-check.sh). It unsets `NOT_CRAN`, uses installed
system and user R dependencies, and includes vignettes. `just check` instead
checks from the checkout without vignettes. The isolated check establishes
package self-containment under that environment, not dependency independence.
Under CRAN conditions [special.R](../../bindings/r/tests/testthat/test_special.R)
uses `skip_on_cran`; optional `sn` comparison skips if `{sn}` is absent. Some
repository-source tests skip if dossiers or codegen are unavailable. The
[step-5 record](../research/evaluations/2026-10-30-r-standalone-report.md)
identifies the actual skips in that run. The [assembly script](../../bindings/r/scripts/assemble_package.R)
parses each family and modifier truth table with the same JSON settings
as the tests and stores the complete lists together in an xz-compressed
`truth.rds`. The standalone check [compares every table](../tools/r-check-truth-bundle.R)
in the unpacked archive with the canonical JSON, including the set of keys.
To check just this step after `just regen`, run
`Rscript dev/tools/r-check-truth-bundle.R univariateML-r`. The checkout
override still reads each family's JSON directly.

### Structural hold checks

The [completion rule](../COMPLETION.md#no-mle-or-unsupported) determines
the public outcome. After `just regen` and `just js-build`, run the
regression from the repository root.

```sh
just hold-check
```

The [R](../../bindings/r/tests/testthat/test_structural_holds.R) and
[JavaScript](../../bindings/js/stop-test.mjs) tests replay every base hold exception on the
family's frozen sample, tied extrema and constant data, holding the
corresponding frozen coefficients. They check the typed stop and reason,
then reject empty and nonfinite data on the same hold set. JavaScript
checks both omitted and explicit `null` arguments.
The [Python test](../tools/test_regimes.py) independently checks the original endpoint
regimes from [#173](https://github.com/JonasMoss/univariateML/issues/173)
so a deleted declaration cannot silently narrow both sweeps. These examples
test dispatch. The mathematical claim still needs its proof.

## Extended numerical audits

- `nice -n 10 just quality exp` runs one family;
  omit `exp` for all. [check.py](quality/harness/check.py) reads one golden
  sample, dossier metadata and the symbolic density, preferring a local
  `spec.py` when present. It recomputes likelihood with mpmath, differentiates
  with SymPy, checks positive observed Hessian and standardized score or
  one-sided boundary score, and compares with eight seeded SciPy
  Nelder–Mead/BFGS starts. It holds endpoints, integer and golden-held
  parameters; kinks are excluded from derivative checks. The likelihood and
  optimizer gap tolerances are numerical comparison thresholds, not error
  bounds; their original calibration is not documented. Results and skips
  are written to `build/quality/`; a family passes if no component fails,
  including when a component is skipped. The baseline skipped derivative and
  oracle checks for dunif, hyper, nhyper and unif, and derivatives for Laplace
  at its nonsmooth observation: see the [baseline](../research/evaluations/2026-10-30-migration-baseline.md).
  An observed Hessian here is not model Fisher information.
- `nice -n 10 just dpqr-truth exp` regenerates the tracked
  `exp/truth.json` and its audit status JSON; omit the id for all. Inspect both
  diffs. [truth.py](quality/truth.py),
  [truth_reference.py](quality/truth_reference.py) and family `truth.py`
  routes use mpmath, symbolic parsing, high-precision integration or controlled
  sums, normalization and derivative checks, tail inversion and binary64
  brackets. The historical interior/default/fitted grid is retained. Attained
  coefficient-domain bounds (inclusive brackets) are appended without the
  historical eight-point cap, including integer designs and dependent bounds.
  Dependent inclusive domains are projected to compatible values; routes may
  select a valid conditional submodel (CMP's geometric face, for example).
  GEV/GPD also explicitly cover the attained fit restriction `xi = -1`.
  Every point includes support endpoints, adjacent binary64 probes, both log
  tails, and quantile inputs at probabilities zero and one in both scales.
  Finite continuous endpoints use the declarative one-sided density limit;
  atomic count limits use exact closed-form masses, retaining the family's
  finite design endpoints and collapsing unbounded atomic supports. These are
  independent mathematical references,
  never C++ or R evaluations. One-coordinate faces do not exhaust their
  intersections or all possible endpoint density regimes.
  Tables contain a semantic input hash (`input_sha256`; see the
  [fingerprint policy](#truth-table-fingerprint-policy)), with timings
  confined to the audit output. They are byte-reproducible within the
  recorded Python environment. The boundary
  [report](../research/evaluations/2026-10-31-truth-boundaries-report.md)
  records per-family additions, exclusions and unresolved dpqr findings.
  Exact local `truth_exclusions` declarations retain known failing references
  in `excluded_values` / `excluded_quantiles`, with reasons, outside active
  checks. They change neither the oracle nor its tolerances. Complete unsupported
  laws are retained in `excluded_parameter_points`, with their parameters,
  normalization and full reference rows, so R consumers do not try to sample
  an unsupported member. The public default and fitted sampler points cannot
  be excluded. The positive-truncated Poisson/binomial zero-rate limits use
  this complete-law archive; ordinary zero-rate conditional representatives
  remain active.
  The [original methodology](../research/evaluations/2026-10-29-dpqr-truth/README.md)
  explains quadrature, omitted-tail and precision thresholds. That report's
  family failures and gaps are historical: later routes cover every family
  in the [baseline](../research/evaluations/2026-10-30-migration-baseline.md).
  Truth regeneration exits nonzero on gaps. Both this route and the quality
  harness derive from dossier log densities or local overrides: a shared
  formula error can pass both. Higher precision does not independently verify
  the model definition. Python dependencies, including optional mpmath, SciPy,
  SymPy, NumPy and PyYAML, are listed in [pyproject.toml](quality/pyproject.toml).
  Run their own tests with `env PYTHONPATH=dev/validation python3 -m unittest discover -s dev/validation/quality -p 'test_*.py'`.

For portability, `nice -n 10 bash dev/tools/standalone-export.sh`
exports the C++ tree, audits includes and builds/tests without R in PATH;
it requires Boost headers and has no family selector. The script uses a
private directory under the shared cache. `bash dev/tools/r-assembly-reproducibility.sh`
generates twice and diffs source content, excluding compiler
products; it does not prove reproducible tarball metadata. `python3 dev/tools/check_links.py`
checks local Markdown destinations and reports retired targets separately.
It skips section fragments and remote links. The [retirement list](retired-evaluations.txt)
explains how to recover historical files.
See the [C++ export](../research/evaluations/2026-10-30-cpp-standalone-report.md)
and [R assembly](../research/evaluations/2026-10-30-r-standalone-report.md) records.

## Truth-table fingerprint policy

`truth.json` carries `input_sha256`, a stale-table detector. It hashes the
table's own inputs: the dossier's log density, support, parameter specs and R
arguments, the golden estimates and sampler arguments, the family's `truth.py`
(and `spec.py` when used), and `GENERATOR_VERSION` in
[truth.py](quality/truth.py). It does not hash the shared generator sources
(`truth.py`, `density.py`, `truth_reference.py`), so editing shared code no
longer marks all tables stale.

Rules:

- Bump `GENERATOR_VERSION` by hand when a shared-code change alters any stored
  number, then regenerate the affected tables and refresh every fingerprint
  (`python3 -m quality.truth_metadata`, metadata only).
- A shared edit that changes numbers but forgets the bump is caught by
  regeneration: `RegenerationTests` in
  [test_truth_metadata.py](quality/test_truth_metadata.py) regenerates the
  small tables `exp` and `unif` and requires the serialized result to equal the
  stored file byte-for-byte. It runs in the full tier (`just truth-check`,
  a prerequisite of `just test-full`) because it takes minutes of mpmath time;
  the ordinary Python run skips it.
- Fingerprint currency (stored hash equals recomputed hash, every family
  folder has a table) is asserted for all tables without hard-coded counts.

Limit: two spot tables do not exercise every code path of the shared
generator, so a number-changing edit confined to, say, a discrete-support
branch can pass the spot test. The version bump is the primary control; the
spot test is a net. Widen `SPOT_TABLES` when a shared change targets a path
those tables do not use, or regenerate the affected family and compare.

Alternatives considered:

1. Hash everything including shared sources (the previous policy). Always
   sound, but any comment edit marks every table stale and forces either a
   full regeneration (hours of mpmath) or a metadata-only refresh that carries
   no information, so the hash stops being trusted.
2. Hash only table inputs, with no version constant. Never stale from
   unrelated edits, but a number-changing shared edit goes unnoticed.
3. Table inputs plus a hand-bumped version, with a spot regeneration test
   (chosen). Cheap, a stale flag means something, and a forgotten bump has a
   backstop. Cost: relies on discipline and on the spot tables' coverage.
4. Regenerate and compare all tables in the full tier. Strongest, but costs
   hours on a shared machine; reserve it for releases or for the changes in 1.

## Interpreting fitting evidence

Existence is a property of a sample and parameter space. State the result
and unresolved conditions in the dossier's `## Details` and link the
[mathematical evidence](../COMPLETION.md#mathematical-results). A finite
candidate, optimizer convergence or a small score does not prove existence.
A proof of globality needs appropriate inequalities, bounds or exhaustive
finite enumeration. An eight-start oracle can expose a better candidate but
cannot rule out a missed mode, boundary or limit. The slow sweep has the same
limitation on a broader, finite sample collection.

Optimizer convergence is a termination property. Some failed solves are
accepted only when a finite free-coordinate total score passes the documented
residual gate; see [wrapper failure handling](diagnostics.md#wrapper-failure-handling-rule-r6). This is a local
stationarity check, not a maximum or global certificate. The symbolic quality
score is standardized using observed curvature and is a different check.
Numerical accuracy is supported at tested points by independent comparisons,
closed-form cases and bounded routes; goldens alone establish stability.
Consistency is an asymptotic statistical property under stated assumptions;
none of these checks establishes it. Runtime is measured on a stated workload
and machine, not implied by accuracy or convergence.

## Known gaps

- Quality skips endpoint, integer and held coordinates, and some complete
  derivative/oracle checks as described above. The eight-start fit is limited
  to the one golden dataset. An independent global oracle over all free subsets
  and samples does not exist; [fitter inventory](../research/evaluations/2026-10-30-fitter-inventory.md)
  records further unknowns and uncertified searches.
- Truth tables vary up to eight historical points plus the README default,
  often holding
  design, integer and endpoints fixed; later coordinates can get little
  variation. Even with a table for every family, regions between grid points
  and attained parameter boundaries without dedicated closed-form cases remain
  unchecked. Compare [truth generator](quality/truth.py) with each family
  `test.cpp`; a table's endpoint observations are not a boundary-parameter grid.
  The [reviewed baseline inventory](../research/evaluations/2026-10-30-migration-baseline.md)
  found only quantile-endpoint evidence for, for example, fatigue and hnorm,
  and fitter-only closed forms for `mlpois(x, zero="inflated")` and `mlpois(x, zero="truncated")`. Those categories do not
  establish density closure at their boundaries.
- Holds are generically exercised on golden data only.
- Sampler checks use two parameter points and selected body CDF thresholds;
  tail probabilities, dependence between draws and rare errors have weak or
  no coverage. R checks use only 32 draws per point for support/repeatability.
- CRAN skips the Rmath special-function comparison; optional `{sn}` and
  missing repository data cause the skips above. Inference coverage and test
  calibration are separate gaps; see the [inference plan](../roadmap/2026-10-30-inference-and-dqm.md).

## Run record

Record: source commit and any working-tree changes; exact commands; OS,
compiler, R, Boost/BH and Python with mpmath/SciPy versions; seeds and workloads;
tolerances and their code definitions; results including failures, permitted
failures, skips and missing coverage. Record whether references and fixtures
were regenerated and their diffs. Dated [evaluation reports](../research/evaluations/)
are historical evidence for their tested revisions, not live coverage claims.

## Platforms last checked

On 2026-12-22 and 23, Linux x86-64 only (Ubuntu 24.04, g++ 13.3.0), issue 116:

- **C++ with Boost 1.87.0:** the full ctest suite passes with 80-bit
  intermediates and with `BOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS`.
- **R 4.3.3, Rcpp 1.0.12, BH 1.87.0-1:** `just regen` works and the full R tier
  passes (68,697 passed, one skipped).
- **WebAssembly, Emscripten 6.0.13, BH 1.93.0-1, Node 22.24.0:** 612 of 612 tests
  pass. The 288,959 truth checks passed on `a34204873`.
- **Exhausted series and roots:** with iteration caps forced down to 3 and 12,
  Boost 1.87 reports every exhausted cap that 1.83 reports. Neither reports
  `tgamma_small_upper_part`, which stops ten terms before the cap that is
  checked. That should not matter at the default cap.

The three suites used the sources of `d1fde79d5`. Not run: macOS,
Windows, ARM, clang, `R CMD check`, and the site and browser checks.

Ubuntu's `r-cran-bh` contains no headers, and R then falls back to the system
Boost, so record the Boost version and not only BH's. Ubuntu's `just` 1.21 cannot
parse the Justfile.

## GitHub Actions CI

All three workflows run on manual dispatch only since 2026-11-06, because the
Actions quota was spent. Validation runs locally. The workflows have read-only repository permissions, cancel superseded runs of the same
workflow/ref, and publish no package or website. They do not compute coverage
percentages or replace the independent numerical and inference audits above.

- [core](../../.github/workflows/core.yaml): standalone optimized CMake build and
  full ctest labels on Ubuntu 24.04/GCC, macOS 15 **arm64**/Apple Clang and
  Windows 2022/MinGW UCRT64 GCC (not MSVC: the test build uses GCC-style flags).
  Boost 1.87.0 is downloaded with SHA256 verification and cached; compiler caches
  are partitioned by OS/architecture. No R is involved. This tests finite core
  cases, not all parameter values or other compilers/architectures.
- [r-check](../../.github/workflows/r-check.yaml): R release and r-lib dependency
  caching on those three operating systems; portable assembly equivalent to
  `just regen`, source build including vignettes/manual, and
  `R CMD check --as-cran` via rcmdcheck. Errors and warnings fail; notes remain
  visible in logs. The check uses the CRAN test tier, not the full oracle suite.
  The workflow retains check logs, golden drift and environment records for
  14 days, including on failure. Source tarballs stay on the runner.
  It does not test old R releases, R-devel or CRAN's infrastructure.
- [site](../../.github/workflows/site.yaml): Ubuntu, Emscripten 6.0.13 (matching
  the workstation), locked npm dependencies and Node 22.23.4; `just js-build`,
  `just js-test`, `just site-check`. Caches cover SDK downloads, npm downloads and
  `node_modules`. Python PyYAML/SymPy and R's BH are build dependencies. This
  installs Playwright's Chromium headless shell for the mandatory inference and
  theory browser checks, and supplies BH's header path to the standalone snippet
  compiler. It checks generated WebAssembly, static structure and those browser
  paths, not comprehensive accessibility, other browsers or deployment.

Before the R check, the golden regression file runs separately with
`UMVL_GOLDEN_DRIFT_FILE` set to a CSV path. Its ordinary assertions and tolerances
remain enabled. The CSV contains each family's maximum componentwise relative
error across estimates and log likelihood, plus its assertion tolerance; zero
references use absolute error, equal signed infinities count as zero, and
nonfinite mismatches count as infinity. This metric differs from testthat's
vector comparison and must not be read as its pass/fail criterion. These are
finite-sample comparisons with independent references, not universal accuracy bounds. Fit
errors may leave a partial CSV; the reporting runner requires one row per golden.

The portable scripts in [.github/scripts](../../.github/scripts/) are also local
entry points: `Rscript .github/scripts/assemble.R`, then
`Rscript .github/scripts/golden-drift.R` and `Rscript .github/scripts/r-check.R`.

## Recording evidence and decisions

For substantive algorithmic or numerical changes, update the canonical
distribution dossier or shared algorithm note and leave a reproducible check,
or name the concrete validation gap. Keep documentation proportional to
complexity: a formula, conditions and reference may suffice for a closed form.
An involved fitter needs its objective, profile or search structure,
initialization, convergence and failure behavior, boundary comparisons,
computational tradeoffs and unresolved guarantees.

Preserve the reasons for material choices and changes. Retain significant
rejected or reverted approaches when they explain the current design, with
dated decisions and links to commits, derivations, reproducers or benchmarks.
Recover lasting conclusions from existing reports into current documentation.
Git history keeps the original evidence; the [working rules](../../AGENTS.md#working-rules)
say what stays in the tree. Important findings must not exist only
in chat, task summaries, ignored build output or temporary files.

An apparent overlap with Boost or another implementation is not evidence that
custom code is redundant. Before replacing it, establish its contract, protected
cases, rationale and comparison evidence. Record unknown rationale as unknown.
Keep layout moves separate from changes to numerical behavior.

Use the [completion rules](../COMPLETION.md#keeping-evidence) for the run
record and for checking that a result remains reproducible after cleanup.

## Changed-family checks

`just test-changed [base]` defaults to `main` and includes
committed changes since the merge base, working-tree changes and untracked files.
`just test-changed origin/main --dry-run` explains selection without building.
Family folders in the core and common/R bindings select families with an
`mle.hpp`. Reverse literal header includes add dependent families transitively.
Check the selection for a probability-only dossier, whose front matter can
change generated bindings without selecting a fitter. Shared implementation,
generator, harness and build changes select all families and use the ordinary
recipes. Documentation outside dossiers selects nothing.

For a family selection, the runner incrementally builds the C++ distribution
binary and runs the selected tier's family ctest entries. It regenerates the R
package and runs those family files plus filtered golden, conformance, generated
d/p/q/r, scale-equivariance, frozen-model, diagnostics, input-check and restriction loops.
Hand-written cases within these shared files still run.
`UMVL_TEST_FAMILIES=id,id` supplies that filter to R and JS; unset means all.
JS runs selected generated family cases and retains the hand-written cross-family
regressions. JS registration groups run concurrently according to
`CMAKE_BUILD_PARALLEL_LEVEL` (default one), with one V8 pool thread per process.
`UMVL_TEST_NO_LONG_DOUBLE=1` or `--no-long-double` adds that C++ build.

This is an iteration shortcut, not merge validation. It never runs relations,
the site, independent quality oracles, or cross-family R files outside the
listed loops; a family-only selection also omits C++ shared targets. Include
relationships follow implementation headers; cross-family comparison tests that
include the umbrella header remain full-suite coverage. Follow the
[test protocol](../COMPLETION.md#checks-for-a-change) for family work,
shared changes and integration.

## Fitter log-likelihood seam

`seam-check.py` refits the frozen fit-audit datasets and the golden samples
through the current binding-neutral adapters, preserving their default controls.
It compares `logLik` with a compensated sum of scalar log densities at the
returned public coefficients. Disagreements beyond `1e-10 * max(1, |logLik|)`
receive independent mpmath evaluations at exact binary64 inputs, repeated at
higher precision. Closed-support comparisons use exact rational arithmetic.
A stopped fit is recorded separately; an audit timeout makes no existence claim.
Documented non-Lipschitz allowances require family-specific review of the saved
records; a positive seam discrepancy alone does not establish a fitter defect.

```sh
python3 dev/validation/seam-check.py \
  --output build/scratch/seam-check/all.jsonl
python3 dev/validation/seam-check.py --family beta,binom \
  --output build/scratch/seam-check/selected.jsonl
```

`--case INDEX` selects an archive record and `--golden FAMILY` selects a
golden sample. Repeat or combine the options to replay just those inputs.
`--timeout SECONDS` sets the audit guard and `--no-long-double` builds the
double-width variant.
JSONL records retain data, holds, returned coefficients, density sums and
independent attributions. Adjacent summary and provenance JSON record counts
and source identity. Each invocation regenerates the requested output from
computed and matching cached probes. `--jobs N` uses one core
per worker, and `--no-cache` runs every probe again.
The frozen input archive is
`dev/research/evaluations/2026-11-07-fit-audit-data/cases.json.gz`.
This is a finite regression census, not a proof over all data or hold values.

## Windows maths library

[`windows-libm.cpp`](windows-libm.cpp) and [`windows-libm.py`](windows-libm.py) compare
`core/libm.hpp` with mpmath for each Windows runtime version. The script
explains how to run Windows builds on Linux with Wine. The same setup runs the C++
tests, and reproduced all 13 failures of the Windows job.
R's toolchain takes more functions from MinGW than that setup does. To imitate it,
compile `mingw-w64-crt/math` of MinGW-w64 v11.0.1 and link it first with
`-Wl,--allow-multiple-definition`. This reproduced the `betapr` and `gh` failures
of the R package exactly, and both disappear with `libm::fma`.

## R without long double

[`r-no-long-double.R`](r-no-long-double.R) runs R tests on Linux with the number parser
that R has on arm64 macOS. Given the test sources under `bindings/r/`, it reproduces the 49
parsing failures of the macOS job in
[run 53117295022](https://github.com/JonasMoss/univariateML/actions/runs/53117295022), family by family;
the assembled tests pass. It imitates the parser only, not Apple's maths library.

## Fit snapshot

`fit-snapshot.py` records what every fitter returns on a fixed set of hard
inputs and judges nothing. It exists so that a refactor which must not change
any fit can be checked: take a snapshot before, one after, and compare
([consolidation plan](../design/consolidation.md), steps 3 and 4). It is not
evidence that any recorded result is right.

Inputs are deterministic: the frozen fit-audit archive (every hold subset,
$n$ from 2 to 12), each golden sample, seeded resamples of it ($n$ = 3 and 7),
and magnitude and tie classes built from fixed order statistics of the golden
sample (subnormal, tiny, huge, near-constant, wide spread, large offset, ties,
half ties, one, two and constant observations, and invalid samples: empty,
negative, zeros, NaN and infinite; integer and unit-interval families get
their own variants). `tie3` (`[q50, q50, q75]`, the well-scaled preimage of
near-constant under an affine or power-scale map) was appended on 2026-11-14
after every older class, so no older case changed. The classes use the default fit only; hold
subsets are covered by the archive. A class can violate a family's support or
a held design value, and the resulting stop is recorded like any other.

Each case goes through the binding-neutral adapter `umvl_binding::fit_<id>`
with default controls, compiled with the shipped flags (`-O2 -DNDEBUG`,
gnu++17), one executable per family. A record holds the estimates, log
likelihood, iterations and flags, or the stop's kind, model, bounds, candidates
and message. Doubles are hexadecimal floats, so comparison is exact.

```sh
nice -n 10 python3 dev/validation/fit-snapshot.py \
  --output build/snapshots/base --jobs 4
python3 dev/validation/fit-snapshot.py --diff build/snapshots/base build/snapshots/new
```

`--diff` and `--outcomes` take a snapshot directory or a stored
`snapshot.jsonl.gz`. `--family a,b` restricts the run, `--classes c,d` records only
those class cases (for example a newly added class), `--no-long-double` builds the double-only
variant, and `--ignore message` leaves reworded messages out of a comparison.
Parallel runs start families in descending measured CPU cost for each
precision and route mode. Merged records and provenance retain family order.
A case that uses more than `--cpu-limit` CPU seconds (default 300) is recorded
as `timeout`; this is an audit guard measured in CPU time, not a fitter
status, and such records need not repeat exactly. Finished families are kept
and skipped on a rerun while headers, bindings, goldens, archive and the script
are unchanged; `provenance.json` records the source hash, commit, compiler and
flags. The baselines of master `8a702cc2` (native and double-only, 13,754 cases each,
two native runs identical) are stored with the
[baseline report](../research/evaluations/2026-11-12-fit-snapshot-report.md).

For the four inputs expected by `just strict`, run the following from the
same checkout. Check provenance, nonempty case counts and matching keys
between the two precision modes for each pair before judging them.

```sh
python3 dev/validation/fit-snapshot.py --output build/snapshots/native
python3 dev/validation/fit-snapshot.py --output build/snapshots/double --no-long-double
python3 dev/validation/fit-snapshot.py --output build/snapshots/routes-native --modifier-routes
python3 dev/validation/fit-snapshot.py --output build/snapshots/routes-double --modifier-routes --no-long-double
just strict
```

Where an adapter reports the shared outcome
([consolidation plan](../design/consolidation.md), step 4), a record also
holds it, the family's raw status and whether the adapter overrode a core
success. `--outcomes DIR` lists the families that report an outcome on every
case, the raw statuses the inputs reached, and every case whose outcome
disagrees with the kind the adapter emitted; it exits nonzero on a
disagreement.

### Judging a snapshot (strict layer, first part)

`fit-judge.py` applies the checks that need no refit to one or two stored
snapshots: no case hits the CPU guard or crashes; an estimate has finite
coefficients and log likelihood (an infinite coefficient only where the caller
held it there) and returns held coefficients unchanged; empty, NaN and
infinite samples end in a plain error; the native and double-only builds end
in the same kind, except that the double-only build may refuse for conditioning
when its candidate agrees with the native estimate to `1e-8`; and, on the same archive data, a fit with fewer held
coefficients has a log likelihood at least that of a fit that holds more. The
last check is evidence against a claimed maximizer and needs no oracle. It
skips fits on a restriction boundary, whose parameter space is smaller, and
uses a relative margin of `1e-8`.

```sh
python3 dev/validation/fit-judge.py build/snapshots/native,build/snapshots/routes-native \
  build/snapshots/double,build/snapshots/routes-double
```

Each argument is one precision mode: snapshot directories or stored
`.jsonl.gz` files, comma-separated, here the families and the modifier routes
(`fit-snapshot.py --modifier-routes`). A route takes its inputs in the retired
family's coordinates, so a held window bound is not looked for among its
estimates.

Each supplied part must exist and contain cases. Case keys (family, source
and case) must be unique across the parts of one mode. For a paired run,
the two modes must use distinct files with identical keys, input fingerprints
and recorded inputs.
The judge checks precision labels when present, reports each mode's count
and refuses incomplete comparisons before updating the known list. For
targeted runs, supply matching subsets or just the native snapshot. Check
the requested scope separately, since both modes could omit the same cases.
Run `python3 dev/validation/test_fit_judge.py` for the input checks.

Failures are compared with `strict-known.json`: one not listed makes the run
fail; a listed one that passes is reported and removed with `--prune`. Adding
entries (`--add <card>`, `--match REGEX` to restrict, `--finding SLUG` to group
the entries of a new card) is a reviewed decision. Every strict script shares
the list (`strict_common.py`) and prunes only its own checks. Its first part was seeded on master
`423aea9b` (85 fitted families and the 16 modifier routes, 13,754 cases per
mode) with 21 entries: the 12 cases whose kind depends on the precision mode
(TASK-214.13); 3 nesting failures in each mode (nhyper twice, the free-size
binomial window once; all flagged uncertified, 3.5 to 10 log-likelihood units
below a fit that holds more) and the double-only EMG case that hits the CPU
guard (TASK-214.5); and cauchy returning a nonexistence stop for an empty
sample (TASK-214.3).

### Strict layer: checks with a density or a refinement

Four more checks judge the same snapshots with the same arguments, list and
ratchet. `just strict` runs them all. The first three read only the snapshot
and rebuild every input with `fit-snapshot.py`'s own `cases()`, verifying the
recorded input hash.

The density and seam probes reuse the first lambda passed to
`check_dpqr_truth` in each family's `test.cpp`. Run
`python3 dev/validation/test_density_adapters.py` to check coverage and
the expansion of local namespace aliases before compiling the probes.

- `fit-density.py` (`density`): every estimate's `logLik`, every limit stop's
  `limit_loglik` at its `limit_estimates` where the limit model has a C++
  density (a family or a modifier law), and every tie candidate's stated
  bounds, against the exact sum (`math.fsum`) of the C++ log density from
  `dpqr.hpp`, compiled in the snapshot's precision mode. A value passes when
  `|R - S| <= 1e-10 * max(1, |R|) + n * eps * sum|log f(x_i)|`: the accuracy
  contract's `logLik` tolerance plus a bound on the rounding of an `n`-term
  sum. Modifier routes use their law (`dtbinom`, `dtnorm`, `dtpois`, the
  zero-modified laws, and the zeta window's `zeta_window_eval`, which admits
  negative exponents), with unheld window bounds rebuilt from the data as the
  route does. Each failure of a dossier family carries an independent mpmath
  value at the exact binary64 inputs (`seam_reference.py`) saying whether the
  reported value or the density is off. Limit models without a C++ density
  (`unavailable:*`) are listed as not checked.
- `fit-consistency.py` (`phenomenon:<rule>`): the outcome kind and reason of
  the degenerate and invalid classes (empty, NaN, infinite, negative, zeros,
  one, two, constant, ties, half-ties, tie3, near-constant), checked against
  rules that hold for every family: an empty or non-finite sample ends in
  `failure(invalid-input)`; `one` and `constant` (the same value once and four
  times, whose likelihoods are powers of each other) end in the same kind and
  reason; observations with a finite C++ log likelihood at the golden
  coefficients never end in `invalid-input` or `invalid-argument`, nor in
  `unsupported` unless the sample is below a declared `existence.min_n`;
  observations beyond a support bound fixed by the held values, or on such a
  closed bound with zero density for every coefficient vector (a declared
  `endpoint_log_density` of `-Inf`, or else the SymPy limit of the dossier's
  `log_density`), end in `invalid-input`; constant data with free location and scale end in
  `nonexistence(unbounded)`; constant data with a free scale or rate never end
  in a numerical failure. The `flat-maximum` rule checks the hold-aware
  samples in [flat_maxima.py](flat_maxima.py) against their proved maximizer
  sets and log likelihoods. Singleton controls require `unique = TRUE`.
  Other cases require `unique = FALSE`, at least two distinct admissible
  candidate vectors in the set (hence of equal likelihood), and a nonempty
  outcome diagnostic. The all-zero negative hypergeometric cases also
  require certification. The rules adopted on 2026-11-14
  ([rule questions](../research/2026-11-14-strict-rule-questions.md)) read the
  dossiers' strict-layer keys under `existence` (validated by
  `existence_keys.py`): near-constant data never end in `no-convergence`,
  `evaluation` or a refusal, and in an equivariant family end like their
  well-scaled preimage `tie3` (or in `conditioning`); two observations end in
  the declared `two_point` outcome, in `unsupported` below a declared `min_n`,
  and never in a numerical failure when three or more coefficients are free;
  ties follow the declared collapse exponent (negative: unbounded, positive:
  not unbounded), and free location and scale without a declared exponent
  never give `nonexistence(unbounded)` on nonconstant data; a declared
  `strict_exceptions` entry fixes the outcome of its class. The declared
  equivariance maps are checked against the C++ density on every run;
  `equivariance.py` also checks them symbolically and at 35 digits on the
  dossier density. `--table FILE` writes the outcome table.
- `fit-refine.py` (`refine`): the accuracy contract. For every golden sample
  and a seeded sample of archive cases (at most ten all-free and ten
  one-held per family and route, drawn from the cases that are estimates in
  the stored baseline of `c167a975`), the returned estimate is refined at 50
  digits with the dossier's symbolic density by `quality/reference.py`
  (each case is handed to it as a golden in a shadow folder),
  falling back to Newton in coordinates scaled by each coefficient's size, at
  50, 100 or 200 digits, where `reference()` stops on scale alone. Separate
  profiles check triangular endpoints conditional on an endpoint mode, negative
  hypergeometric composition conditional on the population and stopping count,
  and the zero-modified binomial zero mass and positive-count probability conditional
  on size, with an exact size check in the identified constant-positive case. A free
  coefficient fails when `|theta_hat - theta_star| > 1e-10 * max(|theta_star|, s)`,
  `s` the fitted scale for a location, 1 for another coefficient that can be
  zero or change sign, 0 for a strictly positive one. References are cached
  in `strict-refine.jsonl.gz`, keyed by input, density source and fitted
  coordinates that define the profile. The `--cache-only` option (used by
  `just strict`) judges from the cache and lists cases without an entry.
  It derives work-budget exclusions from the current ledger and
  reports them as open. Cases with no independently checked coefficient,
  singular information, or an inapplicable series oracle are also open with
  a reason. Unexpected reference exceptions are listed by precision mode,
  family and case, and fail the checker separately from the fitter failure
  ratchet. Refilling the cache is a separate, budgeted run using
  `python3 dev/validation/fit-refine.py NATIVE DOUBLE --budget 450`.
  Use `run4` with `--jobs 4` for concurrent refinements of different families.
  Budget checks run before dispatch, so in-flight work can carry a parallel run
  past the global budget.
- `cert-replay.py` (`cert-replay:<comparison>`): certificate replay, step 8
  ([design](../design/certificate-replay.md)). For families whose certificate
  comparisons it knows, the script re-derives those comparisons from the
  returned coefficients and the data. It uses exact rational arithmetic,
  mpmath intervals, or high-precision numerical evaluation, as marked in
  the replay records. A comparison on the other side fails. An enclosure
  that contains the threshold gives an open comparison.
  The scalar cover replays include Lomax transfers, shifted Gompertz,
  discretized gamma, transformed gamma and its reciprocal, and Huber's
  epsilon profile. Use `--family` and `--case` to isolate a comparison.
  The output identifies the numerical special-function and nuisance-solve
  comparisons separately from interval evidence. When a snapshot lacks the
  held subset or the certificate evidence needed to reconstruct a claim,
  that scope is documented in the evaluation report.
  `build/strict/cert-replay.sqlite3` stores results keyed by the complete
  snapshot record, precision mode, replay and input-reconstruction sources,
  archive contents, and replay precision and budget. The script checks the
  rebuilt input digest on every run, including cache hits. When only one
  family's snapshot records change, the other families can reuse their results.
  In `--records` output, `seconds` measures each record's original computation.
- `strict-seam.py` (`seam`, `seam-open`) runs `seam-check.py` in each mode into
  `build/strict/seam/` and judges its records. A disagreement or a support
  violation fails. A fit from the archive or a golden sample without a
  terminal result after 30 s is retried once with the snapshot's 300 s guard
  and fails if it remains unresolved. Run
  `python3 dev/validation/test_strict_seam.py` to check selection and retries.
  `build/strict/seam.sqlite3` stores completed probes keyed by the individual
  input, the family's reference sources, the shared reference tools and the
  guard. The C++ probe key covers the compiler, flags and preprocessed source
  of its group, including system and transitive headers. A local header
  change invalidates groups that use it. Matching binaries can be reused
  across guard settings. Open fits and unresolved reference evaluations run
  again on the next invocation.

```sh
just strict                        # four workers, both modes including routes
just strict NATIVE DOUBLE           # comma-separated snapshot paths per mode
just strict NATIVE none 1           # one worker, native only
```

`just strict` exits nonzero on any failure outside `strict-known.json`. Its
third argument sets the worker count (default 4). Worker count only affects scheduling and the timing lines. To force
both checks to recompute without reading or writing their caches, run them
directly:

```sh
python3 dev/validation/cert-replay.py NATIVE DOUBLE --jobs 4 --no-cache
python3 dev/validation/strict-seam.py native double --jobs 4 --no-cache
```

The covers in `cert_replay_covers.py` have negative controls: false claims that
each replay must reject. Run them after changing that file:
[gpd, burr, dgamma, ht](../research/evaluations/2026-11-15-replay-covers-2-data/negative-controls.py) and
[paralogis, invparalogis, slash](../research/evaluations/2026-11-15-replay-covers-3-data/negative-controls.py).

The two SQLite files in `build/strict/` can be removed to reclaim their space.
The entries of these checks were seeded on the stored baselines of `c167a975`; the
[report](../research/evaluations/2026-11-13-strict-2-report.md) gives the
tolerances, the distributions behind them, the consistency table and the open
rule questions.

