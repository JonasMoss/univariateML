# Reverse dependencies and the 2.0 package name

Tracked in [#128](https://github.com/JonasMoss/univariateML/issues/128).
The author will decide whether the breaking changes ship under
`univariateML` or as a separate package. The checks below compare the
same downstream source code with two installed builds.

## Comparison on December 30, 2026

The [R Observatory feed](https://github.com/r-observatory/cran-feed/releases/tag/v20261230-180753)
lists eight imports and two suggestions. All ten package names and
versions match the sources checked below. Direct access to the CRAN
index returned HTTP 403. Sources came from the corresponding
`cran/<package>` GitHub mirrors and matched their MD5 manifests.

Both runs used R 4.5.0 on Debian 13 x86-64. The development build was
`1.5.0.9000` at
[cec776300](https://github.com/JonasMoss/univariateML/commit/cec77630072e062465dd0297fd333e920bd56fef).
The unpacked archive at
[ef12d68b2](https://github.com/JonasMoss/univariateML/commit/ef12d68b2a4a568f4b79e45cba49164c1e4b9493)
has identical package code. Only the build timestamp, NEWS and two
test files that check GED warnings changed.

| Package | CRAN 1.5.0 | Development | Finding |
| --- | --- | --- | --- |
| ale 0.6.0 | 1 error | 1 error | The vignette needs ranger. Eight extra warnings in development concern skipped iterations |
| autogam 0.1.0 | OK | OK | No change detected |
| bifrost 0.2.3 | 1 error | 1 error | Both fail a bootstrap assertion. Only development rejects the expected Cauchy fit on constant data |
| EBcoBART 1.1.3 | OK | OK | No change detected |
| kdensity 2.0.0 | OK | Install error | During lazy loading, `get_density_and_support()` evaluates the internal name `core_dbeta` in kdensity |
| peppwR 0.1.0 | OK | OK | No change detected |
| piecenorms 1.1.0 | 1 note | 2 errors, 1 note | The example and 17 test assertions fail. The unchanged note concerns the declared minimum R version |
| RealSurvSim 1.0.0 | OK | OK | Uses the existing kdensity installation |
| rvinecopulib 1.0.0.1.0 | OK | 1 error | Two Rayleigh message checks and one binomial call without `size` fail |
| svines 0.3.0 | OK | 1 error | The bootstrap example passes a missing GEV shape to the support function. Both test suites pass |

The paired checks share installed dependencies, including kdensity for
RealSurvSim and rvinecopulib for svines. A successful direct check
does not establish that all indirect dependencies install from source
in a clean library. Suggested packages can be absent.

* Both initial svines checks stopped at a plot because ggraph was
  missing. The table uses the runs with ggraph 2.2.2 and ggforce 0.5.0,
  reusing each successful installation and its log with
  `R CMD check --library` and `--install=check:`.
* The initial bifrost runs skipped the constant-sample case because
  evd was missing. The table uses the reruns with evd 2.3.7.1 and
  phylolm 2.6.5. The Gumbel test at `test-shift-distributions.R:1672` gets
  four usable replicates instead of five on both versions. The extra
  failure is at line 1125 with `rep(2, 8)`. Both runs skip 139 tests.
* The initial ale runs lacked `dplyr::recode_values()` and Quarto.
  With dplyr 1.2.1, quarto 1.5.1 and Quarto CLI 1.11.10 both builds
  passed 630 assertions with 15 skips. The warning count rose from
  three to eleven. A serial replay with the testthat summary reporter
  identified eight skipped iterations in the binary outcome test
  (`test-ALEpDist.R:107`) due to missing 1D ALE values. Treat those
  warnings as a change even though no assertion failed. The other three
  warnings about test syntax occur on both builds.
  The only check error in both runs was rebuilding the vignette
  without ranger. A separate `tools::buildVignettes()` run succeeded
  on each build with ranger 0.18.0 and the four
  [cached objects referenced by the vignette](https://github.com/tripartio/ale/tree/9fc879ac1756d6e375beaf0a6ef03304bea2eff9/download)
  in the source package's `download/` directory.

### Local compatibility tests

Replacing the body of `.classify_sample` in `R/utilities.R` in a copy
of piecenorms with the following line cleared all 17 failing assertions
and the example error. Both builds then produced only the R version note.

```r
model_select(sample, potential_distrs, return = "all")$ml[[1L]]
```

The original code tries to recover an ID by removing a package prefix
and `::d` from the density label. Labels such as `core_dunif` and
`dpower` then reach `model_select()` as unknown IDs. The `ml` column
provides the ID on both versions.

For kdensity, a local change in `R/starts.R` kept the old code for
1.5.0. For the new metadata it resolved the exported fitter with
`getExportedValue("univariateML", paste0("ml", fun))` and evaluated
`dml(x, do.call(fitter, list(...)), log = log)` with named coefficients.
That allowed installation. Nine tests still failed. Returning gamma
`shape` and `rate = 1 / scale` from the start estimator and using
`stats::dgamma` for this start brought the failures down to five.
Two compare compiled leave-one-out estimates for Weibull and beta
against R fits. Three compare beta cross-validation scores.

In a final trial, `make_compiled_loo_parameters()` in `R/compiled.R`
used the start estimator on each leave-one-out sample for Weibull and
beta (IDs 5 and 6) on the development interface. It returned rows in
the compiled parameter order, with missing values on a fitting error.
The original kernel evaluation and tests were unchanged. Both package
checks passed, with 717 assertions on 1.5.0 and 764 on development.
This is a compatibility experiment. The effect on speed and the
coverage of additional starts still need review under #128.

The existing [bifrost](../research/evaluations/2026-11-25-revdep-pr-bifrost-report.md),
[rvinecopulib](../research/evaluations/2026-11-25-revdep-pr-rvinecopulib-report.md)
and [svines](../research/evaluations/2026-11-25-revdep-pr-svines-report.md)
investigations explain the statistical changes and give targeted
reproducers. Their patches still pass `git apply --check` on these
sources. Restoring the support type attribute fixed the Poisson
classification. The binomial adapter still needs a choice of known
trial count or explicit estimation with `size = NULL`. On constant
data neither a normal nor a Cauchy distribution with free scale has
an MLE. No changes were sent upstream.

### Package name

The recommendation for [#128](https://github.com/JonasMoss/univariateML/issues/128)
is to keep the existing name for a major version if the affected packages
can migrate together. Recheck kdensity first because it fails during
installation and RealSurvSim imports it. If coordination proves
impractical, a separate package would allow the interfaces to coexist.
The author decides the name and release timing.

## Reproducing the comparison

The snapshot's `feed.db` matched the SHA-256 published with the
[release](https://github.com/r-observatory/cran-feed/releases/tag/v20261230-180753).
To check the inventory against that database, run the following query.

```sql
SELECT rev_package, version, type
FROM reverse_dependencies JOIN packages ON name = rev_package
WHERE package = 'univariateML' AND is_archived = 0
ORDER BY rev_package;
```

Prepare separate R libraries with CRAN 1.5.0 and a development build
from this checkout. Set `R_LIBS` to a common library of downstream
dependencies. Include the CRAN builds of kdensity and rvinecopulib
needed by RealSurvSim and svines. Keep both univariateML libraries out
of that common directory. Use the same R installation for both runs.

```sh
just regen
mkdir -p "$work/candidate"
(cd "$work" && R CMD build "$repo/univariateML-r")
R CMD INSTALL -l "$work/candidate" "$work"/univariateML_1.5.0.9000.tar.gz
R_LIBS="$work/dependencies" bash dev/tools/r-revdeps.sh \
  "$work/baseline" "$work/candidate" "$work/results" "$work"/packages/*.tar.gz
```

Here `repo` is the checkout root and `work` is an absolute scratch path.
Put only the downstream source archives in `packages` and choose a fresh
results directory. The [driver](../tools/r-revdeps.sh) verifies the selected
installation, runs `R CMD check --no-manual` in separate directories with
`_R_CHECK_FORCE_SUGGESTS_=false`, and keeps both sets of logs next to
`results.tsv`. A nonzero exit after the table means at least one check
failed or was incomplete. Compare the errors and skips in both logs
before attributing a change to univariateML.

## Interfaces used by downstream packages

Source inventory from November 23. The December 30 feed confirms all ten
names and dependency types.

| Package | Field | What it calls |
|---|---|---|
| ale | Imports | `model_select(residuals)` with all models, `rml` |
| autogam | Imports | `model_select` |
| EBcoBART | Imports | `mlinvgamma` |
| kdensity | Imports | at its own build time (`R/starts.R`, top-level code): for each continuous family in `univariateML_metadata`, `estimator = mlX`, `density = eval(parse(text = meta$density))`, `support = meta$support$bounds` (the body-parsing path is a dead fallback for univariateML < 1.5) |
| peppwR | Imports | `model_select(x, models = short_name, na.rm = TRUE)`, `attr(fit, "model")`, `"logLik"` |
| piecenorms | Imports | `model_select(x, c("unif", "power", "norm", "lnorm", "weibull", "pareto", "exp"))` |
| RealSurvSim | Imports | `mlinvgamma`, `rml` |
| svines | Imports | `univariateML_metadata` (support `type` attribute "Z"/"R" to list families), `dml`/`pml`/`qml`, `mlnorm`, `mlstd`, `model_select`, `attr(, "logLik")`, `"model"` |
| bifrost | Suggests | `bootstrapml`, `model_select`, attributes `support`, `n`, `model`, `logLik`, `density` |
| rvinecopulib | Suggests | `univariateML_metadata[[paste0("ml", family)]]$support` and its `type` attribute, `dml`/`pml`/`qml`, `attr(, "model")` |

## Earlier checks

The [November 24 and 25 comparisons](https://github.com/JonasMoss/univariateML/blob/057702aa5e974ad418fd25218891d25fb18934dc/dev/roadmap/2026-11-23-revdep-and-package-name.md)
used R 4.6.1 at `3fe10413` and `19b2fb7b`. Restoring the support type
attribute cleared the svines test failures and two rvinecopulib test
failures. The svines bootstrap example remained sensitive to finite
differences across the fitted GEV support boundary.
