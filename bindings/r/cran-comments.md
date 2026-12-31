# Development check for univariateML 1.5.0.9000

This is a preparation record for [#82](https://github.com/JonasMoss/univariateML/issues/82).
The author has yet to choose the release name and version. The
[migration notes](NEWS.md) describe the breaking changes.

## Linux check

The source archive built from
[ef12d68b2](https://github.com/JonasMoss/univariateML/commit/ef12d68b2a4a568f4b79e45cba49164c1e4b9493)
on December 30, 2026 was 4,839,602 bytes. All 121 bundled truth tables
matched the canonical JSON. The 16 replacement calls in NEWS ran
successfully against the installed package.

* Debian 13 x86-64, R 4.5.0, GCC 14.2, C++17 with `-O1`.
* `R CMD check --as-cran` with `UMVL_TEST_TIER=cran` and
  `R_RD4PDF=times,hyper`. The local TeX installation lacks Inconsolata.
  Both `_R_CHECK_CRAN_INCOMING_` and `_R_CHECK_CRAN_INCOMING_REMOTE_`
  were false, so CRAN incoming checks remain unverified.
* 0 errors, 0 warnings, 1 note. R could not verify the current time.
  The package tests had 34,391 passing assertions, 241 skips and no
  failures or warnings. Examples including `--run-donttest`, vignettes
  and both PDF and HTML manuals passed.
* The separate golden regression script passed 316 assertions across
  all 105 families in this environment.

## Installed help

The December 31 rebuild from
[ff07098f7](https://github.com/JonasMoss/univariateML/commit/ff07098f741e67af59e96dfe05f98c17a8dea417)
was 4,840,816 bytes. It replaced 331 checkout-relative links on 84 help
pages with GitHub links. All 188 distinct URLs map to files in the
checkout, and all 68 fragments were preserved. All 20 generator checks
passed. The parsed R wrappers were unchanged.

With the same Linux settings, `R CMD check --as-cran --no-tests` had
0 errors, 0 warnings and the same clock note. The CRAN-tier tests ran
separately against the rebuilt installation with 34,391 passing
assertions, 241 skips and no failures or warnings.

## Release decisions

* [#127](https://github.com/JonasMoss/univariateML/issues/127) tracks
  outstanding hosted failures, including native macOS arm64. The local
  Linux result does not establish cross-platform readiness.
* [#128](https://github.com/JonasMoss/univariateML/issues/128) tracks the
  [reverse-dependency comparison](../../dev/roadmap/2026-11-23-revdep-and-package-name.md)
  and the name decision. In particular, kdensity fails to install with
  this interface. RealSurvSim imports kdensity.
* The release archive will need a fresh check with incoming checks
  enabled once the author settles the release details in #82.
