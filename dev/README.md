# Working with the development version

This checkout contains the C++ core, language bindings and mathematical
research. The [published R package](https://cran.r-project.org/package=univariateML)
has its own release schedule. The examples and proofs in the repository
describe the development version.

## What counts as finished?

Use the [completion rules](COMPLETION.md) to judge a claim or close a change.

| Question | Where to look |
|---|---|
| What is proved and implemented for this hold set? | [Regime table](REGIMES.md) or `just regimes --csv` |
| What is proved for these held parameters? | [Board](BOARD.md), [atlas and supplement](research/existence-atlas/README.md) |
| Can I fit this sample? | [Family dossiers](../univariateML-cpp/include/cppunivariate/distributions/), [declared capabilities](validation/capabilities.csv), [public outcomes](../bindings/r/R/outcomes.R) |
| Which checks apply and what ran? | [Required checks](COMPLETION.md#checks-for-a-change), [validation recipes](validation/README.md), evidence on the [issue](https://github.com/JonasMoss/univariateML/issues) |

## Build the R package

From the repository root, use [just](https://just.systems/), Python 3
with PyYAML, rsync and an R installation with a C++17 toolchain. Install
the R packages Rcpp, BH, yaml and roxygen2 for the build. The
[package metadata](../bindings/r/DESCRIPTION) lists additional dependencies
for tests and vignettes.

```sh
just regen
R CMD INSTALL univariateML-r
```

The [build recipes](../Justfile) generate `univariateML-r/` from the
[binding sources](../bindings/r/) and the distribution descriptions.
Make changes in those sources. The next regeneration replaces the generated
directory.

## Other interfaces

- [C++17](../univariateML-cpp/README.md) is header-only. Add
  `univariateML-cpp/include` to the include path and provide Boost.Math.
  Run `just cpp-test` from the repository root to test the core.
- [JavaScript and WebAssembly](../bindings/js/README.md) use the same core.
- [Python bindings](../bindings/python/README.md) are planned.

## Research and development

- [Correctly rounded MLEs](correct-rounding/README.md) · [Coverage](correct-rounding/coverage.md) · [Work plan](correct-rounding/roadmap.md)
- [Two binomial peaks](research/why-univariateML.md) · [The NIG shape triangle](research/nig-asymptotics.md) · [Paper material](research/paper/material.md) · [Uniform Wilks sets](research/uniform-wilks/README.md)
- [Asymptotics](research/asymptotics-coverage/README.md) · [Inference](research/geometry/README.md)
- [Lean setup](lean/README.md) · [Validation](validation/README.md) · [Engineering guide](../AGENTS.md)
- [Project status](STATUS.md) · [Roadmap](roadmap/README.md) · [Research archive](research/)
