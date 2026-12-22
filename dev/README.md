# Working with the development version

This checkout contains the C++ core, language bindings and mathematical
research. The [published R package](https://cran.r-project.org/package=univariateML)
has its own release schedule. The examples and proofs in the repository
describe the development version.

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
- [Two binomial peaks](research/why-univariateML.md) · [The NIG shape triangle](research/nig-asymptotics.md) · [Project vision](research/2026-12-12-working-vision.md)
- [The board: what is proved and what is left](BOARD.md) · [Existence and uniqueness](research/existence-atlas/overview.md) · [Asymptotics](research/asymptotics-coverage/README.md) · [Inference](research/geometry/README.md)
- [Lean setup](lean/README.md) · [Validation](validation/README.md) · [Engineering guide](../AGENTS.md)
- [Project status](STATUS.md) · [Roadmap](roadmap/README.md) · [Research archive](research/)
