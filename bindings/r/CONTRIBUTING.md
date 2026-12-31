# Contributing to univariateML

Start with the [development guide](../../dev/README.md) and the
[completion rules](../../dev/COMPLETION.md). They explain how to build the
package and what evidence to provide for a proof, a new feature or a fix.
By contributing, you agree to follow the [code of conduct](CODE-OF-CONDUCT.md).

## Issues

Check [issues](https://github.com/JonasMoss/univariateML/issues) and
[pull requests](https://github.com/JonasMoss/univariateML/pulls) for related
work. For a bug, include the smallest example that reproduces it in a fresh
R session. Include the required packages, data and code, what you expected
and what happened. For a proposed estimator, explain what problem it solves
and which parameters users should be able to estimate or hold fixed.

## Pull requests

1. Make one focused change on a branch. Reference the issue and explain
   why the change helps. Keep unrelated cleanup separate.
2. Edit the sources under `bindings/r/` and the C++ family directories.
   Follow the existing style and [tidyverse conventions](https://style.tidyverse.org/)
   for R. Document new arguments and functions in the dossier or roxygen
   source. Run `just regen` from the repository root to build the generated
   package in `univariateML-r/`. Changes made directly there will be lost.
3. Include a regression test for a bug or new behavior. Use testthat for
   the R interface. Report the [checks you ran](../../dev/COMPLETION.md#checks-for-a-change)
   and their results, including any untested cases.
4. Push your branch and open a pull request. Discuss the changes with
   the maintainers. At least one member of the development team must
   review and approve the pull request before merge.

## Adding a distribution

Follow the [dossier schema and build steps](../../univariateML-cpp/include/cppunivariate/distributions/README_SCHEMA.md#adding-a-distribution).
The C++ core supplies the probability functions and fitting algorithms.
The [shared bindings](../common/distributions/) pass fitting results to R
and JavaScript. State whether the contribution covers probability functions,
a fitter or both. For a new algorithm, explain its mathematical basis and
provide a reproducible comparison for any claimed improvement.

## Acknowledgements

Adapted from the [contributing guide for cvcqv](https://github.com/MaaniBeigy/cvcqv/blob/master/CONTRIBUTING.md).
