# Symmetric q-Gaussian probability functions and fitter

The [family dossier](../../univariateML-cpp/include/cppunivariate/distributions/qgauss/README.md)
describes the implementation for [#131](https://github.com/JonasMoss/univariateML/issues/131).
The [skewed q-Gaussian](2026-11-11-skewed-q-gaussian.md) is a separate proposal.

The [literature review](../research/evaluations/2026-11-10-qgauss-lit-report.md)
and [theory report](../research/evaluations/2026-11-12-qgauss-theory-report.md)
establish the signed inverse degrees of freedom, the fitted shape domain
and the tests for nonexistence. The probability functions use the full
proper family and approach the normal from both sides.

The fitter supports all eight subsets of held coefficients. It handles
normal, uniform and Student members in the original three coordinates.
The [search bounds and reproducible checks](../research/evaluations/2026-12-27-qgauss-fit.md)
explain how it compares shape branches and when it can certify the result.
An incomplete global comparison leaves the estimate flagged. The dossier
records the inference regimes and the lack of numerical covariance support.
