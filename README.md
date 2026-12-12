# univariateML

**Working vision.** Given a sample and a univariate model, say where the
likelihood is largest and what evidence supports the answer. A fit can return
one maximizer or a set, identify a limiting distribution, or explain how the
likelihood becomes unbounded. When the computation is inconclusive, the result
should say how far it got. We call this *solid maximum likelihood*.

For example, with both negative-binomial parameters free and a positive sample
mean, a finite MLE exists exactly when the sample variance (divisor *n*)
exceeds the mean. Otherwise the supremum is approached at the Poisson model.
This is a fact about the observed counts. How often it happens under repeated
sampling, and which intervals are valid nearby, are further questions.

- [Working vision and structural review](dev/research/2026-12-12-working-vision.md)
- [Existence atlas by family and held coefficients](dev/research/existence-atlas/overview.md)
- [R package: usage and distribution catalog](bindings/r/README.md)
- [C++ library](univariateML-cpp/): public headers remain under `cppunivariate/`
- [JavaScript / WebAssembly binding](bindings/js/README.md)
- [Planned Python bindings](bindings/python/README.md)
- [Engineering and build guide](AGENTS.md)
- [Development records](dev/STATUS.md), [plans](dev/roadmap/README.md) and
  [research](dev/research/)

Install the published R package from CRAN:

```r
install.packages("univariateML")
```

Build the development R package from this checkout (R, Rcpp, BH and the
repository's development dependencies are required):

```sh
just regen
R CMD INSTALL univariateML-r
```

For C++ consumers, add `univariateML-cpp/include` to the include path and
provide Boost.Math. See [CMake configuration](univariateML-cpp/CMakeLists.txt)
and [tests](univariateML-cpp/tests/) for usage. Run `just cpp-test` to build
and test the core.

See [LICENSE.md](LICENSE.md) for licensing.
