# univariateML <img src="bindings/r/man/figures/logo.png" align="right" width="94" alt="univariateML logo" />

univariateML combines **statistical software** and **a library of proofs**
for maximum likelihood estimation in univariate models.

The R package and C++ library fit distributions by searching for global
maxima. The proofs address when estimates exist, when they are unique,
and how they behave as the sample grows.

The software fits **105 distribution families**, including the [FKML generalized lambda](univariateML-cpp/include/cppunivariate/distributions/fkml/README.md).
For **523 model configurations**, we have [proved in Lean](dev/research/existence-atlas/overview.md) when the
maximum exists and classified the ways it can fail to exist. Our
[asymptotics map](dev/research/asymptotics-coverage/README.md) covers **1,049 cases**, including data drawn from limiting distributions.

- Estimation: **[How hard can it be to fit a binomial?](dev/research/why-univariateML.md)**
- Asymptotics for normal inverse Gaussian: **[When the data are normal, how often does the normal win?](dev/research/nig-asymptotics.md)**
- [What counts as finished in the mathematics and the package?](dev/COMPLETION.md)

## Get started in R
```r
install.packages("univariateML")
```

[CRAN release](https://cran.r-project.org/package=univariateML) · [R examples](bindings/r/README.md#usage) · [Development version](dev/README.md) · [License](LICENSE.md)

univariateML began as an R package for maximum likelihood estimation, without a general guarantee that its numerical routines found the global maximum.
