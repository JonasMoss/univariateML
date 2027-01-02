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

## Why not just `fitdistr`?

On ordinary data it works well. On these two samples it returns a wrong answer without a warning.

**There is no estimate.** These counts vary less than a Poisson, so the negative
binomial likelihood keeps rising as `size` grows.

```r
x <- rep(2:9, c(2, 13, 12, 11, 5, 5, 1, 1))
MASS::fitdistr(x, "negative binomial")  # size = 287
mlnbinom(x)  # Error: the estimate does not exist. Use `mlpois` instead.
```

**There is one, but the search misses it.** The best Student t here has about 1.3 degrees of freedom.

```r
y <- c(-18.8, -18.4, -4:-1, 1:4, 18.4, 18.8)
MASS::fitdistr(y, "t")  # df = 48,  log likelihood -45.78
mllst(y)                # df = 1.3, log likelihood -45.59
```

`fitdistrplus` goes wrong on both too, with a warning only for the counts. These
fits use the development version of univariateML. [More samples, and SciPy](dev/research/software-comparison/README.md).

univariateML began as an R package for maximum likelihood estimation, without a general guarantee that its numerical routines found the global maximum.
