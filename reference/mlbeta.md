# Beta distribution maximum likelihood estimation

Uses `stat::nlm` to estimate the parameters of the Beta distribution.

## Usage

``` r
mlbeta(x, na.rm = FALSE, ...)
```

## Arguments

- x:

  a (non-empty) numeric vector of data values.

- na.rm:

  logical. Should missing values be removed?

- ...:

  Ignored.

## Value

`mlbeta` returns an object of [class](https://rdrr.io/r/base/class.html)
`univariateML`. This is a named numeric vector with maximum likelihood
estimates for `shape1` and `shape2` and the following attributes:

- `model`:

  The name of the model.

- `density`:

  The density associated with the estimates.

- `logLik`:

  The loglikelihood at the maximum.

- `support`:

  The support of the density.

- `n`:

  The number of observations.

- `call`:

  The call as captured my `match.call`

## Details

For the density function of the Beta distribution see
[Beta](https://rdrr.io/r/stats/Beta.html).

For `type`, the option `none` is fastest.

## References

Johnson, N. L., Kotz, S. and Balakrishnan, N. (1995) Continuous
Univariate Distributions, Volume 2, Chapter 25. Wiley, New York.

## See also

[Beta](https://rdrr.io/r/stats/Beta.html) for the Beta density,
[nlm](https://rdrr.io/r/stats/nlm.html) for the optimizer this function
uses.

## Examples

``` r
AIC(mlbeta(USArrests$Rape / 100))
#> [1] -98.78715
```
