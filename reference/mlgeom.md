# Geometric distribution maximum likelihood estimation

For the density function of the Geometric distribution see
[Geometric](https://rdrr.io/r/stats/Geometric.html).

## Usage

``` r
mlgeom(x, na.rm = FALSE, ...)
```

## Arguments

- x:

  a (non-empty) numeric vector of data values.

- na.rm:

  logical. Should missing values be removed?

- ...:

  not in use.

## Value

`mlgeom` returns an object of [class](https://rdrr.io/r/base/class.html)
`univariateML`. This is a named numeric vector with maximum likelihood
estimates for `prob` and the following attributes:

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

## References

Johnson, N. L., Kemp, A. W., & Kotz, S. (2005). Univariate Discrete
Distributions (3rd ed.). Wiley-Blackwell.

## See also

[Geometric](https://rdrr.io/r/stats/Geometric.html) for the density.

## Examples

``` r
mlgeom(corbet)
#> Maximum likelihood estimates for the Geometric model 
#>   prob  
#> 0.1316  
```
