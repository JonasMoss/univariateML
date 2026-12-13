# Logistic distribution maximum likelihood estimation

Calculates the estimates using `nlm` with an exponential transform of
the location parameter.

## Usage

``` r
mllogis(x, na.rm = FALSE, ...)
```

## Arguments

- x:

  a (non-empty) numeric vector of data values.

- na.rm:

  logical. Should missing values be removed?

- ...:

  currently affects nothing.

## Value

`mllogis` returns an object of
[class](https://rdrr.io/r/base/class.html) `univariateML`. This is a
named numeric vector with maximum likelihood estimates for `location`
and `scale` and the following attributes:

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

For the density function of the logistic distribution see
[Logistic](https://rdrr.io/r/stats/Logistic.html).

## References

Johnson, N. L., Kotz, S. and Balakrishnan, N. (1995) Continuous
Univariate Distributions, Volume 2, Chapter 23. Wiley, New York.

## See also

[Logistic](https://rdrr.io/r/stats/Logistic.html) for the Logistic
density, [nlm](https://rdrr.io/r/stats/nlm.html) for the optimizer this
function uses.

## Examples

``` r
mllogis(precip)
#> Maximum likelihood estimates for the Logistic model 
#> location     scale  
#>   35.638     7.737  
```
