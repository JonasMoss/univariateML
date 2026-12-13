# Inverse Gamma distribution maximum likelihood estimation

Transforms the data and uses Newton-Raphson to estimate the parameters
of the Gamma distribution.

## Usage

``` r
mlinvgamma(x, na.rm = FALSE, ...)
```

## Arguments

- x:

  a (non-empty) numeric vector of data values.

- na.rm:

  logical. Should missing values be removed?

- ...:

  passed to [`mlgamma`](mlgamma.md).

## Value

A named numeric vector with maximum likelihood estimates for `alpha` and
`beta`.

## Details

For the density function of the inverse Gamma distribution see
[InvGamma](https://rdrr.io/pkg/extraDistr/man/InvGamma.html).

## References

Choi, S. C, and R. Wette. "Maximum likelihood estimation of the
parameters of the gamma distribution and their bias." Technometrics 11.4
(1969): 683-690.

Johnson, N. L., Kotz, S. and Balakrishnan, N. (1995) Continuous
Univariate Distributions, Volume 1, Chapter 17. Wiley, New York.

Witkovsky, V. (2001). "Computing the Distribution of a Linear
Combination of Inverted Gamma Variables". Kybernetika. 37 (1):
79\<U+2013\>90

## See also

[InvGamma](https://rdrr.io/pkg/extraDistr/man/InvGamma.html) for the
Inverse Gamma density.

## Examples

``` r
mlinvgamma(precip)
#> Maximum likelihood estimates for the InvGamma model 
#>  alpha    beta  
#>  3.074  80.971  
```
