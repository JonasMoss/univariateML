# One-dimensional Newton–Raphson

One-dimensional Newton–Raphson

## Usage

``` r
newton_raphson_1d(f_over_df, param0, ...)
```

## Arguments

- f_over_df:

  The term f(x_0) / f'(x_0) in Newton–Raphson.

- param0:

  Starting parameter, typically from method of moments estimates.

- ...:

  Optional `iterlim` and `reltol` parameters.

## Value

Newton–Raphson estimate.
