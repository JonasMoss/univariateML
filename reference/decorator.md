# Decorate estimator

The decorator constructs an `ml***`. It first checks the input
arguments, then call the defined estimator (with elements `estimates`
and `logLik`), and the optional parameter `support`, then adds the
required attributes.

## Usage

``` r
decorator(name)
```

## Arguments

- name:

  Name of the `ml***` function.

## Value

The proper `ml***` function.
