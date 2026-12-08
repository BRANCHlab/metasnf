# Helper function for raising errors

Helper function for raising errors

## Usage

``` r
metasnf_error(..., env = 1)
```

## Arguments

- ...:

  Arbitrary number of strings to be pasted together into error message.

- env:

  Environment to evaluate expressions in.

## Value

Returns no value. Raises an error through cli::cli_abort.
