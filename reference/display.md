# Extract display name

Extracts the display name from an email address.

## Usage

``` r
display(addr)
```

## Arguments

- addr:

  An `address` object.

## Value

The display name or `NA`.

## Examples

``` r
gerry <- as.address("Gerald <gerry@gmail.com>")
display(gerry)
#> [1] "Gerald"
```
