# Extract raw email address

Strips the display name off an email address (if present).

## Usage

``` r
raw(addr)
```

## Arguments

- addr:

  An `address` object.

## Value

A raw email address.

## Examples

``` r
gerry <- as.address("Gerald <gerry@gmail.com>")
raw(gerry)
#> [1] "gerry@gmail.com"
```
