# Validate email address

Validate email address

## Usage

``` r
validate(addr, deliverability = TRUE)
```

## Arguments

- addr:

  An email address.

- deliverability:

  Whether to check for deliverability (valid domain).

## Value

A `logical` indicating whether or not the address is valid.

## Examples

``` r
# A valid address.
validate("cran-sysadmin@r-project.org")
#> [1] TRUE
# An invalid address.
validate("help@this-domain-does-not-exist.com")
#> WARN    [2026-12-04 15:39:29.453778] * Email address doesn't have a valid domain.
#> [1] FALSE
```
