# Print an address object

If display name is specifed as "Last, First" then the display name will
be quoted.

## Usage

``` r
# S3 method for class 'address'
print(x, ...)
```

## Arguments

- x:

  An `address` object.

- ...:

  Further arguments passed to or from other methods.

## Examples

``` r
gerry <- as.address("gerry@gmail.com")
print(gerry)
#> [1] "gerry@gmail.com"
```
