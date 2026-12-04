# Create a message ID

Create a message ID

## Usage

``` r
message_id(domain = "mail.gmail.com")
```

## Arguments

- domain:

  Originating domain.

## Value

A message ID.

## Examples

``` r
message_id()
#> [1] "20261204151841-bABKKu3B84@mail.gmail.com"
message_id("example.com")
#> [1] "20261204151841-4nec1ZSGZG@example.com"
```
