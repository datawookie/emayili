# Add or query keywords of message.

Add or query keywords of message.

## Usage

``` r
keywords(msg, ..., append = FALSE)
```

## Arguments

- msg:

  A message object.

- ...:

  Keywords.

- append:

  Whether to append or replace keywords.

## Value

A message object or the comments of the message object (if `comments` is
`NULL`).

## See also

[`to`](https://datawookie.github.io/emayili/reference/addresses.md),
[`from`](https://datawookie.github.io/emayili/reference/addresses.md),
[`cc`](https://datawookie.github.io/emayili/reference/addresses.md),
[`bcc`](https://datawookie.github.io/emayili/reference/addresses.md) and
[`reply`](https://datawookie.github.io/emayili/reference/addresses.md)

## Examples

``` r
# Create a message and set the keywords.
envelope() %>% keywords("newsletter, marketing")
envelope() %>% keywords("newsletter", "marketing")
envelope() %>% keywords(c("newsletter", "marketing"))

# Retrieve the keywords for a message.
msg <- envelope() %>% keywords("newsletter, marketing")
keywords(msg)
#> [1] "newsletter, marketing"
```
