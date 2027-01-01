# Add or query subject of message.

Add or query subject of message.

## Usage

``` r
subject(
  msg,
  subject = NULL,
  prefix = NA,
  suffix = NA,
  interpolate = TRUE,
  .open = "{{",
  .close = "}}",
  .envir = NULL
)
```

## Arguments

- msg:

  A message object.

- subject:

  A subject for the message.

- prefix:

  A subject prefix.

- suffix:

  A subject suffix.

- interpolate:

  Whether or not to interpolate into input using
  [glue](https://glue.tidyverse.org/reference/glue.html).

- .open:

  The opening delimiter.

- .close:

  The closing delimiter.

- .envir:

  Environment used for `glue` interpolation. Defaults to
  [`parent.frame()`](https://rdrr.io/r/base/sys.parent.html).

## Value

A message object or the subject of the message object (if `subject` is
`NULL`).

## Details

The `prefix` and `suffix` can be used to add extra [subject
abbreviations](https://en.wikipedia.org/wiki/List_of_email_subject_abbreviations).
With `interpolate = TRUE`, expressions in the subject are evaluated as R
code. Use `interpolate = FALSE` for subject text received from others.

## See also

[`to`](https://datawookie.github.io/emayili/reference/addresses.md),
[`from`](https://datawookie.github.io/emayili/reference/addresses.md),
[`cc`](https://datawookie.github.io/emayili/reference/addresses.md),
[`bcc`](https://datawookie.github.io/emayili/reference/addresses.md) and
[`reply`](https://datawookie.github.io/emayili/reference/addresses.md)

## Examples

``` r
# Create a message and set the subject
msg <- envelope() %>% subject("Updated report")

# Retrieve the subject for a message
subject(msg)
#> [1] "Updated report"
#> attr(,"class")
#> [1] "encodable"
```
