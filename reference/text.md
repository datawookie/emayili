# Add a text body to a message.

Add `text/plain` content to a message.

## Usage

``` r
text(
  msg,
  content,
  disposition = "inline",
  charset = "utf-8",
  encoding = "7bit",
  language = FALSE,
  interpolate = TRUE,
  .open = "{{",
  .close = "}}",
  .envir = NULL
)
```

## Arguments

- msg:

  A message object.

- content:

  A string of message content.

- disposition:

  Should the content be displayed inline or as an attachment? Valid
  options are `"inline"` and `"attachment"`. If set to `NA` then will
  guess appropriate value.

- charset:

  What character set is used. Most often either `"UTF-8"` or
  `"ISO-8859-1"`.

- encoding:

  How content is transformed to ASCII. Options are `"7bit"`,
  `"quoted-printable"` and `"base64"`. Use `NA` or `NULL` for no (or
  "identity") encoding.

- language:

  Language of content. If `FALSE` then will not include language field.
  If `TRUE` then will attempt to auto-detect language. Otherwise will
  use the specified language.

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

A message object.

## Details

The `text/plain` format is described in [RFC
2646](https://www.rfc-editor.org/rfc/rfc2646.txt).

Uses [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html) to
evaluate expressions enclosed in brackets as R code.

## See also

[`html`](https://datawookie.github.io/emayili/reference/html.md),
[`render`](https://datawookie.github.io/emayili/reference/render.md)

## Examples

``` r
msg <- envelope() %>% text("Hello!")

# Using {glue} interpolation.
#
name <- "Alice"
msg <- envelope() %>% text("Hello {name}.")

print(msg, details = TRUE)
#> Date:                         Thu, 03 Dec 2026 11:58:32 GMT
#> X-Mailer:                     {emayili}-0.9.4
#> MIME-Version:                 1.0
#> Content-Type:                 text/plain; 
#>                               charset=utf-8; 
#>                               format=flowed
#> Content-Transfer-Encoding:    7bit
#> Content-MD5:                  57XDXVaQowq93ca6rVsFjg==
#> 
#> Hello {name}.

# Disable {glue} interpolation.
#
msg <- envelope() %>% text("This is a set: {1, 2, 3}.", interpolate = FALSE)
```
