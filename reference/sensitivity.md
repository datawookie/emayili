# Set or query message sensitivity

Manipulate the `Sensitivity` field as specified in [RFC
2156](https://www.rfc-editor.org/rfc/rfc2156.txt).

## Usage

``` r
sensitivity(msg, sensitivity = NULL)
```

## Arguments

- msg:

  A message object.

- sensitivity:

  Sensitivity level. One of `"personal"`, `"private"`, or
  `"company-confidential"`.

## Value

A message object.

## Examples

``` r
# Not sensitive.
envelope() %>%
  subject("Your daily dose of spam")

# Sensitive personal message.
envelope() %>%
  subject("The results from your test") %>%
  sensitivity("personal")

# Sensitive private message.
envelope() %>%
  subject("Your OTP (don't show this to anybody!") %>%
  sensitivity("private")

# Sensitive business message.
envelope() %>%
  subject("Top Secret Strategy Document") %>%
  sensitivity("company-confidential")
```
