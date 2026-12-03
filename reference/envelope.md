# Create a message.

Create a message.

## Usage

``` r
envelope(
  to = NULL,
  from = NULL,
  cc = NULL,
  bcc = NULL,
  reply = NULL,
  subject = NULL,
  id = NULL,
  importance = NULL,
  priority = NULL,
  text = NULL,
  html = NULL,
  encrypt = FALSE,
  sign = FALSE,
  public_key = FALSE
)
```

## Arguments

- to:

  See
  [`to()`](https://datawookie.github.io/emayili/reference/addresses.md).

- from:

  See
  [`from()`](https://datawookie.github.io/emayili/reference/addresses.md).

- cc:

  See
  [`cc()`](https://datawookie.github.io/emayili/reference/addresses.md).

- bcc:

  See
  [`bcc()`](https://datawookie.github.io/emayili/reference/addresses.md).

- reply:

  See
  [`reply()`](https://datawookie.github.io/emayili/reference/addresses.md).

- subject:

  See
  [`subject()`](https://datawookie.github.io/emayili/reference/subject.md).

- id:

  See [`id()`](https://datawookie.github.io/emayili/reference/id.md).

- importance:

  See
  [`importance()`](https://datawookie.github.io/emayili/reference/precedence.md).

- priority:

  See
  [`priority()`](https://datawookie.github.io/emayili/reference/precedence.md).

- text:

  See
  [`text()`](https://datawookie.github.io/emayili/reference/text.md).

- html:

  See
  [`html()`](https://datawookie.github.io/emayili/reference/html.md).

- encrypt:

  Whether to encrypt the message. If `TRUE` then the entire message will
  be encrypted using the private key of the sender.

- sign:

  Whether to sign the message. If `TRUE` then the entire message will be
  signed using the private key of the sender.

- public_key:

  Whether to attach a public key. If `TRUE` then the public key of the
  sender will be attached.

## Value

A message object.

## See also

[`subject()`](https://datawookie.github.io/emayili/reference/subject.md),
[`from()`](https://datawookie.github.io/emayili/reference/addresses.md),
[`to()`](https://datawookie.github.io/emayili/reference/addresses.md),
[`cc()`](https://datawookie.github.io/emayili/reference/addresses.md),
[`bcc()`](https://datawookie.github.io/emayili/reference/addresses.md),
[`reply()`](https://datawookie.github.io/emayili/reference/addresses.md)
and
[`encrypt()`](https://datawookie.github.io/emayili/reference/encrypt.md).

## Examples

``` r
# Create an (empty) message object.
#
msg <- envelope()

# Create a complete message object, specifying all available fields.
#
envelope(
  to = "bob@gmail.com",
  from = "craig@gmail.com",
  cc = "alex@gmail.com",
  bcc = "shannon@gmail.com",
  reply = "craig@yahoo.com",
  importance = "high",
  priority = "urgent",
  subject = "Hiya!",
  text = "Hi Bob, how are you?"
)
#> Date:                         Thu, 03 Dec 2026 11:58:26 GMT
#> X-Mailer:                     {emayili}-0.9.4
#> MIME-Version:                 1.0
#> To:                           bob@gmail.com
#> From:                         craig@gmail.com
#> Cc:                           alex@gmail.com
#> Reply-To:                     craig@yahoo.com
#> Subject:                      Hiya!
#> Importance:                   high
#> Priority:                     urgent
```
