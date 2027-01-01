# Changelog

## emayili 0.9.5

- Prevent
  [`inreplyto()`](https://datawookie.github.io/emayili/reference/response.md)
  and
  [`references()`](https://datawookie.github.io/emayili/reference/response.md)
  from interpolating an existing subject a second time.
- Reject line breaks in header values when formatting mail, preventing
  header injection.
- Keep braces in error messages as literal text.

Thanks to F1Security Team HLML (<samdo@f1security.co.kr>) for reporting
these issues via email.

## emayili 0.9.4

CRAN release: 2026-12-03

- Updated documentation URLs, excluded roxygen templates from source
  builds, and declared the repository for the optional `gpg` dependency.
- Fixed address compliance checks with newer TRE regular expression
  engines.
- Moved shared MIME parameter documentation into an internal roxygen
  template.

## emayili 0.9.3

CRAN release: 2025-02-07

- Fixed `multipart/alternative` and `multipart/mixed` MIME contents so
  that various combinations of content are handled correctly (each of
  these either with or without an attachment):
  - text
  - HTML and
  - text and HTML (`multipart/alternative`).

## emayili 0.9.2

CRAN release: 2025-01-28

- Changed `multipart/mixed` to `multipart/alternative` as main content
  MIME type for messages with more than one piece of content.

## emayili 0.9.1

CRAN release: 2024-06-24

## emayili 0.9.0

## emayili 0.8.0

CRAN release: 2024-04-23

## emayili 0.7.18

CRAN release: 2023-08-30

## emayili 0.7.17

CRAN release: 2023-08-19

- Improve documentation of
  [`server()`](https://datawookie.github.io/emayili/reference/server.md).

## emayili 0.7.16

- Add `use_ssl` argument to
  [`server()`](https://datawookie.github.io/emayili/reference/server.md).

## emayili 0.7.15

CRAN release: 2023-03-08

- Consistent signatures for `before()` and `after()` generic functions.
- Added section about encryption in `README`.

## emayili 0.7.14

- Add subject prefix and suffix.
- Improve documentation for
  [`priority()`](https://datawookie.github.io/emayili/reference/precedence.md)
  and
  [`importance()`](https://datawookie.github.io/emayili/reference/precedence.md).

## emayili 0.7.13

CRAN release: 2022-11-27

- Add server support for ZeptoMail.

## emayili 0.7.12

- Add pre-commit hooks to enforce linting and style.

## emayili 0.7.11

CRAN release: 2022-08-17

- Improve handling of non-ASCII characters in markdown documents.

## emayili 0.7.10

CRAN release: 2022-04-28

- Remove
  [`normalise()`](https://datawookie.github.io/emayili/reference/normalise.md)
  example with challenging UTF-8 characters.

## emayili 0.7.9

CRAN release: 2022-04-06

- Handle multiple keys on keychain for sender.

## emayili 0.7.8

- Add normalise() and validate().

## emayili 0.7.7

- Add support for Mailfence SMTP.

## emayili 0.7.6

- Cater for non-ASCII characters in email address display name.
- Don’t include Bcc in headers.
- Add signature().
- Clean up whitespace in HTML.

## emayili 0.7.5

CRAN release: 2022-02-06

- More robust handling of addresses.
- Tweak indenting in headers.
- Quote display name differently for as.character() and print().
- Cater for “Last, First” in to(), cc() and bcc().

## emayili 0.7.4

- Render self-contained HTML from R Markdown.
- Add a Shiny demo app.
- Streamlined handling of CSS in HTML messages.
- Message templates.

## emayili 0.7.3

- Don’t require recipient address or recipient keys for signing.
- Refactor code for attaching images (consolidate for HTML body and
  rendered).

## emayili 0.7.2

- Add
  [`smtpbucket()`](https://datawookie.github.io/emayili/reference/server.md)
  which makes it easy to use SMTP Bucket for testing.
- Images in HTML messages are converted into attachments with CID.

## emayili 0.7.1

- Fix encoding of non-ASCII characters in MIME headers.

## emayili 0.7.0

CRAN release: 2021-12-13

- Added full support for GPG signed and encrypted messages. (issue
  [\#84](https://github.com/datawookie/emayili/issues/84))

## emayili 0.6.9

- Added initial support for GPG signed and encrypted messages.

## emayili 0.6.8

- Added tests for
  [Microsoft365R](https://github.com/Azure/Microsoft365R) compatibility.

## emayili 0.6.7

- Added
  [`request_receipt_read()`](https://datawookie.github.io/emayili/reference/receipt.md).
- Added support for [htmltools](https://github.com/rstudio/htmltools)
  `tagList` and vector of characters in
  [`html()`](https://datawookie.github.io/emayili/reference/html.md).
  ([@colinfay](https://github.com/colinfay), issue
  [\#92](https://github.com/datawookie/emayili/issues/92))

## emayili 0.6.6

- Added `Content-Language` header field.
- Added `Comments` & `Keywords` header fields.
- Added support for Sendinblue and MailerSend.
- Fix attachment name
  ([\#91](https://github.com/datawookie/emayili/issues/91)). Thanks
  <https://github.com/nlooije>.

## emayili 0.6.5

- Added
  [`gmail()`](https://datawookie.github.io/emayili/reference/server.md),
  [`sendgrid()`](https://datawookie.github.io/emayili/reference/server.md)
  and
  [`mailgun()`](https://datawookie.github.io/emayili/reference/server.md).
- Added
  [`return_path()`](https://datawookie.github.io/emayili/reference/addresses.md).

## emayili 0.6.4

- Fix issue with inferring protocol
  ([\#89](https://github.com/datawookie/emayili/issues/89)). Thanks
  <https://github.com/stibu81>.

## emayili 0.6.3

- Fix issue with appending more than two message parts
  ([\#87](https://github.com/datawookie/emayili/issues/87)). Thanks
  <https://github.com/tinku-borah>.
- Added
  [`inreplyto()`](https://datawookie.github.io/emayili/reference/response.md)
  and
  [`references()`](https://datawookie.github.io/emayili/reference/response.md).

## emayili 0.6.2

- Added
  [`expires()`](https://datawookie.github.io/emayili/reference/cutoff.md),
  [`replyby()`](https://datawookie.github.io/emayili/reference/cutoff.md)
  and
  [`sensitivity()`](https://datawookie.github.io/emayili/reference/sensitivity.md).
- Added disposition argument to
  [`attachment()`](https://datawookie.github.io/emayili/reference/attachment.md).
- Merged `new_envelope()` into
  [`envelope()`](https://datawookie.github.io/emayili/reference/envelope.md).
- Improved implementation of
  [`qp_encode()`](https://datawookie.github.io/emayili/reference/qp.md)
  and
  [`qp_decode()`](https://datawookie.github.io/emayili/reference/qp.md).

## emayili 0.6.1

CRAN release: 2021-10-08

- Add
  [`importance()`](https://datawookie.github.io/emayili/reference/precedence.md)
  for `Importance` header field.
- Add
  [`priority()`](https://datawookie.github.io/emayili/reference/precedence.md)
  for `Priority` header field.
- Add `Content-MD5` header field.

## emayili 0.6.0

- Refactor representation of Mail and MIME headers.

## emayili 0.5.6

- Also support `include_css` in
  [`html()`](https://datawookie.github.io/emayili/reference/html.md).

## emayili 0.5.5

- Use include_css option to specify what rendered CSS is included. Can
  specify a combination of `"rmd"`, `"bootstrap"` and `"highlight"`.

## emayili 0.5.4

- Wrap `<img>` in `<figure>` and support `fig.cap`, `fig.alt` &
  `fig.class`.

## emayili 0.5.3

- Cache rendered Markdown.

## emayili 0.5.2

- Pass params argument through to
  [`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html).
- Include extra CSS.
- Include external CSS.
- Replace bare `"\n"` with `"\r\n"`.

## emayili 0.5.1

- Add `SystemRequirements` for Pandoc.
- Check for Pandoc before calling
  [`render()`](https://datawookie.github.io/emayili/reference/render.md).
- Complete test coverage.

## emayili 0.5.0

CRAN release: 2021-09-17

- Interpolate in
  [`subject()`](https://datawookie.github.io/emayili/reference/subject.md)
  and
  [`html()`](https://datawookie.github.io/emayili/reference/html.md).
- Improved test coverage.

## emayili 0.4.20

- Render R Markdown into HTML body (separate functions for plain & R
  Markdown).
- Add `MIME` class.

## emayili 0.4.19

- Render plain Markdown into HTML body.

## emayili 0.4.18

CRAN release: 2021-09-06

- Add `envelope_details` and `envelope_invisible` options.
- Enable [glue](https://glue.tidyverse.org/) interpolation in
  [`text()`](https://datawookie.github.io/emayili/reference/text.md).

## emayili 0.4.17

CRAN release: 2021-09-02

- Fix regression in `From` and `Sender` header fields.
- Improve test for formatting of header fields.

## emayili 0.4.16

CRAN release: 2021-08-21

- Add `address` class with the following methods:

  - [`compliant()`](https://datawookie.github.io/emayili/reference/compliant.md)
  - [`raw()`](https://datawookie.github.io/emayili/reference/raw.md)
  - [`display()`](https://datawookie.github.io/emayili/reference/display.md)
  - [`local()`](https://datawookie.github.io/emayili/reference/local.md)
    and
  - [`domain()`](https://datawookie.github.io/emayili/reference/domain.md).

## emayili 0.4.15

CRAN release: 2021-07-30

- Moved testing to GitHub actions

## emayili 0.4.14

- The [`html()`](https://datawookie.github.io/emayili/reference/html.md)
  function can now read HTML from a file
  ([\#70](https://github.com/datawookie/emayili/issues/70)). Thanks
  <https://github.com/freuerde>.

## emayili 0.4.13

- Fix `from = NULL` in
  [`envelope()`](https://datawookie.github.io/emayili/reference/envelope.md)
  ([\#69](https://github.com/datawookie/emayili/issues/69)). Thanks
  <https://github.com/stibu81>.

## emayili 0.4.12

CRAN release: 2021-07-13

- Can specify explicit HELO domain
  ([\#68](https://github.com/datawookie/emayili/issues/68)). Thanks
  <https://github.com/Rdataflow>.

## emayili 0.4.11

CRAN release: 2021-06-25

- Email addresses can include name. Both
  `"Bart Simpson <bart@eatmyshorts.com>"` and `"bart@eatmyshorts.com"`
  are valid ([\#67](https://github.com/datawookie/emayili/issues/67)).
- Add `NEWS.md`
  ([\#66](https://github.com/datawookie/emayili/issues/66)).
