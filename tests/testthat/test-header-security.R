test_that("reply helpers do not interpolate an existing subject again", {
  expression <- "{{6*7}}"
  for (reply_helper in list(inreplyto, references)) {
    msg <- envelope() %>% subject(expression, interpolate = FALSE)
    msg <- reply_helper(msg, "original@example.org")
    expect_equal(as.character(subject(msg)), "Re: {{6*7}}")

    name <- expression
    msg <- envelope() %>% subject("Hi {{name}}")
    msg <- reply_helper(msg, "original@example.org")
    expect_equal(as.character(subject(msg)), "Re: Hi {{6*7}}")

    msg <- envelope() %>% subject("Original", interpolate = FALSE)
    msg <- reply_helper(msg, "original@example.org", "{{6*7}} ")
    expect_equal(as.character(subject(msg)), "{{6*7}} Original")
  }
})

test_that("line breaks in header values are rejected", {
  for (breaks in c("\r\n", "\r", "\n", "\r\n\r\n")) {
    injected <- paste0("Hello", breaks, "X-Added: 1")
    msg <- envelope() %>% subject(injected, interpolate = FALSE)
    expect_equal(unclass(subject(msg)), injected)
    expect_error(headers(msg), "Header values must not contain CR or LF", fixed = TRUE)
    expect_error(headers(msg, encode = TRUE), "Header values must not contain CR or LF", fixed = TRUE)

    msg <- envelope() %>% reply(paste0("alice@example.org", breaks, "X-Added: 1"))
    expect_error(headers(msg), "Header values must not contain CR or LF", fixed = TRUE)

    msg <- envelope() %>% comments(injected)
    expect_error(headers(msg), "Header values must not contain CR or LF", fixed = TRUE)

    msg <- envelope() %>% keywords(injected)
    expect_error(headers(msg), "Header values must not contain CR or LF", fixed = TRUE)
  }
})

test_that("encoded and MIME header values are checked before encoding", {
  expect_error(as.character(x_attachment_id("item\r\nX-Added: 1")), "Header values")
  expect_error(content_type("text/plain", NA, NA, NA, name = "item\nX-Added: 1"), "Header values")
  expect_error(content_disposition("attachment", "é\r\nX-Added: 1"), "Header values")

  msg <- envelope() %>% subject("Café\r\nX-Added: 1", interpolate = FALSE)
  expect_error(headers(msg, encode = TRUE), "Header values")
})

test_that("interpolated text, prefixes, and message IDs are checked", {
  name <- "Alice\r\nX-Added: 1"
  msg <- envelope() %>% subject("Hi {{name}}")
  expect_error(headers(msg), "Header values")

  msg <- envelope() %>% subject("Original", interpolate = FALSE) %>%
    inreplyto("id\r\nX-Added: 1")
  expect_error(headers(msg), "Header values")

  msg <- envelope() %>% subject("Original", interpolate = FALSE) %>%
    references("id\r\nX-Added: 1")
  expect_error(headers(msg), "Header values")

  msg <- envelope() %>% subject("Original", interpolate = FALSE) %>%
    inreplyto("id@example.org", subject_prefix = "Re:\nX-Added: 2 ")
  expect_error(headers(msg), "Header values")

  msg <- emayili::id(envelope(), "id\r\nX-Added: 1@example.org")
  expect_error(headers(msg), "Header values")
})

test_that("header formatter still folds its own list of values", {
  expect_equal(
    as.character(header("X-Items", c("one", "two"), sep = ", ")),
    paste0(sprintf("%-30s", "X-Items:"), "one, \r\n", strrep(" ", 30), "two")
  )
})

test_that("error messages do not evaluate braces in input", {
  expect_error(compliant("{6*7}@", error = TRUE), "\\{6\\*7\\}@", fixed = FALSE)
})
