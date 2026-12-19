# parse_esearch_all(): expands the ESEARCH "ALL <sequence-set>" without eval(),
# replacing the previous eval(parse()) that ran server-provided text as R code.

test_that("sequence-sets with ranges and lists expand correctly", {
  expect_identical(
    mRpostman:::parse_esearch_all('* ESEARCH (TAG "A2") ALL 1:3,5,9:11\r\n'),
    c(1L, 2L, 3L, 5L, 9L, 10L, 11L))
})

test_that("a single id is parsed", {
  expect_identical(mRpostman:::parse_esearch_all('* ESEARCH (TAG "A2") ALL 7\r\n'), 7L)
})

test_that("an empty search (no ALL) returns integer(0)", {
  expect_identical(mRpostman:::parse_esearch_all('* ESEARCH (TAG "A2")\r\n'), integer(0))
})

test_that("malicious server text is not evaluated as code", {
  # the previous eval(parse()) implementation would execute this; the parser must not
  out <- mRpostman:::parse_esearch_all('* ESEARCH (TAG "A2") ALL 1); stop("INJECTED"); c(2\r\n')
  expect_identical(out, 1L)
})

test_that("a search sent without RETURN still reads an ESEARCH reply (IMAP4rev2)", {
  # RFC 9051: once IMAP4rev2 is enabled the server answers every SEARCH with
  # ESEARCH, whether or not the command asked for it
  rev2 <- "* ESEARCH (TAG \"A282\") UID ALL 2,10:11\r\nA282 OK SEARCH completed\r\n"
  expect_equal(parse_search_response(rev2, esearch = FALSE), c(2L, 10L, 11L))
  expect_equal(parse_search_response(rev2, esearch = TRUE), c(2L, 10L, 11L))
  # the plain form keeps working in both modes
  rev1 <- "* SEARCH 2 10 11\r\nA282 OK SEARCH completed\r\n"
  expect_equal(parse_search_response(rev1, esearch = FALSE), c(2, 10, 11))
  expect_equal(parse_search_response(rev1, esearch = TRUE), c(2, 10, 11))
  # a confirmed reply without ids is an empty result, not a failure
  expect_identical(parse_search_response("* ESEARCH (TAG \"A1\") UID\r\nA1 OK\r\n"), integer(0))
  expect_identical(parse_search_response("* SEARCH\r\nA1 OK\r\n"), integer(0))
  expect_true(is.na(parse_search_response("A1 OK NOOP completed\r\n")))
})
