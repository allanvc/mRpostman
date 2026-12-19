# A search whose id line libcurl cut is repeated in pieces (execute-search.R).
# The canned transport of helper-canned.R plays the server.

test_that("a search command is split into its pieces and restricted to a range", {
  sp <- mRpostman:::split_search_request
  p <- sp("UID SEARCH UNSEEN SINCE 01-Jan-2026")
  expect_identical(p$head, "UID SEARCH"); expect_true(p$uid)
  expect_identical(p$criteria, "UNSEEN SINCE 01-Jan-2026")
  expect_identical(mRpostman:::search_range_request(p, 1, 500),
                   "UID SEARCH UID 1:500 UNSEEN SINCE 01-Jan-2026")
  p <- sp("SEARCH RETURN () CHARSET UTF-8 (OR SEEN FLAGGED)")
  expect_false(p$uid)
  expect_identical(p$return, " RETURN ()"); expect_identical(p$charset, " CHARSET UTF-8")
  expect_identical(mRpostman:::search_range_request(p, 4000001, 5000000),
                   "SEARCH RETURN () CHARSET UTF-8 4000001:5000000 (OR SEEN FLAGGED)")
  expect_null(sp("UID SORT (DATE) UTF-8 ALL"))
})

cut <- function(content) {
  r <- canned_response("A1 OK Search completed.\r\n", content)
  r$stripped <- TRUE
  r
}
whole <- function(content) canned_response("A1 OK Search completed.\r\n", content)

test_that("with ESEARCH, a cut search is repeated in the condensed form", {
  con <- fake_con()
  con$server_capabilities <- c("IMAP4REV1", "ESEARCH")
  rec <- local_imap_transport(
    whole("* ESEARCH (TAG \"A2\") UID ALL 1:4000\r\n"))
  ids <- mRpostman:::search_in_pieces(con, "UID SEARCH ALL", FALSE, 0L)
  expect_identical(ids, 1:4000)
  expect_identical(rec$requests, "UID SEARCH RETURN () ALL")
})

test_that("without ESEARCH, the id range is halved until every reply is whole", {
  con <- fake_con()
  con$server_capabilities <- "IMAP4REV1"
  rec <- local_imap_transport(
    whole("* STATUS INBOX (UIDNEXT 9)\r\n"),       # ids go up to 8
    cut("* SEARCH 1 2 4\r\n"),                      # 1:4 is still cut
    whole("* SEARCH 1 2\r\n"),                      # 1:2
    whole("* SEARCH 3 4\r\n"),                      # 3:4
    whole("* SEARCH 7\r\n"))                        # 5:8
  ids <- mRpostman:::search_in_pieces(con, "UID SEARCH UNSEEN", FALSE, 0L)
  expect_identical(ids, c(1L, 2L, 3L, 4L, 7L))
  expect_identical(rec$requests[-1],
                   c("UID SEARCH UID 1:4 UNSEEN", "UID SEARCH UID 1:2 UNSEEN",
                     "UID SEARCH UID 3:4 UNSEEN", "UID SEARCH UID 5:8 UNSEEN"))
  expect_match(rec$requests[1], "^STATUS .*UIDNEXT")
})

test_that("the pieces of a search by sequence number use a sequence set", {
  con <- fake_con()
  con$server_capabilities <- "IMAP4REV1"
  rec <- local_imap_transport(
    whole("* STATUS INBOX (MESSAGES 4)\r\n"),
    whole("* SEARCH 1 2\r\n"), whole("* SEARCH\r\n"))
  ids <- mRpostman:::search_in_pieces(con, "SEARCH SEEN", FALSE, 0L)
  expect_identical(ids, 1:2)
  expect_identical(rec$requests[-1], c("SEARCH 1:2 SEEN", "SEARCH 3:4 SEEN"))
})

test_that("a reply that libcurl cut is never handed to a parser", {
  con <- fake_con()
  local_imap_transport(cut("* 1 FETCH (ENVELOPE (\r\n"))
  err <- tryCatch(mRpostman:::imap_exec(con, "FETCH 1 (ENVELOPE)", retries = 0),
                  error = function(e) e)
  expect_s3_class(err, "mRpostman_response_too_large")
  expect_true(err$stripped)
})

test_that("the debug callback records libcurl's note about a cut line", {
  dbg <- new.env(parent = emptyenv())
  f <- mRpostman:::make_debug_function(dbg)
  f(2L, charToRaw("A005 UID SEARCH ALL\r\n"))
  expect_false(isTRUE(dbg$stripped))
  f(0L, charToRaw("Excessive server response line length received, 16000 bytes. Stripping\n"))
  expect_true(dbg$stripped)
  expect_identical(dbg$verb, "SEARCH")
  f(2L, charToRaw("A006 NOOP\r\n"))      # the next command starts a new record
  expect_false(dbg$stripped)
})
