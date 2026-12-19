# message_text(): the text part is chosen from BODYSTRUCTURE and decoded with
# the declared transfer encoding and charset. Pure helpers are tested with
# structure strings as servers send them; the method itself runs against the
# canned transport of helper-canned.R.

bs_of <- function(x) parse_bodystructure(paste0("BODYSTRUCTURE ", x))

plain_only <- '("text" "plain" ("charset" "utf-8") NIL NIL "quoted-printable" 120 3 NIL NIL NIL NIL)'
alternative <- paste0(
  '(("text" "plain" ("charset" "iso-8859-1") NIL NIL "quoted-printable" 120 3 NIL NIL NIL NIL)',
  '("text" "html" ("charset" "utf-8") NIL NIL "base64" 400 6 NIL NIL NIL NIL) ',
  '"alternative" ("boundary" "b") NIL NIL NIL)')
with_attachment <- paste0(
  '(', alternative,
  '("application" "pdf" ("name" "report.pdf") NIL NIL "base64" 4096 NIL ',
  '("attachment" ("filename" "report.pdf")) NIL NIL) "mixed" ("boundary" "m") NIL NIL NIL)')
attachment_only <- paste0(
  '(("application" "pdf" ("name" "a.pdf") NIL NIL "base64" 4096 NIL ',
  '("attachment" ("filename" "a.pdf")) NIL NIL)',
  '("text" "plain" ("charset" "utf-8" "name" "notes.txt") NIL NIL "7bit" 50 2 NIL ',
  '("attachment" ("filename" "notes.txt")) NIL NIL) "mixed" ("boundary" "m") NIL NIL NIL)')

test_that("the text part is found in single-part, alternative and mixed messages", {
  s <- mRpostman:::select_text_part
  b <- bs_of(plain_only)
  expect_identical(b$part[s(b)], "1")
  b <- bs_of(alternative)
  expect_identical(b$part[s(b, "plain")], "1")
  expect_identical(b$part[s(b, "html")], "2")
  # with an attachment, the text sits one level down: the case in which the
  # MIME level 1 of the body is a multipart container, not text
  b <- bs_of(with_attachment)
  expect_identical(b$part[s(b, "plain")], "1.1")
  expect_identical(b$part[s(b, "html")], "1.2")
  expect_identical(b$encoding[s(b, "plain")], "quoted-printable")
  expect_identical(b$charset[s(b, "plain")], "iso-8859-1")
})

test_that("the other subtype is the fallback and attached text files are not the text", {
  s <- mRpostman:::select_text_part
  html_only <- '("text" "html" ("charset" "utf-8") NIL NIL "7bit" 120 3 NIL NIL NIL NIL)'
  b <- bs_of(html_only)
  expect_identical(b$subtype[s(b, "plain")], "html")
  expect_true(is.na(s(bs_of(attachment_only))))
  expect_true(is.na(s(parse_bodystructure("nothing here"))))
})

test_that("a text part is decoded with its declared encoding and charset", {
  d <- mRpostman:::decode_text_part
  u <- function(...) intToUtf8(c(...))
  cafe <- u(0x63, 0x61, 0x66, 0xE9)
  # the editor's example: unencoded text keeps its "=20"
  expect_identical(d("Use k=20 and n=41 in the model", "7bit", "us-ascii"),
                   "Use k=20 and n=41 in the model")
  # the same bytes declared as quoted-printable are decoded
  expect_identical(d("k=20and n=3D41", "quoted-printable", "utf-8"), "k and n=41")
  expect_identical(d("caf=E9 =\r\nau lait", "quoted-printable", "iso-8859-1"),
                   paste0(cafe, " au lait"))
  expect_identical(d("caf=C3=A9", "quoted-printable", "utf-8"), cafe)
  expect_identical(d(base64enc::base64encode(charToRaw(enc2utf8(cafe))), "base64", "utf-8"), cafe)
  # no charset: valid UTF-8 is kept, other 8-bit text is read as windows-1252
  expect_identical(d("caf=C3=A9", "quoted-printable", NA), cafe)
  expect_identical(d("caf=E9", "quoted-printable", NA), cafe)
  expect_identical(d("a\r\nb", "7bit", NA), "a\nb")
  expect_identical(Encoding(d("caf=E9", "quoted-printable", "iso-8859-1")), "UTF-8")
})

test_that("html_to_text() keeps the readable text and its line structure", {
  h <- paste0("<html><head><title>t</title><style>p{color:red}</style></head><body>",
              "<p>Hello&nbsp;<b>world</b></p><script>x=1</script>",
              "<div>line one<br>line two</div></body></html>")
  expect_identical(mRpostman:::html_to_text(h), "Hello world\nline one\nline two")
  expect_identical(mRpostman:::html_to_text(""), "")
})

test_that("message_text() fetches only the text part of a message with an attachment", {
  con <- fake_con()
  rec <- local_imap_transport(
    canned_response(paste0("* 1 FETCH (UID 7 BODYSTRUCTURE ", with_attachment, ")\r\n",
                           "A1 OK Fetch completed.\r\n")),
    canned_response(paste0("* 1 FETCH (UID 7 BODY[1.1] {28}\r\n",
                           "Total: k=3D20, caf=E9 =\r\nok\r\n)\r\nA2 OK Fetch completed.\r\n")))
  out <- mRpostman:::message_text_int(con, 7, TRUE, "plain", TRUE, 0L)
  expect_identical(names(out), c("uid", "part", "type", "charset", "encoding", "text"))
  expect_identical(out$uid, 7L)
  expect_identical(out$part, "1.1")
  expect_identical(out$type, "text/plain")
  expect_identical(out$encoding, "quoted-printable")
  expect_identical(out$text, paste0("Total: k=20, caf", intToUtf8(0xE9), " ok\n"))
  # two commands: the structure, then the one text part (no attachment bytes)
  expect_length(rec$requests, 2L)
  expect_match(rec$requests[2], "UID FETCH 7 (BODY.PEEK[1.1])", fixed = TRUE)
})

test_that("message_text() reports a message without a text part as NA, not as empty", {
  con <- fake_con()
  rec <- local_imap_transport(
    canned_response(paste0("* 1 FETCH (UID 9 BODYSTRUCTURE ", attachment_only, ")\r\n",
                           "A1 OK Fetch completed.\r\n")))
  out <- mRpostman:::message_text_int(con, 9, TRUE, "plain", TRUE, 0L)
  expect_identical(nrow(out), 1L)
  expect_true(is.na(out$text))
  expect_true(is.na(out$part))
  expect_length(rec$requests, 1L)
})

test_that("message_text() validates its arguments", {
  con <- fake_con()
  expect_error(mRpostman:::message_text_int(con, 1, TRUE, "rtf", TRUE, 0L), "prefer")
  expect_error(mRpostman:::message_text_int(con, 1, TRUE, "plain", NA, 0L), "strip_html")
})
