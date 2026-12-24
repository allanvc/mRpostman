test_that("clean_msg_text() copes with invalid-encoding bytes", {
  # 8-bit garbage as found in old real-world corpora (undeclared legacy
  # charset / binary fragment); regex operations error on such strings
  bad <- rawToChar(as.raw(c(0x86, 0xdb, 0x69, 0xff, 0xfc, 0x30, 0xc3, 0x74)))

  out <- NULL
  expect_no_error(out <- clean_msg_text(list(bad)))
  expect_true(all(validEnc(unlist(out))))
})

test_that("clean_msg_text() copes with pseudo-base64 decoding to binary", {
  # the base64 heuristic can decode arbitrary text into binary containing
  # embedded NULs, on which rawToChar() errors; must fall back gracefully
  bad <- rawToChar(as.raw(c(0x41, 0x41, 0x41, 0x41, 0x86, 0xdb, 0x69, 0xff,
                            0xfc, 0x30, 0xc3, 0x66, 0xe5, 0xb9)))

  out <- NULL
  expect_no_error(out <- clean_msg_text(list(bad)))
  expect_true(all(validEnc(unlist(out))))
})

test_that("clean_msg_text() still decodes ordinary quoted-printable text", {
  qp <- "Content-Type: text/plain; charset=utf-8\r\nContent-Transfer-Encoding: quoted-printable\r\n\r\nQualquer d=C3=BAvida, estou =C3=A0 disposi=C3=A7=C3=A3o."
  out <- clean_msg_text(list(qp))
  expect_true(grepl("dúvida", out[[1]]))
  expect_true(grepl("disposição", out[[1]]))
})

test_that("plain text that only looks like quoted-printable is left alone", {
  # "=20" and "=41" are valid escapes, but nothing says the text is encoded
  txt <- "Use k=20 and n=41 in the model"
  expect_identical(clean_msg_text(list(txt))[[1]], txt)
  expect_identical(decode_mime_text(txt), txt)
  expect_identical(clean_msg_text(list("a=b and c = d"))[[1]], "a=b and c = d")
  # a part that declares itself unencoded is never decoded, whatever it holds
  part <- paste0("Content-Type: text/plain; charset=us-ascii\r\n",
                 "Content-Transfer-Encoding: 7bit\r\n\r\nE=3Dmc2 and caf=E9")
  expect_match(clean_msg_text(list(part))[[1]], "E=3Dmc2 and caf=E9", fixed = TRUE)
})

test_that("the stated or declared encoding decides, not the look of the text", {
  # stated by the caller: the same text IS quoted-printable here
  expect_identical(clean_msg_text(list("Use k=20and n=41"), encoding = "quoted-printable")[[1]],
                   "Use k and nA")
  expect_identical(clean_msg_text(list("Use k=20 and n=41"), encoding = "7bit")[[1]],
                   "Use k=20 and n=41")
  expect_identical(clean_msg_text(list("T2zDoQ=="), encoding = "base64")[[1]],
                   intToUtf8(c(0x4F, 0x6C, 0xE1)))
  expect_error(clean_msg_text(list("x"), encoding = "uuencode"), "encoding")
  # without a statement, clear signs of the encoding are still honored
  expect_identical(clean_msg_text(list("Estat=EDstica"))[[1]],
                   intToUtf8(c(0x45,0x73,0x74,0x61,0x74,0xED,0x73,0x74,0x69,0x63,0x61)))
  expect_identical(clean_msg_text(list("a long line that is =\r\nfolded"))[[1]],
                   "a long line that is folded")
})

test_that("escapes are reversed in one pass (an encoded equals sign is not decoded twice)", {
  expect_identical(mRpostman:::decode_quoted_printable_text("x=3D41"), "x=41")
  expect_identical(decode_mime_text("a=3D20b", encoding = "quoted-printable"), "a=20b")
})

test_that("the encoding of the text part is read from its own headers in a multipart body", {
  msg <- paste0(
    "--b1\r\nContent-Type: text/plain; charset=utf-8\r\n",
    "Content-Transfer-Encoding: 7bit\r\n\r\n",
    "<p>set k=20 and n=41</p>\r\n--b1\r\n",
    "Content-Type: application/pdf; name=\"a.pdf\"\r\n",
    "Content-Transfer-Encoding: base64\r\n\r\nJVBERi0x\r\n--b1--\r\n")
  out <- clean_msg_text(list(msg))[[1]]
  expect_match(out, "k=20 and n=41", fixed = TRUE)
})

test_that("the plain-text part of a message with an attachment is not returned empty", {
  # BODY[TEXT] of a multipart/mixed message: an alternative (plain + html)
  # followed by an attachment
  body <- paste0(
    "--MIX\r\nContent-Type: multipart/alternative; boundary=\"ALT\"\r\n\r\n",
    "--ALT\r\nContent-Type: text/plain; charset=iso-8859-1\r\n",
    "Content-Transfer-Encoding: quoted-printable\r\n\r\n",
    "Ol=E1 mundo, k=3D20 e uma linha =\r\ndobrada.\r\n\r\n",
    "--ALT\r\nContent-Type: text/html; charset=utf-8\r\n",
    "Content-Transfer-Encoding: 7bit\r\n\r\n<p>x</p>\r\n\r\n--ALT--\r\n\r\n",
    "--MIX\r\nContent-Type: application/pdf; name=\"r.pdf\"\r\n",
    "Content-Transfer-Encoding: base64\r\n\r\nJVBERi0xLjQK\r\n\r\n--MIX--\r\n")
  out <- clean_msg_text(list(body))[[1]]
  expect_match(out, paste0("Ol", intToUtf8(0xE1), " mundo, k=20 e uma linha dobrada."), fixed = TRUE)
  expect_false(grepl("Content-Type", out, fixed = TRUE))
})

test_that("a boundary that starts with dashes leaves nothing behind the plain-text part", {
  for (b in c("b1", "----=_NextPart_000_0012", "------------050607080901", "000000000000a1b2c3")) {
    msg <- paste0(
      "--", b, "\r\nContent-Type: text/plain; charset=utf-8\r\n",
      "Content-Transfer-Encoding: 7bit\r\n\r\n",
      "Hello world, this is the body.\r\n--", b, "\r\n",
      "Content-Type: application/pdf; name=\"a.pdf\"\r\n",
      "Content-Transfer-Encoding: base64\r\n\r\nJVBERi0x\r\n--", b, "--\r\n")
    out <- clean_msg_text(list(msg))[[1]]
    expect_identical(trimws(out), "Hello world, this is the body.", info = b)
  }
})
