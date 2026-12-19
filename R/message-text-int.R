#' Choose the text part of one message from its MIME structure (INTERNAL HELPER)
#'
#' The text of a message is the first \code{text/plain} or \code{text/html}
#' part, in the order the message lists them, that is not an attachment and
#' does not belong to an attached message (\code{message/rfc822}). The
#' preferred subtype is tried first, the other one is the fallback.
#' @param bs The rows of \code{parse_bodystructure()} of ONE message.
#' @param prefer \code{"plain"} or \code{"html"}.
#' @return The index of the chosen row, or \code{NA_integer_} when the
#'   message has no text part.
#' @noRd
select_text_part <- function(bs, prefer = "plain") {
  if (is.null(bs) || nrow(bs) == 0) return(NA_integer_)
  is_text <- !is.na(bs$part) & bs$type %in% "text" & bs$subtype %in% c("plain", "html") &
    !(bs$disposition %in% "attachment")
  # parts of an attached message are that message's text, not this one's
  attached <- bs$part[bs$type %in% "message" & bs$subtype %in% "rfc822" & !is.na(bs$part)]
  # a message/rfc822 at the top is the message itself, not an attachment
  attached <- setdiff(attached, "1")
  inside <- vapply(bs$part, function(p) {
    !is.na(p) && any(p == attached | startsWith(p, paste0(attached, ".")))
  }, logical(1))
  candidates <- which(is_text & !inside)
  if (length(candidates) == 0) return(NA_integer_)
  other <- setdiff(c("plain", "html"), prefer)
  hit <- candidates[bs$subtype[candidates] == prefer]
  if (length(hit) == 0) hit <- candidates[bs$subtype[candidates] == other]
  hit[1]
}

#' Decode a fetched text part into a UTF-8 string (INTERNAL HELPER)
#'
#' The transfer encoding is reversed on bytes and the result is converted
#' from the declared charset. Without a (usable) charset, bytes that are valid
#' UTF-8 are taken as such and anything else as windows-1252, the superset of
#' ISO-8859-1 that mail clients assume for undeclared 8-bit text.
#' @param txt The part as fetched (\code{BODY[<part>]}).
#' @param encoding The \code{Content-Transfer-Encoding} of the part.
#' @param charset The charset of the part (\code{NA} when not declared).
#' @return A UTF-8 \code{character} string with LF line endings.
#' @noRd
decode_text_part <- function(txt, encoding, charset = NA_character_) {
  if (length(txt) == 0 || is.na(txt[1])) return(NA_character_)
  bytes <- tryCatch(decode_part_raw(txt[1], encoding), error = function(e) charToRaw(txt[1]))
  bytes <- bytes[bytes != as.raw(0L)]
  x <- rawToChar(bytes)
  out <- NA_character_
  cs <- if (is.na(charset) || !nzchar(charset)) "" else toupper(trimws(charset))
  if (nzchar(cs) && !(cs %in% c("US-ASCII", "ASCII", "ANSI_X3.4-1968", "UTF-8", "UTF8"))) {
    out <- tryCatch(suppressWarnings(iconv(x, from = cs, to = "UTF-8")),
                    error = function(e) NA_character_)
  }
  if (is.na(out)) {
    out <- if (validUTF8(x)) x else
      tryCatch(suppressWarnings(iconv(x, from = "windows-1252", to = "UTF-8", sub = "byte")),
               error = function(e) iconv(x, from = "latin1", to = "UTF-8"))
  }
  Encoding(out) <- "UTF-8"
  gsub("\r\n", "\n", out, fixed = TRUE)
}

#' Reduce an HTML document to its readable text (INTERNAL HELPER)
#'
#' Scripts, styles and the head are dropped, line breaks and the ends of
#' block elements become newlines, and the text of the body is returned with
#' runs of blank space collapsed.
#' @param html A UTF-8 \code{character} string.
#' @noRd
html_to_text <- function(html) {
  if (is.na(html) || !nzchar(trimws(html))) return(html)
  src <- gsub("(?i)<br\\s*/?>", "\n", html, perl = TRUE)
  src <- gsub("(?i)(</(p|div|tr|li|h[1-6]|blockquote|table)>)", "\\1\n", src, perl = TRUE)
  out <- tryCatch({
    doc <- xml2::read_html(src, encoding = "UTF-8")
    xml2::xml_remove(xml2::xml_find_all(doc, "//script|//style|//head"))
    body <- xml2::xml_find_first(doc, "//body")
    xml2::xml_text(if (inherits(body, "xml_missing")) doc else body)
  }, error = function(e) html)
  out <- gsub("[ \t\u00a0]+", " ", out)
  out <- gsub(" ?\n ?", "\n", out)
  out <- gsub("\n{3,}", "\n\n", out)
  trimws(out)
}

#' Fetch the text of messages, guided by their MIME structure (INTERNAL HELPER)
#'
#' For each message the server's \code{BODYSTRUCTURE} says where the text is
#' and how it is encoded. Only that part is fetched (\code{BODY.PEEK[<part>]})
#' and it is decoded with the declared transfer encoding and charset, so
#' nothing about the encoding is guessed from the text.
#' @noRd
message_text_int <- function(self, msg_id, use_uid, prefer, strip_html, retries) {

  check_args(msg_id = msg_id, use_uid = use_uid, retries = retries)
  assertthat::assert_that(
    is.character(prefer), length(prefer) == 1, prefer %in% c("plain", "html"),
    msg = '"prefer" must be "plain" or "html".')
  assertthat::assert_that(
    is.logical(strip_html), length(strip_html) == 1, !is.na(strip_html),
    msg = '"strip_html" must be TRUE or FALSE.')

  idcol <- if (isTRUE(use_uid)) "uid" else "id"
  bs <- fetch_bodystructure_int(self, msg_id, use_uid, retries)
  ids <- unique(bs[[idcol]])

  out <- data.frame(id = ids, part = NA_character_, type = NA_character_,
                    charset = NA_character_, encoding = NA_character_,
                    text = NA_character_, stringsAsFactors = FALSE)
  names(out)[1] <- idcol

  uid_string <- if (isTRUE(use_uid)) "UID " else ""
  for (k in seq_along(ids)) {
    one <- bs[bs[[idcol]] == ids[k], , drop = FALSE]
    j <- select_text_part(one, prefer)
    if (is.na(j)) next                     # no text part: the row stays NA
    fetch_request <- paste0(uid_string, "FETCH # (BODY.PEEK[", one$part[j], "])")
    fetched <- execute_fetch_loop(self = self, msg_id = ids[k], fetch_request = fetch_request,
                                  use_uid = use_uid, write_to_disk = FALSE,
                                  keep_in_mem = FALSE, retries = retries,
                                  fetch_type = "part")
    txt <- decode_text_part(fetched[[1]], one$encoding[j], one$charset[j])
    if (identical(one$subtype[j], "html") && isTRUE(strip_html)) {
      txt <- html_to_text(txt)
    }
    out$part[k] <- one$part[j]
    out$type[k] <- paste0(one$type[j], "/", one$subtype[j])
    out$charset[k] <- one$charset[j]
    out$encoding[k] <- one$encoding[j]
    out$text[k] <- txt
  }

  rownames(out) <- NULL
  out
}
