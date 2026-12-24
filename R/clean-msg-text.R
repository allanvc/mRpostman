#' Extract text from MIME level
#' @param msg_list A \code{list} with the MIME level 1 of the body or text content
#'   of the messages fetched with \href{#method-fetch_body}{\code{ImapCon$fetch_body()}} or
#'   \href{#method-fetch_text}{\code{ImapCon$fetch_text()}}.
#' @param encoding \code{NULL} (default) or the transfer encoding of the
#'   text, when the fetched content does not carry its own
#'   \code{Content-Transfer-Encoding} header: \code{"quoted-printable"},
#'   \code{"base64"}, or one of \code{"7bit"}, \code{"8bit"} and
#'   \code{"binary"} for text that is not encoded. It applies to every
#'   element of \code{msg_list}.
#' @return A \code{list} containing the decoded messages if applicable.
#' @details The transfer encoding is taken, in this order, from the
#'   \code{encoding} argument, from the \code{Content-Transfer-Encoding}
#'   header of the text part when the fetched content includes it, and from
#'   the text itself. The last case is a guess: a body fetched with
#'   \code{fetch_text()} or with \code{fetch_body(mime_level = 1)} carries no
#'   MIME headers, and ordinary text such as \code{"k=20 and n=41"} is also
#'   valid quoted-printable. Such text is decoded only when it shows clear
#'   signs of the encoding (see \code{\link{decode_mime_text}}).
#'   \code{ImapCon$message_text()} avoids the guess: it reads the structure
#'   of each message on the server, fetches the text part, and decodes it
#'   with the encoding and the character set the message declares.
#' @references Moore, K. (1996), MIME (Multipurpose Internet Mail Extensions) Part
#'   Three: Message Header Extensions for Non-ASCII
#'   Text, RFC 2047, November 1996, https://tools.ietf.org/html/rfc2047.
#' @references Freed, N., Borenstein, N. (1996), Multipurpose Internet Mail Extensions
#'   (MIME) Part One: Format of Internet Message Bodies, RFC 2045, November 1996,
#'   https://tools.ietf.org/html/rfc2045.
#' @references Internal parts of this object, regarding the quoted printable type,
#'   were borrowed from https://github.com/hrbrmstr/hrbrmisc/blob/master/R/qp.r with
#'   slight modifications.
#' @export
#' @examples
#' \dontrun{
#' ids <- con$search_since(date_char = "01-Apr-2020", use_uid = TRUE)
#'
#' fetch_res <- ids %>%
#'   con$fetch_body(use_uid = TRUE, mime_level = 1L)
#'
#' clean_text_list <- clean_msg_text(msg_list = fetch_res)
#' }
clean_msg_text <- function(msg_list, encoding = NULL) {

  known <- c("quoted-printable", "base64", "7bit", "8bit", "binary")
  assertthat::assert_that(
    is.null(encoding) || (is.character(encoding) && length(encoding) == 1 &&
                            tolower(encoding) %in% known),
    msg = paste0('"encoding" must be NULL or one of: ', paste(known, collapse = ", "), "."))
  if (!is.null(encoding)) encoding <- tolower(encoding)

  msg_list_out <- list()

  for (i in seq_along(msg_list)) {
    # print(i)

    msg <- msg_list[[i]]

    # real-world messages may carry 8-bit bytes that are invalid in the
    # session encoding, on which the regex operations below error out; such
    # strings are made valid up front (and again after every base64 decode,
    # which can reintroduce raw bytes)
    msg <- ensure_valid_enc(msg)

    # charset declared in the MIME Content-Type of this part (if any)
    cs_match <- stringr::str_match(msg, "(?i)charset=[\"']?([A-Za-z0-9][A-Za-z0-9_.:-]*)")
    body_charset <- cs_match[1, 2]
    if (is.na(body_charset)) body_charset <- NULL
    # when the part is parsed as HTML below, rvest/xml2 already return UTF-8, so
    # the charset must NOT be applied a second time
    applied_html <- FALSE
    # transfer encoding: stated by the caller, or declared by the text part
    # itself when its MIME headers came with the fetch (NA = unknown)
    cte_pattern <- "(?i)Content-Transfer-Encoding:[ \t]*([A-Za-z0-9-]+)"
    cte <- if (!is.null(encoding)) encoding else
      tolower(stringr::str_match(msg, cte_pattern)[1, 2])
    b64_done <- FALSE
    qp_done <- FALSE

    msg <- gsub('\r\n UID \\d+$|UID \\d+$', '', msg)

    # msg <- gsub('\r\n|\t', '', msg)
    pattern_content_type = 'Content-Type: text/html[;\t|\r|\n|\r\n|a-zA-Z0-9 ]+(.*?)[^!]--[^>]|Content-Type: text/plain[;\t|\r|\n|\r\n|a-zA-Z0-9 ]+(.*?)[^!]--[^>]'
    # [^!] & [^>] are important so it does not stop in html comments, such as <!-- or -->
    if (grepl(pattern_content_type, msg)) {
      part_pos <- regexpr(pattern_content_type, msg, ignore.case = TRUE)
      full_text <- unlist(regmatches(msg, gregexpr(pattern_content_type, msg, ignore.case = TRUE)))[1] #text/html or text/plain whatever

      if (is.null(encoding)) {
        # the encoding of THIS part: its header comes after Content-Type or,
        # with some senders, before it (between the boundary and Content-Type)
        cte <- tolower(stringr::str_match(full_text, cte_pattern)[1, 2])
        if (is.na(cte)) {
          before <- substr(msg, 1L, max(0L, part_pos[1] - 1L))
          before <- sub("(?s).*\r\n--[^\r\n]*\r\n", "", before, perl = TRUE)
          cte <- tolower(stringr::str_match(before, cte_pattern)[1, 2])
        }
      }

      if (grepl('base64', full_text)) {
        msg_text <- sub('.*Content-', '', full_text, ignore.case = TRUE) # sub extracts only the first match # nao funciona com i=4

        pattern2 = "\\r\\n[^ ]+\\r\\n" # lines that do not contain space # only works for base 64

        msg_text <- unlist(regmatches(msg_text,
                                      regexec(pattern2, msg_text,
                                              perl = TRUE)))

        msg <- safe_b64_to_char(msg_text, fallback = msg)
        b64_done <- TRUE

      } else {
        pattern2 = "\r\n\r\n<(.*?)[^!]--[^>]" # lines that do not contain space # only works for base 64

        msg <- unlist(regmatches(full_text,
                                 gregexpr(pattern2, full_text)))

        if (length(msg) == 0) {
          # the part is not markup (a text/plain part of a multipart
          # message, e.g. one that also carries attachments): its body is
          # what follows the blank line closing the part headers, up to the
          # boundary on which the match ends
          body <- sub("(?s)^.*?\r\n\r\n", "", full_text, perl = TRUE)
          msg <- sub("(?s)\r?\n--[^\r\n]*$", "", body, perl = TRUE)
        }

      }

      rm(full_text)

    }

    if (identical(msg, character(0))) {
      msg = ""
    }

    if (identical(cte, "quoted-printable") && nzchar(msg[1])) {
      # a known encoding is reversed first, so that the HTML reader below
      # sees the markup and not its escapes (href=3D"...")
      msg <- ensure_valid_enc(decode_quoted_printable_text(msg[1], charset = body_charset))
      qp_done <- TRUE
    } else if (identical(encoding, "base64") && !b64_done && nzchar(msg[1])) {
      msg <- safe_b64_to_char(gsub("[^A-Za-z0-9+/=]", "", msg[1]), fallback = msg)
      b64_done <- TRUE
    }


    # msg = 'ResearchGate'
    if (!identical(msg, character(0)) && grepl(' ', msg)) {

      if (grepl('<(br|basefont|hr|input|source|frame|param|area|meta|!--|col|link|option|base|img|wbr|!DOCTYPE).*?>|<(a|abbr|acronym|address|applet|article|aside|audio|b|bdi|bdo|big|blockquote|body|button|canvas|caption|center|cite|code|colgroup|command|datalist|dd|del|details|dfn|dialog|dir|div|dl|dt|em|embed|fieldset|figcaption|figure|font|footer|form|frameset|head|header|hgroup|h1|h2|h3|h4|h5|h6|html|i|iframe|ins|kbd|keygen|label|legend|li|map|mark|menu|meter|nav|noframes|noscript|object|ol|optgroup|output|p|pre|progress|q|rp|rt|ruby|s|samp|script|section|select|small|span|strike|strong|style|sub|summary|sup|table|tbody|td|textarea|tfoot|th|thead|time|title|tr|track|tt|u|ul|var|video).*?<\\/\\2>', msg, perl = TRUE)) { # if it is a html message

        pattern = "<html (.*?)</html>"
        html_msg <- unlist(regmatches(msg, gregexpr(pattern, msg, ignore.case = TRUE)))

        if (identical(html_msg, character(0))) {
          page <- xml2::read_html(msg)
        } else {
          page <- xml2::read_html(html_msg[1])
        }

        msg <- page %>%
          rvest::html_nodes('body') %>%
          rvest::html_text()
        applied_html <- TRUE
      }

    } else {

      # text without a single space may be a base64 body that came without
      # its headers. It is decoded when base64 is declared, or, with an
      # unknown encoding, when the text is well-formed base64 of some length
      # that decodes to printable text (a lone word such as "Test" is also
      # well-formed base64, and is left alone)
      if (!b64_done && !qp_done && (is.na(cte) || identical(cte, "base64")) &&
          plausible_base64_text(msg, declared = identical(cte, "base64"))) {
        msg <- safe_b64_to_char(gsub("[^A-Za-z0-9+/=]", "", msg), fallback = msg)
        b64_done <- TRUE

        if (grepl('<(br|basefont|hr|input|source|frame|param|area|meta|!--|col|link|option|base|img|wbr|!DOCTYPE).*?>|<(a|abbr|acronym|address|applet|article|aside|audio|b|bdi|bdo|big|blockquote|body|button|canvas|caption|center|cite|code|colgroup|command|datalist|dd|del|details|dfn|dialog|dir|div|dl|dt|em|embed|fieldset|figcaption|figure|font|footer|form|frameset|head|header|hgroup|h1|h2|h3|h4|h5|h6|html|i|iframe|ins|kbd|keygen|label|legend|li|map|mark|menu|meter|nav|noframes|noscript|object|ol|optgroup|output|p|pre|progress|q|rp|rt|ruby|s|samp|script|section|select|small|span|strike|strong|style|sub|summary|sup|table|tbody|td|textarea|tfoot|th|thead|time|title|tr|track|tt|u|ul|var|video).*?<\\/\\2>', msg, perl = TRUE)) { # if it is a html message

          pattern = "<html (.*?)</html>"
          html_msg <- unlist(regmatches(msg, gregexpr(pattern, msg, ignore.case = TRUE)))

          if (identical(html_msg, character(0))) {
            page <- xml2::read_html(msg)
          } else {
            page <- xml2::read_html(html_msg[1])
          }

          msg <- page %>%
            rvest::html_nodes('body') %>%
            rvest::html_text()
          applied_html <- TRUE
        }

      }

    }

    if (!qp_done) {
      # what is left to decide: text known to be unencoded (or already
      # decoded from base64) only gets its charset applied; with an unknown
      # encoding, decode_mime_text() decodes quoted-printable only on clear
      # signs of it, so that ordinary text such as "k=20" is not corrupted.
      # The declared charset is honored, except when the part was already
      # converted to UTF-8 by the HTML parser (avoids a double conversion)
      enc_arg <- if (b64_done || cte %in% c("7bit", "8bit", "binary")) "8bit" else NULL
      msg <- decode_mime_text(as.character(msg),
                              charset = if (isTRUE(applied_html)) NULL else body_charset,
                              encoding = enc_arg)
    } else {
      msg <- as.character(msg)
    }

    msg_list_out <- c(msg_list_out, msg)

    # cat(clean_msg, '\r\n\r\n-----------------\r\n\n\n')
  }

  names(msg_list_out) = names(msg_list)

  return(msg_list_out)
}

# make a string valid in the session encoding: latin1-to-UTF-8 maps every
# byte and preserves ASCII, so regex operations cannot error on the result
#' @noRd
ensure_valid_enc <- function(x) {
  bad <- !validEnc(x)
  if (any(bad)) {
    x[bad] <- iconv(x[bad], from = "latin1", to = "UTF-8")
  }
  x
}

# decode base64 to character, tolerating binary payloads: embedded NULs (on
# which rawToChar errors) are dropped and the result is made valid in the
# session encoding; on any decoding error the fallback is returned unchanged
#' @noRd
safe_b64_to_char <- function(x, fallback) {
  tryCatch({
    decoded <- base64enc::base64decode(x)
    ensure_valid_enc(rawToChar(decoded[decoded != as.raw(0L)]))
  }, error = function(e) fallback)
}

# Is a spaceless text a base64 body? With the encoding declared, being
# well-formed is enough. Without it, the text must also be long enough not to
# be an ordinary word and must decode to printable text.
#' @noRd
plausible_base64_text <- function(x, declared = FALSE) {
  if (length(x) != 1 || is.na(x)) return(FALSE)
  compact <- tryCatch(gsub("[\r\n\t]", "", x), error = function(e) NA_character_)
  if (is.na(compact) || !nzchar(compact)) return(FALSE)
  well_formed <- nchar(compact, type = "bytes") %% 4L == 0L &&
    grepl("^[A-Za-z0-9+/]+={0,2}$", compact, useBytes = TRUE)
  if (!well_formed) return(FALSE)
  if (isTRUE(declared)) return(TRUE)
  if (nchar(compact, type = "bytes") < 16L) return(FALSE)
  bytes <- tryCatch(base64enc::base64decode(compact), error = function(e) NULL)
  if (is.null(bytes) || length(bytes) == 0) return(FALSE)
  ctrl <- bytes < as.raw(0x20) & !(bytes %in% as.raw(c(0x09, 0x0a, 0x0d)))
  !any(ctrl) && !any(bytes == as.raw(0x7f))
}
