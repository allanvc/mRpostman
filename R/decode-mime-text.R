#' Decode RFC 2047 quoted-printable and base64 MIME encoded text
#' @param string A \code{character} vector containing a string to be decoded.
#' @return A decoded \code{character} vector if applicable.
#' @note The RFC 2047 (Moore, 1996) presents an encoded-word syntax to be used by e-mail
#'   clients to display body text and header information in character sets
#'   other than ASCII. According to the manual, non-ASCII content is encoded as
#'   an ASCII text string as follows: \code{=?<charset>?<encoding>?<encoded-text>?=}.
#'   The encoding can be of two types: "B" for "BASE64", or "Q" for quoted-
#'   printable content (Freed and Borenstein, 1996). Besides the standard RFC 2047
#'   decoding, this function also enables users to decode content that does not
#'   strictly follow the \code{=?<charset>?<encoding>?<encoded-text>?=} RFC 2047
#'   syntax, i.e. cases where only the encoded text part is present, such as the
#'   quoted-printable pattern in the string \code{"Estat=EDstica"} (Estatística,
#'   which is the equivalent word, in Portuguese, for Statistics).
#' @references Moore, K. (1996), MIME (Multipurpose Internet Mail Extensions) Part
#'   Three: Message Header Extensions for Non-ASCII
#'   Text, RFC 2047, November 1996, https://tools.ietf.org/html/rfc2047.
#' @references Freed, N., Borenstein, N. (1996), Multipurpose Internet Mail Extensions
#'   (MIME) Part One: Format of Internet Message Bodies, RFC 2045, November 1996,
#'   https://tools.ietf.org/html/rfc2045.
#' @references Internal parts of this object, regarding the quoted printable type,
#'   were borrowed from https://github.com/hrbrmstr/hrbrmisc/blob/master/R/qp.r with
#'   slight modifications.
#' @param charset A \code{character} string with the charset declared in the
#'   MIME \code{Content-Type}. When supplied it is honored (via
#'   \code{apply_charset()}) instead of the legacy heuristic detection.
#' @param encoding \code{NULL} (default) or the transfer encoding of the
#'   text, when it is known: \code{"quoted-printable"}, \code{"base64"}, or
#'   one of \code{"7bit"}, \code{"8bit"} and \code{"binary"} for text that
#'   is not encoded. With \code{NULL} the encoding is guessed, and
#'   quoted-printable is only assumed when the text shows clear signs of it
#'   (see Details).
#' @details Text does not say which transfer encoding it is in, and ordinary
#'   text can look like quoted-printable: in \code{"k=20 and n=41"} both
#'   \code{=20} and \code{=41} are valid escapes. When \code{encoding} is
#'   \code{NULL}, the text is therefore decoded as quoted-printable only if
#'   every \code{=} in it opens an escape (two upper-case hexadecimal
#'   digits) or a soft line break, and at least one of them could hardly be
#'   anything else: a soft line break, an encoded equals sign (\code{=3D}),
#'   or an encoded non-ASCII byte (\code{=80} to \code{=FF}). Pass
#'   \code{encoding} whenever the message says what it is.
#' @family decoders
#' @export
decode_mime_text <- function(string, charset = NULL, encoding = NULL) {

  # check if it is a character vector
  #check
  check_args(string = string)

  known <- c("quoted-printable", "base64", "7bit", "8bit", "binary")
  assertthat::assert_that(
    is.null(encoding) || (is.character(encoding) && length(encoding) == 1 &&
                            tolower(encoding) %in% known),
    msg = paste0('"encoding" must be NULL or one of: ', paste(known, collapse = ", "), "."))
  if (!is.null(encoding)) encoding <- tolower(encoding)

  out <- c()
  for (i in seq_along(string)) { # "vectorized"


    content <- string[i]

    is_b64 <- if (is.null(encoding)) {
      # first we need to test for b64 encoding
      # sol: https://stackoverflow.com/questions/8571501/how-to-check-whether-a-string-is-base64-encoded-or-not
      grepl(pattern = "^([A-Za-z0-9+/]{4})*([A-Za-z0-9+/]{3}=|[A-Za-z0-9+/]{2}==)$", x = content)
    } else {
      encoding == "base64"
    }
    is_qp <- if (is.null(encoding)) {
      !is_b64 && looks_quoted_printable(content)
    } else {
      encoding == "quoted-printable"
    }

    if (is_b64) {
      decoded_string <- tryCatch({
        apply_charset(rawToChar(base64enc::base64decode(content)), charset)
      }, error = function(e) {
        content
      })

    } else if (is_qp) {
      decoded_string <- decode_quoted_printable_text(qp_encoded = content, charset = charset)

    } else {
      # not encoded: only the declared charset (if any) is applied
      decoded_string <- apply_charset(content, charset)
    }

    out <- c(out, decoded_string)

  }

  return(out)

}


# Does the text show clear signs of the quoted-printable transfer encoding?
# Every "=" must open an escape (two upper-case hex digits) or a soft line
# break, and at least one of them must be something ordinary text would not
# contain: a soft line break, "=3D", or an encoded non-ASCII byte. "k=20" and
# "n=41" are valid escapes but no evidence, so such text is left alone.
#' @noRd
looks_quoted_printable <- function(x) {
  if (length(x) != 1 || is.na(x)) return(FALSE)
  tryCatch({
    if (!grepl("=", x, fixed = TRUE, useBytes = TRUE)) return(FALSE)
    if (grepl("=(?![0-9A-F]{2}|\r?\n|$)", x, perl = TRUE, useBytes = TRUE)) return(FALSE)
    grepl("=\r?\n|=3D|=[89A-F][0-9A-F]", x, perl = TRUE, useBytes = TRUE)
  }, error = function(e) FALSE)
}
