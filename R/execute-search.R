#' Execution engine for all the search commands
#' @param self The R6 connection object.
#' @param url A string containing the url from the \code{ImapCon$url} object.
#' @param handle A curl handle object with the custom request already defined.
#' @param customrequest A string containing the custom request to the server that
#'   will be added to the curl handle.
#' @param retries Number of attempts to connect and execute the command. Default
#'   is \code{1}.
#' @noRd
execute_search <- function(self, url, handle, customrequest, esearch, retries) {

  if (is.na(self$con_params$folder)) {
    stop_no_folder()
  }

  # ESEARCH is an optional extension (RFC 4731). Only the esearch = TRUE path
  # relies on it; gate it here so any search call fails early with a clear
  # message on a server that does not advertise ESEARCH. The gate runs BEFORE
  # the command is set on the handle (inside imap_exec), so its CAPABILITY
  # fetch can never clobber the pending SEARCH.
  if (isTRUE(esearch)) {
    assert_capability(self, "ESEARCH", command = "search (esearch = TRUE)",
                      rfc = "RFC 4731", retries = retries)
  }

  parse_ids <- function(response) {
    parse_search_response(rawToChar(response$content), esearch)
  }

  too_large <- structure(list(), class = "mRpostman_too_large_marker")

  # first attempt: the raw error object is needed to drive the charset and
  # UTF8=ACCEPT recoveries, so this one bypasses imap_exec
  tryCatch({
    curl::handle_setopt(handle, customrequest = customrequest)
  }, error = function(e) {
    stop_dead_handle()
  })
  response <- tryCatch({
    curl_perform(url, handle, self)
  }, error = function(e) e)

  if (inherits(response, "error")) {
    server_reply <- last_server_error(self$con_debug$lines)
    if (!is.na(server_reply) && grepl("BADCHARSET", server_reply, fixed = TRUE)) {
      # the server does not accept the charset of the search term: retry with
      # the charsets it lists (or ISO-8859-1 / US-ASCII) in which the term is
      # representable. The rejection dropped the connection, so the folder is
      # re-selected before each attempt.
      alternatives <- charset_fallback_requests(customrequest, server_reply)
      response <- NULL
      for (alt in alternatives) {
        select_folder_int(self, name = self$con_params$folder, mute = TRUE, retries = 0)
        curl::handle_setopt(handle = handle, customrequest = alt)
        response <- tryCatch(curl_perform(url, handle, self),
                             error = function(e) NULL)
        if (!is.null(response)) {
          customrequest <- alt
          break
        }
      }
      if (is.null(response)) {
        stop_mrp(paste0("The server rejected the search charset (", server_reply,
                        ") and the search term cannot be represented in any ",
                        "character set it accepts."), "server_error",
                 server_reply = server_reply)
      }
    } else if (!is.na(server_reply) && grepl("Could not parse|parse error", server_reply, ignore.case = TRUE) &&
               any(as.integer(charToRaw(customrequest)) > 127L) &&
               "UTF8=ACCEPT" %in% toupper(get_server_capabilities(self, retries = retries))) {
      # the connection was replaced since UTF8=ACCEPT was enabled (Gmail drops
      # the connection after any rejected command): enable it again and retry
      self$enabled_epochs[["UTF8=ACCEPT"]] <- NULL
      ensure_utf8_enabled(self, toupper(get_server_capabilities(self, retries = retries)), retries)
      curl::handle_setopt(handle = handle, customrequest = customrequest)
      response <- tryCatch(curl_perform(url, handle, self),
                           error = function(e) response_error_handling(conditionMessage(e), self))
    } else {
      response <- tryCatch(
        response_error_handling(conditionMessage(response), self),
        mRpostman_response_too_large = function(e) too_large)
    }
  }

  if (is.null(response)) {
    # retryable failure: the unified engine restores the session state
    # (ENABLEd extensions, the selected folder) and replays the command
    response <- tryCatch(
      imap_exec(self, customrequest, retries = retries,
                needs_folder = TRUE, command = "SEARCH",
                allow_stripped = TRUE)$response,
      mRpostman_response_too_large = function(e) too_large)
  }

  if (identical(response, too_large) || isTRUE(response$stripped)) {
    # the id line is longer than libcurl accepts. Before 8.7 libcurl keeps
    # the start and the end of the line and discards the middle, so the ids
    # in hand are a fraction of the result; later versions fail instead
    # (CURLE_TOO_LARGE). Either way the search is repeated in a form whose
    # reply fits, and the complete result is returned.
    return(search_in_pieces(self, customrequest, esearch, retries))
  }

  response <- parse_ids(response)
  response <- as.integer(as.character(response))

  return(response)

}


#' Read the ids of a SEARCH reply, whichever form the server used
#'
#' A server answers a search with an untagged \code{* SEARCH n n ...} line or
#' with an \code{* ESEARCH (TAG "x") [UID] ALL <sequence-set>} line. The form
#' does not depend only on the command: once IMAP4rev2 is enabled (RFC 9051)
#' every search is answered with \code{ESEARCH}, including one that did not
#' ask for it. Both forms are therefore read, the expected one first.
#' @param content A \code{character} string with the server reply.
#' @param esearch A \code{logical}: was the search sent with \code{RETURN ()}?
#' @return An \code{integer}/\code{numeric} vector of ids, \code{integer(0)}
#'   for a confirmed search reply without ids, or \code{NA} when the text
#'   carries no search reply at all.
#' @noRd
parse_search_response <- function(content, esearch = FALSE) {
  pre <- if (isTRUE(esearch)) parse_esearch_all(content) else parse_search_ids(content)
  if (length(pre) == 0) {
    pre <- if (isTRUE(esearch)) parse_search_ids(content) else parse_esearch_all(content)
  }
  # ESEARCH condenses the response (e.g. "ALL 1:5,8"); parse_esearch_all()
  # expands the sequence-set without eval()-ing server-provided text.
  if (length(pre) > 0) {
    pre
  } else if (grepl("\\* (ESEARCH|SEARCH)", content)) {
    # a confirmed search response with no ids: a legitimate empty result
    integer(0)
  } else {
    NA
  }
}


#' Repeat a search whose reply libcurl cut, in a form that fits (INTERNAL HELPER)
#'
#' libcurl before 8.7 discards the middle of a response line longer than its
#' receive buffer, and a \code{* SEARCH} line listing thousands of ids is
#' such a line. Two forms of the same search keep the reply short. With
#' \code{ESEARCH} (RFC 4731) the server condenses the ids into ranges. When
#' the server does not offer it, or when the condensed line is still too long
#' (ids with many gaps), the search is restricted to a range of ids, and the
#' range is halved until every reply arrives whole. The ids of all the pieces
#' are the result, so no id is lost and none is invented.
#' @param self The R6 connection object.
#' @param customrequest The search command that was cut.
#' @param esearch Was it sent with \code{RETURN ()}?
#' @param retries Number of attempts for each command.
#' @return An \code{integer} vector with the complete result.
#' @noRd
search_in_pieces <- function(self, customrequest, esearch, retries) {

  run <- function(request, es) {
    r <- tryCatch(
      imap_exec(self, request, retries = retries, needs_folder = TRUE,
                command = "SEARCH", allow_stripped = TRUE)$response,
      mRpostman_response_too_large = function(e) NULL)
    if (is.null(r) || isTRUE(r$stripped)) return(NULL)
    ids <- parse_search_response(rawToChar(r$content), es)
    if (length(ids) == 1 && is.na(ids)) integer(0) else as.integer(ids)
  }

  parts <- split_search_request(customrequest)
  if (is.null(parts)) stop_response_stripped("SEARCH")

  # 1) the condensed form, when the server has it and it was not the one cut
  if (!isTRUE(esearch) && !nzchar(parts$return) &&
      "ESEARCH" %in% toupper(get_server_capabilities(self, retries = retries))) {
    ids <- run(paste0(parts$head, " RETURN ()", parts$charset, " ", parts$criteria), TRUE)
    if (!is.null(ids)) return(ids)
  }

  # 2) by ranges of ids, halved while a reply is still cut
  st <- status_int(self, self$con_params$folder,
                   if (parts$uid) "UIDNEXT" else "MESSAGES", retries)
  top <- as.numeric(if (parts$uid) st[["UIDNEXT"]] - 1 else st[["MESSAGES"]])
  if (is.na(top) || top < 1) return(integer(0))
  es <- isTRUE(esearch) || nzchar(parts$return)
  in_range <- function(a, b) {
    ids <- run(search_range_request(parts, a, b), es)
    if (!is.null(ids)) return(ids)
    if (a >= b) stop_response_stripped("SEARCH")
    mid <- floor((a + b) / 2)
    c(in_range(a, mid), in_range(mid + 1, b))
  }
  mid <- floor((1 + top) / 2)
  out <- if (top == 1) in_range(1, 1) else c(in_range(1, mid), in_range(mid + 1, top))
  fix_dup <- !duplicated(out)
  out[fix_dup]
}

# The pieces of a search command: "[UID ]SEARCH", an optional "RETURN (...)",
# an optional "CHARSET x", and the criteria. NULL when the text is not one.
#' @noRd
split_search_request <- function(customrequest) {
  m <- regmatches(customrequest, regexec(
    "^((UID )?SEARCH)( RETURN \\([^)]*\\))?( CHARSET [^ ]+)?\\s+(.*)$", customrequest))[[1]]
  if (length(m) == 0) return(NULL)
  list(head = m[2], uid = nzchar(m[3]), return = m[4], charset = m[5], criteria = m[6])
}

# The same search, restricted to the ids a:b (a sequence set for message
# sequence numbers, the "UID" key for UIDs: RFC 3501, section 6.4.4)
#' @noRd
search_range_request <- function(parts, a, b) {
  rng <- paste0(format(a, scientific = FALSE, trim = TRUE), ":",
                format(b, scientific = FALSE, trim = TRUE))
  paste0(parts$head, parts$return, parts$charset, " ",
         if (parts$uid) "UID " else "", rng, " ", parts$criteria)
}
