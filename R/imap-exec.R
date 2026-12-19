# The single execution choke point of the libcurl transport. Setting the
# command on the shared handle and fetching are done back to back, with
# nothing in between, so no capability gate or state fetch can overwrite the
# pending command (the bug class behind several historical fixes). The retry
# policy lives here, once: on a retryable failure the session state (ENABLEd
# extensions, the selected folder) is restored before the command is replayed,
# because a reconnection loses both.

#' Restore the per-connection session state after a reconnection (INTERNAL)
#'
#' Re-enables every extension previously switched on with ENABLE (a no-op for
#' extensions whose connection epoch is still current) and re-selects the
#' selected folder, in this order, since ENABLE requires the authenticated,
#' not-selected state.
#' @noRd
restore_session_state <- function(self) {
  exts <- names(self$enabled_epochs)
  if (length(exts) > 0) {
    caps <- toupper(get_server_capabilities(self, retries = 0))
    for (ext in exts) {
      tryCatch(ensure_enabled(self, ext, caps, retries = 0),
               error = function(e) NULL)
    }
  }
  if (!is.na(self$con_params$folder)) {
    select_folder_int(self, name = self$con_params$folder, mute = TRUE,
                      retries = 0)
  }
  invisible(NULL)
}

#' Issue one IMAP command on the shared libcurl handle (INTERNAL ENGINE)
#'
#' @param self The R6 connection object.
#' @param customrequest The IMAP command to issue.
#' @param retries Number of additional attempts after a retryable failure.
#' @param needs_folder If \code{TRUE}, fails upfront (classed
#'   \code{mRpostman_state_error}) unless a folder is selected, and restores
#'   the selection before every retry.
#' @param command Optional human-readable command name for error messages.
#' @return A \code{list} with the raw curl \code{response} and \code{text},
#'   the response's header and body callbacks pasted with CRLF (libcurl may
#'   deliver untagged lines through either).
#' @noRd
imap_exec <- function(self, customrequest, retries = 1, needs_folder = FALSE,
                      command = NULL, allow_stripped = FALSE) {

  if (isTRUE(needs_folder) && is.na(self$con_params$folder)) {
    stop_no_folder()
  }

  retries <- as.integer(retries)
  url <- self$con_params$url
  h <- self$con_handle

  attempt <- 0L
  response <- NULL
  while (is.null(response) && attempt <= retries) {
    if (attempt > 0L) {
      # a retryable failure usually means the connection was replaced:
      # restore what the session had before replaying the command
      restore_session_state(self)
    }
    attempt <- attempt + 1L

    # set + fetch, atomically: nothing may run between these two calls
    tryCatch({
      curl::handle_setopt(h, customrequest = customrequest)
    }, error = function(e) {
      stop_dead_handle()
    })
    mark <- wire_mark(self)
    response <- tryCatch({
      curl_perform(url, h, self)
    }, error = function(e) {
      response_error_handling(e$message[1], self) # NULL = retryable
    })
    if (is.null(response)) {
      # never replay a command whose second execution would repeat its effect
      stop_if_replay_unsafe(self, customrequest, mark)
    }
  }

  if (is.null(response)) {
    stop_request_failed(self, command)
  }
  if (isFALSE(response$complete)) {
    stop_incomplete_reply(self, customrequest)
  }
  if (isTRUE(response$stripped) && !isTRUE(allow_stripped)) {
    # libcurl discarded part of a response line: what is left would be
    # parsed into a wrong result without any sign of it
    stop_response_stripped(command)
  }

  list(response = response,
       text = paste(rawToChar(response$headers), rawToChar(response$content),
                    sep = "\r\n"))
}


# Replaying a command after a failure is only safe when a second execution
# leaves the mailbox as the first one did. COPY, MOVE and APPEND do not: when
# the connection fails AFTER the command went out (a server that is slow to
# answer, a timeout), the server may have executed it, and sending it again
# would copy or store the messages twice. CREATE, DELETE and RENAME would be
# answered with a NO that hides the success of the first execution. For these
# commands the failure is reported and the decision is left to the caller,
# unless the debug callback shows that the command never reached the wire
# (the failure happened while connecting or logging in), in which case the
# retry goes on as for any other command.

replay_unsafe_verbs <- function() {
  c("COPY", "MOVE", "APPEND", "CREATE", "DELETE", "RENAME")
}

# The name of an IMAP command, without the tag and without the "UID" prefix.
command_verb <- function(x) {
  w <- strsplit(trimws(toupper(x[1])), "\\s+")[[1]]
  w <- w[nzchar(w)]
  if (length(w) == 0) return("")
  if (identical(w[1], "UID") && length(w) > 1) w[2] else w[1]
}

# How many commands the connection has sent, as counted by the debug
# callback (NA when unknown).
wire_mark <- function(self) {
  q <- self$con_debug
  if (is.null(q) || is.null(q$n_out)) NA_integer_ else q$n_out
}

# Did the command go out since `mark`? NA when the callback cannot tell.
command_was_sent <- function(self, verb, mark) {
  q <- self$con_debug
  if (is.null(q) || is.null(q$n_out) || is.na(mark)) return(NA)
  q$n_out > mark && identical(q$verb, verb)
}

stop_if_replay_unsafe <- function(self, customrequest, mark) {
  verb <- command_verb(customrequest)
  if (!(verb %in% replay_unsafe_verbs())) return(invisible(NULL))
  if (isFALSE(command_was_sent(self, verb, mark))) return(invisible(NULL))
  stop_outcome_unknown(verb)
}
