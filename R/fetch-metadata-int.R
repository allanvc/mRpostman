#' Fetch message's metadata
#' @param msg_id A \code{numeric vector} containing one or more message ids.
#' @param use_uid Default is \code{FALSE}. In this case, results will be
#'   presented as message's sequence numbers. A message sequence number is a
#'   message's relative position to the oldest message in the mailbox. It may
#'   change after deleting or moving messages. If a message is deleted,
#'   sequence numbers are reordered to fill the gap. If \code{TRUE}, the
#'   command will be performed using the \code{"UID"} or unique identifier,
#'   and results are presented as such. UIDs are always the same during the
#'   life cycle of a message.
#' @param attribute An optional \code{character vector} specifying one or more
#'   attributes of the metadata of a message to fetch. See \link{metadata_options}.
#' @param peek If \code{TRUE}, it does not mark messages as "read" after
#'   fetching. Default is \code{TRUE}.
#' @param partial \code{NULL} or a character string with format
#'   "startchar.endchar" indicating the size (in characters) of a message slice
#'   to fetch. Default is \code{NULL}, which will fetch the full specified content.
#' @param write_to_disk If \code{TRUE}, writes the fetch content of each message
#'   to a text file in a local folder inside the working directory, also
#'   returning the results with \code{invisible()}. Default is \code{FALSE}.
#' @param keep_in_mem If \code{TRUE}, keeps a copy of each fetch result while
#'   the operation is being performed with \code{write_to_disk = TRUE}. Default
#'   is \code{FALSE}, and it can only be set \code{TRUE} when
#'   \code{write_to_disk = TRUE}.
#' @param mute A \code{logical}. It is only effective when \code{write_to_disk = TRUE}
#'   and \code{keep_in_mem = FALSE}. It provides a confirmation message if the
#'   command is successfully executed. Default is \code{FALSE}.
#' @param retries Number of attempts to connect and execute the command. Default
#'   is \code{1}.
#' @noRd
fetch_metadata_int <- function(self, msg_id, use_uid, attribute, write_to_disk,
                               keep_in_mem, mute, retries, changed_since = NULL) {

  #check
  check_args(msg_id = msg_id, use_uid = use_uid, attribute = attribute,
             write_to_disk = write_to_disk, keep_in_mem = keep_in_mem,
             mute = mute, retries = retries)

  # extension attributes are gated on the server capability that defines them
  ext_caps <- c(PREVIEW = "PREVIEW", SAVEDATE = "SAVEDATE", MODSEQ = "CONDSTORE")
  ext_rfcs <- c(PREVIEW = "RFC 8970", SAVEDATE = "RFC 8514", MODSEQ = "RFC 7162")

  if (is.null(attribute)) {
    # the default is every attribute THIS server can return: an extension
    # attribute the server does not offer is left out, not an error (the
    # gate below is for attributes the caller asked for by name)
    attribute <- default_metadata_attributes(
      metadata_options(), ext_caps,
      toupper(get_server_capabilities(self, retries = retries)))
  }
  for (a in intersect(toupper(attribute), names(ext_caps))) {
    assert_capability(self, ext_caps[[a]],
                      command = paste0('fetch_metadata(attribute = "', a, '")'),
                      rfc = ext_rfcs[[a]], retries = retries)
  }

  attribute <- paste0(attribute, collapse = " ")

  # use_uid
  if (isTRUE(use_uid)) {
    use_uid_string = "UID "
  } else {
    use_uid_string = NULL
  }

  # CONDSTORE (RFC 7162): "(CHANGEDSINCE n)" restricts the reply to the
  # messages changed after modification sequence n (MODSEQ is then returned too)
  if (!is.null(changed_since)) {
    assertthat::assert_that(is.numeric(changed_since), length(changed_since) == 1,
                            changed_since >= 0,
                            msg='"changed_since" must be NULL or a single non-negative number.')
    assert_capability(self, "CONDSTORE", command = "fetch_metadata(changed_since = ...)",
                      rfc = "RFC 7162", retries = retries)
    mod_string <- paste0(" (CHANGEDSINCE ", format(changed_since, scientific = FALSE), ")")
  } else {
    mod_string <- ""
  }

  fetch_request <- paste0(use_uid_string, "FETCH ", "#", " (", attribute, ")", mod_string) # "#" serves as a place holder for the msg's ids

  # loop exec
  fetch_type = "metadata"
  msg_list <- execute_fetch_loop(self = self, msg_id = msg_id, fetch_request = fetch_request,
                                 use_uid = use_uid, write_to_disk = write_to_disk,
                                 keep_in_mem = keep_in_mem, retries = retries,
                                 fetch_type = fetch_type, metadata_attribute = attribute)


  if (!is.null(changed_since) && is.list(msg_list)) {
    # messages not changed since the given modseq produce no FETCH block
    unchanged <- vapply(msg_list, function(x) !nzchar(x) || grepl("^[A-Za-z]+[0-9]+ OK", x),
                        logical(1))
    msg_list <- msg_list[!unchanged]
  }

  if (isFALSE(keep_in_mem)) {

    rm(msg_list)

    if (!mute) {
      cat(paste0("\n::mRpostman: fetch operation is complete.\n")) # v0.3.2
      # using the folder name without any transformation
    }

    return(TRUE)

  } else {
    return(msg_list)
  }

}


# The metadata attributes fetched by default: all of them, minus the
# extension attributes whose capability the server does not advertise.
#' @noRd
default_metadata_attributes <- function(attributes, ext_caps, caps) {
  needs <- ext_caps[toupper(attributes)]
  attributes[is.na(needs) | needs %in% caps]
}
