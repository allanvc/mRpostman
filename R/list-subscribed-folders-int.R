#' @description List the subscribed mail folders in a mailbox (INTERNAL HELPER)
#' @param retries Number of attempts to connect and execute the command.
#' @noRd
list_subscribed_folders_int <- function(self, retries) {

  check_args(retries = retries) # we have to pass
  #.. the argg as arg = arg, in order to the check_argg capture the names

  # forcing retries as an integer
  retries <- as.integer(retries)

  url <- self$con_params$url

  # isolating the handle
  h <- self$con_handle

  # IMAP4rev2 removed LSUB: where the server has the extended LIST (RFC 5258,
  # part of IMAP4rev2), the subscribed folders are asked for through it
  caps <- toupper(get_server_capabilities(self, retries = retries))
  customrequest <- subscribed_list_request(caps)
  response <- imap_exec(self, customrequest = customrequest,
                        retries = retries)$response
  # LSUB shares the LIST response layout, only the command keyword differs
  final_output <- parse_folder_list(rawToChar(response$content),
                                    command = sub(" .*$", "", customrequest))

  # sanitizing

  return(final_output)

}

# The command that lists the subscribed folders on a server with these
# capabilities.
#' @noRd
subscribed_list_request <- function(caps) {
  if ("LIST-EXTENDED" %in% caps) 'LIST (SUBSCRIBED) "" "*"' else 'LSUB "" *'
}
