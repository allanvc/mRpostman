**mRpostman - Minor release, v3.1.0**

This release fixes several bugs and adds one method (CRAN currently has
3.0.1). Existing code keeps working; two functions gained an optional
argument.

Bug fixes:

- Searches matching thousands of messages came back incomplete, without
  a warning, on libcurl older than 8.6 (the system libcurl of Ubuntu
  22.04 and 24.04): those versions discard part of a response line
  longer than the receive buffer. The package now detects this and
  repeats the search in a form whose reply fits. Verified with libcurl
  7.81.0 and 8.14.1.
- `clean_msg_text()` and `decode_mime_text()` decoded ordinary text as
  quoted-printable ("k=20" lost its "=20") and returned an empty string
  for the plain-text part of a message with attachments.
- `copy_msg()` and other commands with a repeatable effect could be
  sent twice after a timeout.
- A search answered with an `ESEARCH` response (IMAP4rev2) returned no
  ids unless `esearch = TRUE` was set.
- `fetch_metadata()` without `attribute` failed on servers that lack the
  `PREVIEW` or `SAVEDATE` extensions.

New: `ImapCon$message_text()` (the decoded text of each message, located
through the MIME structure reported by the server), `idle(stop_on = )`,
and the `encoding` argument of `clean_msg_text()` and
`decode_mime_text()`. A new vignette ("enron") shows a case study; its
code is not evaluated at build time and it adds no dependency. Details
in NEWS.md.

## Test environments
* local Ubuntu 22.04, R 4.4.1 (R CMD check --as-cran)
* Github Actions (macOS release, Windows release, Ubuntu devel, release
  and oldrel-1): R CMD check passed on all five

## R CMD check results
The local check gives 1 WARNING and 1 NOTE that belong to the local
machine, not to the package: "A complete check needs the 'checkbashisms'
script" (the script is not installed there; the configure and cleanup
scripts are plain POSIX sh) and "unable to verify current time".

## Downstream dependencies
There are no reverse dependencies on CRAN.
