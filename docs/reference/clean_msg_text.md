# Extract text from MIME level

Extract text from MIME level

## Usage

``` r
clean_msg_text(msg_list, encoding = NULL)
```

## Arguments

  - msg\_list:
    
    A `list` with the MIME level 1 of the body or text content of the
    messages fetched with [`ImapCon$fetch_body()`](#method-fetch_body)
    or [`ImapCon$fetch_text()`](#method-fetch_text).

  - encoding:
    
    `NULL` (default) or the transfer encoding of the text, when the
    fetched content does not carry its own `Content-Transfer-Encoding`
    header: `"quoted-printable"`, `"base64"`, or one of `"7bit"`,
    `"8bit"` and `"binary"` for text that is not encoded. It applies to
    every element of `msg_list`.

## Value

A `list` containing the decoded messages if applicable.

## Details

The transfer encoding is taken, in this order, from the `encoding`
argument, from the `Content-Transfer-Encoding` header of the text part
when the fetched content includes it, and from the text itself. The last
case is a guess: a body fetched with `fetch_text()` or with
`fetch_body(mime_level = 1)` carries no MIME headers, and ordinary text
such as `"k=20 and n=41"` is also valid quoted-printable. Such text is
decoded only when it shows clear signs of the encoding (see
`decode_mime_text`). `ImapCon$message_text()` avoids the guess: it reads
the structure of each message on the server, fetches the text part, and
decodes it with the encoding and the character set the message declares.

## References

Moore, K. (1996), MIME (Multipurpose Internet Mail Extensions) Part
Three: Message Header Extensions for Non-ASCII Text, RFC 2047, November
1996, https://tools.ietf.org/html/rfc2047.

Freed, N., Borenstein, N. (1996), Multipurpose Internet Mail Extensions
(MIME) Part One: Format of Internet Message Bodies, RFC 2045, November
1996, https://tools.ietf.org/html/rfc2045.

Internal parts of this object, regarding the quoted printable type, were
borrowed from https://github.com/hrbrmstr/hrbrmisc/blob/master/R/qp.r
with slight modifications.

## Examples

``` r
if (FALSE) { # \dontrun{
ids <- con$search_since(date_char = "01-Apr-2020", use_uid = TRUE)

fetch_res <- ids %>%
  con$fetch_body(use_uid = TRUE, mime_level = 1L)

clean_text_list <- clean_msg_text(msg_list = fetch_res)
} # }
```
