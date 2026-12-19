# Decode RFC 2047 quoted-printable and base64 MIME encoded text

Decode RFC 2047 quoted-printable and base64 MIME encoded text

## Usage

``` r
decode_mime_text(string, charset = NULL, encoding = NULL)
```

## Arguments

  - string:
    
    A `character` vector containing a string to be decoded.

  - charset:
    
    A `character` string with the charset declared in the MIME
    `Content-Type`. When supplied it is honored (via `apply_charset()`)
    instead of the legacy heuristic detection.

  - encoding:
    
    `NULL` (default) or the transfer encoding of the text, when it is
    known: `"quoted-printable"`, `"base64"`, or one of `"7bit"`,
    `"8bit"` and `"binary"` for text that is not encoded. With `NULL`
    the encoding is guessed, and quoted-printable is only assumed when
    the text shows clear signs of it (see Details).

## Value

A decoded `character` vector if applicable.

## Details

Text does not say which transfer encoding it is in, and ordinary text
can look like quoted-printable: in `"k=20 and n=41"` both `=20` and
`=41` are valid escapes. When `encoding` is `NULL`, the text is
therefore decoded as quoted-printable only if every `=` in it opens an
escape (two upper-case hexadecimal digits) or a soft line break, and at
least one of them could hardly be anything else: a soft line break, an
encoded equals sign (`=3D`), or an encoded non-ASCII byte (`=80` to
`=FF`). Pass `encoding` whenever the message says what it is.

## Note

The RFC 2047 (Moore, 1996) presents an encoded-word syntax to be used by
e-mail clients to display body text and header information in character
sets other than ASCII. According to the manual, non-ASCII content is
encoded as an ASCII text string as follows:
`=?<charset>?<encoding>?<encoded-text>?=`. The encoding can be of two
types: "B" for "BASE64", or "Q" for quoted- printable content (Freed and
Borenstein, 1996). Besides the standard RFC 2047 decoding, this function
also enables users to decode content that does not strictly follow the
`=?<charset>?<encoding>?<encoded-text>?=` RFC 2047 syntax, i.e. cases
where only the encoded text part is present, such as the
quoted-printable pattern in the string `"Estat=EDstica"` (Estatística,
which is the equivalent word, in Portuguese, for Statistics).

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
