---
title: 'mRpostman: a complete IMAP4rev2 client and reproducible e-mail laboratory for R'
tags:
  - R
  - IMAP
  - e-mail
  - text analysis
  - reproducible research
authors:
  - name: Allan V. C. Quadros
    orcid: 0000-0003-3250-5380
    affiliation: 1
affiliations:
  - name: Coggin College of Business, University of North Florida, United States
    index: 1
date: 25 December 2026
bibliography: paper.bib
---

# Summary

`mRpostman` is an R package that retrieves e-mail from a mail server and returns it as R objects. It reaches the server through the Internet Message Access Protocol (IMAP), the standard through which mail servers give access to stored messages [@rfc3501; @rfc9051]. The package implements every command of IMAP4rev2, the current revision of the protocol, and also works with servers that offer only the previous revision, IMAP4rev1. Message identifiers are returned as integer vectors, envelope fields such as sender, subject, and date as data frames, and message text as decoded character strings. Beyond searching and fetching, the package manages folders and flags, lists and downloads attachments, uploads messages, sorts messages and groups them into conversations on the server, and waits for new mail.

The package also provides a laboratory, a test server of known contents that runs in a Docker container on the user's machine and on which retrieval code is developed and checked. `populate_sandbox()` fills it with synthetic messages determined by a seed, and other functions load existing message files, such as the Enron corpus [@klimt2004enron]. Another person can rerun code developed on this test server without access to a live account.

A search is written as an R expression, which the package translates into IMAP search criteria for the server to run, so only the matching messages are transferred. The example below fills the test server with 200 synthetic messages from seed 1, searches for the unread messages larger than 2,000 bytes whose subject contains the word invoice, and fetches their decoded text.

```r
library(mRpostman)
con <- configure_imap(url = "imap://localhost:1430", username = "joss",
                      password = "sandbox", use_ssl = FALSE, mute = TRUE)
info <- populate_sandbox(con, n = 200, seed = 1, mute = TRUE)
con$select_folder("INBOX")

ids <- con$query(subject == "invoice" & flag != "SEEN" & size > 2000)
txt <- con$message_text(ids)
str(txt, vec.len = 1, nchar.max = 60)
#> 'data.frame':	1 obs. of  6 variables:
#>  $ uid     : int 96
#>  $ part    : chr "1"
#>  $ type    : chr "text/plain"
#>  $ charset : chr "utf-8"
#>  $ encoding: chr "quoted-printable"
#>  $ text    : chr "Thanks for the quick turnaround on the last"| __truncated__
```

One message of the 200 satisfies the three conditions, and because the seed fixes the corpus, these lines return the same row whenever they are run on an empty mailbox.

# Statement of need

Studies of communication networks, of organizational language, and of mailing-list communities use e-mail as data, and each begins by retrieving messages from a mail server. IMAP is the protocol that mail servers offer for that purpose, whichever provider runs them. A researcher who works in R therefore needs a client that issues every command of the protocol, so that the same code reaches any mailbox and no step is left to another language.

`mRpostman` issues the 28 commands of IMAP4rev2 and the 25 commands of IMAP4rev1, and it speaks the protocol directly, so it is not tied to one provider. A researcher writes a search as an R expression, as in the example above, without the syntax of the protocol, and receives the results as vectors and data frames. Search, sorting, and counting are left to the server, so a study that needs part of a large mailbox transfers only that part.

The package also makes the retrieval step repeatable, because the expected result of a search on the synthetic corpus is known before the code runs. Code developed on the test server then runs on a live account with only the connection settings changed.

# State of the field

In R, the other packages that retrieve mail are built on the web API of one provider, `gmailr` [@gmailr] for Gmail and `Microsoft365R` [@Microsoft365R] for Microsoft 365, and each works only with the servers of that provider. The packages `blastula` [@blastula] and `emayili` [@emayili] send mail and do not read it. `mRpostman` has been on CRAN since August 2019 and works with any server that speaks IMAP. An earlier CRAN package that used the protocol, `edeR` [@edeR], called the Python library `imaplib` [@imaplib] through Java, was written for Gmail alone, and was archived in April 2022. A search of the titles and descriptions of all CRAN packages finds no other package that retrieves mail over IMAP in December 2026, so there is no other R project to which this functionality could be contributed.

Python offers `imaplib` in its standard library, whose methods return the server replies for the caller to parse, and `IMAPClient` [@imapclientdocs], which parses them. `mRpostman` returns values prepared for analysis and provides a test server in which retrieval code can be compared with a mailbox of known contents.

@quadros2024jors described version 1.1.0 of the package, which covered most of IMAP4rev1 and was used on live accounts. That article stated that several commands of the protocol were not implemented and that the package had been tested only on accounts at mail providers, so its tests could not be reproduced. The software described here, version 3.1.0, was redesigned to remove both limitations. It implements every command of both revisions of the protocol, and on the test server another person can rerun both the tests of the package and an analysis built on it.

# Software design

IMAP is a stateful protocol, and the package keeps that state in one place. An R6 class [@R6], `ImapCon`, holds what the protocol keeps per connection: the authenticated session, the selected folder, and the optional features, called capabilities, that the server announced. Its 105 public methods cover the commands of both revisions of the protocol, some of which, such as `LOGIN`, are sent when a connection opens. The functions that compose search criteria and decode replies hold no state, so they are tested with text alone.

![Path of the `query()` call of the Summary example on the test server. Solid arrows are calls and dashed arrows are returns. Monospaced labels show what is passed at a step, and italic labels describe a step.\label{fig:architecture}](figures/architecture.png)

\autoref{fig:architecture} follows the query of the Summary through these parts. `query()` captures the expression without evaluating it and translates it into IMAP search criteria. Field names such as `subject` have their meaning only on the left side of a comparison, and the rest of the expression is evaluated in R before the criteria are sent.

The transport is delegated to the C library libcurl through the `curl` package [@curl]. `mRpostman` thereby inherits TLS, certificate verification, and the authentication mechanisms, OAuth 2.0 included. In exchange, libcurl treats IMAP as a sequence of independent requests, and its handling of replies differs between versions, some of which cut a long reply line. The package therefore rebuilds every reply in the order in which the server sent it and detects a cut line. A search whose reply was cut is repeated in pieces until the result is whole.

Commands such as `IDLE`, which keeps a connection open while the server reports events [@rfc2177], do not fit the request model. For these, the package implements a socket layer in C over a connection that libcurl opens and secures, and it conducts the dialogue itself.

The package prefers an error to a result that may be wrong, so a reply that arrives without data it announced is an error and is not parsed into a partial result. Optional extensions are checked against the announced capabilities before a command is sent, so an unsupported request fails with a message that names the missing capability. Commands whose repetition would repeat their effect, such as `COPY` and `APPEND`, are not sent again when a failure occurs after the command was sent, because the server may have executed it. `message_text()` locates the text part through the structure that the server reports (`BODYSTRUCTURE`) and decodes it with the transfer encoding [@rfc2045] and the character set declared there.

The test server is a container that runs the open-source IMAP server Dovecot, and the corpus generator records the sender, subject, date, and flags of each message, together with indicators of a large body, an attachment, and a reply. The corpus is uploaded with the package's own `append_msg()` method, and the result of a search or a fetch can then be compared with that record. `ingest_maildir()` loads a directory of message files into the same server, and `enron_sandbox()` downloads the Enron corpus, selects messages by mailbox owner, folder, and date, and loads them with one folder per owner. The tests that do not need the test server run offline on recorded server replies, including the reply layouts recorded under three libcurl versions.

# Research impact statement

The package has been used in published research by @lohaus2022, who analyzed the sender addresses and subject lines of about 28,000 messages sent between 2012 and 2020 to a German mailing list for International Relations scholars. They report that the messages were imported into R and processed with tools for quantitative text analysis, and they cite `mRpostman` among these tools. The chapter on working with e-mail of a book on work automation with R includes `mRpostman`, with example code, among the packages for reading e-mail [@tang2026].

The package is developed in a public repository, where 16 of the 17 issues were opened by users other than the author, and the RStudio CRAN mirror recorded 50,091 downloads up to 18 December 2026. The team that maintains CRAN has used the package since late 2023 to extract reported issues from its e-mail (personal communication), and the changelog of version 1.1.2 records a correction that the team proposed. A multinational company has used the package since 2020, at first in a pipeline that reads data files sent to a corporate mailbox as e-mail attachments (personal communication).

Work on the package has also produced contributions to the software it depends on. A correction to the handling of response headers was merged into the `curl` package (pull request 452 of jeroen/curl). A change to the way libcurl delivers large `SEARCH` replies (pull request 22436 of curl/curl) and a report on its handling of `FETCH` replies (issue 23693) are open in the libcurl project.

# AI usage disclosure

No generative AI tools were used in the development of the software, in the writing of this manuscript, or in the preparation of supporting materials.

# References
