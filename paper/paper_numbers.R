# Reproduces the numbers quoted in paper.md. Run from the package root
# (dev/v3.1.0_git/mRpostman) with the package loaded from source.
devtools::load_all(".", quiet = TRUE)

# Software design: public methods of the session class
# (`clone` is added by R6 itself and is not counted)
length(setdiff(names(ImapCon$public_methods),
               c("initialize", "print", "clone")))                         # 105

# Software design: lines of the compiled socket layer
length(readLines("src/imap_socket.c"))                                     # 172

# State of the field: CRAN packages whose title or description mentions mail
# retrieval (checked 2026-12-24). The other match, b64, is a
# base 64 encoder that names the IMAP alphabet and retrieves no mail.
db <- tools::CRAN_package_db()
db$Package[grepl("\\b(IMAP4?|POP3|mailbox|mbox|maildir)\\b",
                 paste(db$Title, db$Description), ignore.case = TRUE)]     # "b64" "mRpostman"

# State of the field: first CRAN release of mRpostman (0.2.0, 2019-08-22) and
# archival of edeR (2022-04-04), read from the CRAN pages
readLines("https://cran.r-project.org/src/contrib/Archive/mRpostman/")  # mRpostman_0.2.0.tar.gz 2019-08-22
grep("Archived on", readLines("https://cran.r-project.org/web/packages/edeR/index.html"),
     value = TRUE)                                           # Archived on 2022-04-04

# Research impact: CRAN downloads (RStudio mirror), up to 2026-12-18
jsonlite::fromJSON(
  "https://cranlogs.r-pkg.org/downloads/total/2019-01-01:2026-12-18/mRpostman")$downloads  # 50091

# Research impact: issues (GitHub public API)
gh <- function(path) jsonlite::fromJSON(paste0("https://api.github.com/", path))
gh("search/issues?q=repo:allanvc/mRpostman+type:issue")$total_count                  # 17
gh("search/issues?q=repo:allanvc/mRpostman+type:issue+-author:allanvc")$total_count  # 16

# Research impact: upstream contributions
gh("repos/jeroen/curl/pulls/452")[c("title", "merged_at")]   # merged 2026-10-30
gh("repos/curl/curl/pulls/22436")[c("title", "state")]       # open
gh("repos/curl/curl/issues/23693")[c("title", "state")]      # open

# Title and Software design: the 28 commands of RFC 9051, section 6
# (6.1.1 to 6.4.9, with UID EXPUNGE counted under UID), each issued somewhere in R/
cmds <- c("CAPABILITY", "NOOP", "LOGOUT", "STARTTLS", "AUTHENTICATE", "LOGIN",
          "ENABLE", "SELECT", "EXAMINE", "CREATE", "DELETE", "RENAME",
          "SUBSCRIBE", "UNSUBSCRIBE", "LIST", "NAMESPACE", "STATUS", "APPEND",
          "IDLE", "CLOSE", "UNSELECT", "EXPUNGE", "SEARCH", "FETCH", "STORE",
          "COPY", "MOVE", "UID")
length(cmds)                                                               # 28
src <- unlist(lapply(list.files("R", full.names = TRUE), readLines))
# LOGIN and STARTTLS are sent by libcurl (username/password and use_ssl options)
setdiff(cmds[!vapply(cmds, function(k) any(grepl(paste0("\\b", k, "\\b"), src)), TRUE)],
        c("LOGIN", "STARTTLS"))                                            # character(0)

# Statement of need: the 25 commands of RFC 3501, section 6 (6.1.1 to 6.4.8),
# which are those above without ENABLE, NAMESPACE, IDLE, UNSELECT and MOVE,
# plus CHECK and LSUB
cmds1 <- c(setdiff(cmds, c("ENABLE", "NAMESPACE", "IDLE", "UNSELECT", "MOVE")),
           "CHECK", "LSUB")
length(cmds1)                                                              # 25
setdiff(cmds1[!vapply(cmds1, function(k) any(grepl(paste0("\\b", k, "\\b"), src)), TRUE)],
        c("LOGIN", "STARTTLS"))                                            # character(0)
