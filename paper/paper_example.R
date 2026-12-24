# Produces the output shown in the Summary of paper.md.
# Needs the Docker sandbox of the package (see vignette("sandbox")):
#   docker run -d --name mrpostman-sandbox -p 127.0.0.1:1430:143 mrpostman-sandbox
# The server keeps one mailbox per user name: use a name that was not used
# before on the container (the corpus depends on the seed, not on the name).
library(mRpostman)

con <- configure_imap(url = "imap://localhost:1430", username = "joss",
                      password = "sandbox", use_ssl = FALSE, mute = TRUE)
info <- populate_sandbox(con, n = 200, seed = 1, mute = TRUE)
con$select_folder("INBOX")

ids <- con$query(subject == "invoice" & flag != "SEEN" & size > 2000)
length(ids)

txt <- con$message_text(ids)
str(txt, vec.len = 1, nchar.max = 60)
