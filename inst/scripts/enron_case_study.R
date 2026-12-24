# Case study of the "enron" vignette: a subset of the Enron corpus is loaded
# into the Docker sandbox, retrieved over IMAP and analyzed.
#
# Prerequisites: the sandbox container on imap://localhost:1430 (see
# vignette("sandbox")) and the packages dplyr, tidyr, stringr, tidytext,
# ggplot2, igraph, tidygraph and ggraph. The corpus is downloaded once
# (423 MB) and cached by enron_sandbox().
#
# Usage:
#   Rscript enron_case_study.R [output directory] [user name]
# The user name must be one that was not used before on the container,
# because the server keeps one mailbox per user name. The script writes
# enron-results.rds, sentiment.png and network.png to the output directory.

## ---- arguments ----
args <- commandArgs(trailingOnly = TRUE)
out_dir  <- if (length(args) >= 1) args[1] else "."
username <- if (length(args) >= 2) args[2] else "enron"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

## ---- setup ----
library(mRpostman)
library(dplyr)
library(tidyr)
library(stringr)

con <- configure_imap(url = "imap://localhost:1430",
                      username = username, password = "sandbox",
                      use_ssl = FALSE)

## ---- ingest ----
custodians <- c("kaminski-v", "lay-k", "skilling-j")

t_ingest <- system.time(
  manifest <- enron_sandbox(con,
                            custodians  = custodians,
                            sent_since  = "2000-01-01",
                            sent_before = "2002-07-01",
                            ask = FALSE) # authorizes the one-time download
)

## ---- check ----
# the server holds what the manifest says was uploaded
for (cust in custodians) {
  con$select_folder(cust, mute = TRUE)
  stopifnot(con$esearch_count(flag = "ALL") ==
              sum(manifest$custodian == cust & manifest$appended))
}

## ---- search ----
con$select_folder("kaminski-v", mute = TRUE)
q4      <- con$query(sent >= "2001-10-01" & sent < "2002-01-01")
ids_sec <- con$query(text == "SEC")
ids_all <- con$query(verbatim("ALL"))

## ---- fetch ----
# one header field, unfolded first: a field may continue on lines that start
# with a space or a tab (RFC 5322, section 2.2.3).
# a few headers of the corpus carry undeclared 8-bit bytes, read as Latin-1
header_field <- function(h, field) {
  if (!validUTF8(h)) h <- iconv(h, from = "latin1", to = "UTF-8")
  h <- gsub("\r?\n[ \t]+", " ", h)
  m <- str_match(h, regex(paste0("^", field, ":[ \t]*(.*?)\r?$"),
                          multiline = TRUE))[, 2]
  str_squish(coalesce(m, ""))
}

fetch_folder <- function(con, folder) {
  con$select_folder(folder, mute = TRUE)
  ids <- con$query(verbatim("ALL"))
  hdr <- con$fetch_header(msg_id = ids)
  txt <- clean_msg_text(con$fetch_body(msg_id = ids, mime_level = 1L))
  tibble(custodian = folder,
         id      = ids,
         date    = vapply(hdr, header_field, "", field = "Date"),
         from    = vapply(hdr, header_field, "", field = "From"),
         to      = vapply(hdr, header_field, "", field = "To"),
         subject = vapply(hdr, header_field, "", field = "Subject"),
         body    = unlist(txt))
}

t_fetch <- system.time(
  fetched <- bind_rows(lapply(custodians, fetch_folder, con = con))
)

## ---- corpus ----
corpus <- fetched %>%
  mutate(day = as.Date(strptime(date, "%a, %d %b %Y %H:%M:%S %z", tz = "UTC")),
         day = coalesce(day, as.Date(strptime(date, "%d %b %Y %H:%M:%S %z",
                                              tz = "UTC")))) %>%
  filter(!is.na(day), day >= as.Date("2000-01-01"), day <= as.Date("2002-06-30"))
n_dated <- nrow(corpus)

# the sent folders of one person hold copies of the same message ("sent",
# "sent_items", "_sent_mail" and others): one copy of each is kept
corpus <- corpus %>% distinct(from, date, to, subject, body, .keep_all = TRUE)

## ---- sentiment ----
library(tidytext)
library(ggplot2)

sentiment <- corpus %>%
  select(id, custodian, day, body) %>%
  unnest_tokens(word, body) %>%
  anti_join(stop_words, by = "word") %>%
  inner_join(get_sentiments("bing"), by = "word",
             relationship = "many-to-many") %>%
  mutate(month = as.Date(format(day, "%Y-%m-01"))) %>%
  count(month, sentiment) %>%
  pivot_wider(names_from = sentiment, values_from = n, values_fill = 0) %>%
  mutate(net = (positive - negative) / (positive + negative))

## ---- sentiment-figure ----
milestones <- tibble(
  when  = as.Date(c("2001-08-14", "2001-10-16", "2001-12-02")),
  label = c("Skilling resigns", "Restatement", "Bankruptcy"))

p_sentiment <- ggplot(sentiment, aes(month, net)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1.4) +
  geom_vline(data = milestones, aes(xintercept = when), linetype = 2) +
  geom_text(data = milestones,
            aes(x = when, y = max(sentiment$net), label = label),
            angle = 90, vjust = -0.4, hjust = 1, size = 3) +
  labs(x = NULL, y = "net sentiment (Bing)") +
  theme_minimal(base_size = 11)

## ---- network ----
library(igraph)
library(tidygraph)
library(ggraph)

address <- "[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+"
edge_list <- function(x) {
  x %>%
    transmute(from = str_extract(from, address), to = to) %>%
    separate_rows(to, sep = ",") %>%
    mutate(to = str_extract(to, address)) %>%
    filter(!is.na(from), !is.na(to), from != to) %>%
    count(from, to, name = "weight")
}

edges <- edge_list(corpus)
g <- graph_from_data_frame(edges)
out_degree <- sort(degree(g, mode = "out"), decreasing = TRUE)

# the same ranking without the messages sent to more than 20 addresses
n_recipients <- str_count(corpus$to, "@")
g20 <- graph_from_data_frame(edge_list(corpus[n_recipients <= 20, ]))
out_degree20 <- sort(degree(g20, mode = "out"), decreasing = TRUE)

## ---- network-figure ----
# pairs that exchanged at least three messages, largest connected component
min_weight <- 3
gw <- subgraph_from_edges(g, E(g)[E(g)$weight >= min_weight])
cw <- components(gw, mode = "weak")
gw <- induced_subgraph(gw, which(cw$membership == which.max(cw$csize)))

senders <- unique(edges$from)
labeled <- names(head(sort(degree(gw, mode = "out"), decreasing = TRUE), 10))
gt <- as_tbl_graph(gw) %>%
  mutate(outdeg = centrality_degree(mode = "out"),
         role = ifelse(name %in% senders, "sender", "recipient only"),
         lbl = ifelse(name %in% labeled, sub("@enron.com", "", name), NA))

set.seed(3501)
p_network <- ggraph(gt, layout = "stress") +
  geom_edge_link(aes(edge_width = weight, edge_alpha = weight),
                 color = "grey50", show.legend = FALSE) +
  scale_edge_width(range = c(0.15, 1.8)) +
  scale_edge_alpha(range = c(0.15, 0.55)) +
  geom_node_point(aes(size = outdeg, color = role)) +
  scale_size(range = c(0.8, 9), guide = "none") +
  scale_color_manual(values = c("recipient only" = "grey35",
                                "sender" = "#2C7FB8"), name = NULL) +
  geom_node_text(aes(label = lbl), size = 2.7, repel = TRUE,
                 max.overlaps = Inf, seed = 3501, segment.color = "grey70") +
  theme_graph(base_family = "sans") +
  theme(legend.position = "bottom", legend.text = element_text(size = 8))

## ---- save ----
ggsave(file.path(out_dir, "sentiment.png"), p_sentiment,
       width = 7, height = 3.4, dpi = 110)
ggsave(file.path(out_dir, "network.png"), p_network,
       width = 7, height = 5.2, dpi = 110)

ok <- manifest[manifest$appended, ]
ingest_table <- ok %>%
  group_by(custodian) %>%
  summarise(messages = n(),
            size_mb  = round(sum(size) / 2^20, 1),
            earliest = as.character(min(as.Date(date), na.rm = TRUE)),
            latest   = as.character(max(as.Date(date), na.rm = TRUE)),
            .groups = "drop")

shown <- which(nzchar(corpus$subject) & !grepl(":", corpus$subject, fixed = TRUE))[1:3]

saveRDS(list(
  ingest_table = as.data.frame(ingest_table),
  n_selected   = nrow(manifest),
  n_ingested   = sum(manifest$appended),
  mb_ingested  = sum(ok$size) / 2^20,
  t_ingest     = unname(t_ingest["elapsed"]),
  q4_2001      = length(q4),
  sec_mentions = length(ids_sec),
  kaminski_all = length(ids_all),
  n_fetched    = nrow(fetched),
  n_dated      = n_dated,
  n_distinct   = nrow(corpus),
  t_fetch      = unname(t_fetch["elapsed"]),
  corpus_head  = data.frame(custodian = corpus$custodian[shown],
                            day     = as.character(corpus$day[shown]),
                            from    = strtrim(corpus$from[shown], 24),
                            subject = strtrim(corpus$subject[shown], 32)),
  sentiment    = as.data.frame(sentiment),
  n_addresses  = vcount(g),
  n_pairs      = ecount(g),
  out_degree   = head(out_degree, 8),
  n_mass       = sum(n_recipients > 20),
  out_degree20 = head(out_degree20, 8),
  min_weight   = min_weight,
  n_recurring  = vcount(gw),
  versions     = c(mRpostman = as.character(packageVersion("mRpostman")),
                   libcurl   = curl::curl_version()$version,
                   R         = paste(R.version$major, R.version$minor, sep = ".")),
  run_date     = as.character(Sys.Date())
), file.path(out_dir, "enron-results.rds"), version = 2)

cat(sprintf("ingested %d messages in %.0f s, corpus of %d distinct messages\n",
            sum(manifest$appended), t_ingest["elapsed"], nrow(corpus)))
