# =============================================================================
# retrieve_fulltext.R
#
# Automated full-text retrieval from a RIS file.
#
# Pipeline:
#   1. Parse RIS, extract DOIs (recover missing ones by title via Crossref)
#   2. Query OpenAlex for OA status and cached-content availability
#   3. Download PDFs: OpenAlex content archive, then open-access locations
#   4. Validate every file (%PDF magic bytes, plausible size)
#   5. Write a worklist of what still needs manual/ILL retrieval
#
# Usage:
#   Rscript retrieve_fulltext.R refs.ris pdfs/ you@berkeley.edu [openalex_key]
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(purrr); library(stringr); library(synthesisr)
})
library(synthesisr)
library(revtools)
ris_path <- "data/abstracts_include.ris"
out_dir  <- "data/pdfs/openalex"
email    <- "agkeller@berkeley.edu"
oa_key   <- NA            

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
log_path <- file.path(out_dir, "_retrieval_log.csv")

UA <- paste0("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) ",
             "AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0.0.0 Safari/537.36")
options(HTTPUserAgent = UA)         # also covers any download.file fallback

# ---------------------------------------------------------------- helpers ----

valid_pdf <- function(path, min_bytes = 10000) {
  if (!file.exists(path) || file.size(path) < min_bytes) return(FALSE)
  identical(readBin(path, "raw", 4), charToRaw("%PDF"))
}

safe_name <- function(x) gsub("[^A-Za-z0-9._-]", "_", x)

# ---- file naming: firstauthor_year_first-three-content-words ----------------

first_author <- function(x) {
  if (is.na(x) || !nzchar(trimws(as.character(x)))) return(NA_character_)
  a <- trimws(unlist(strsplit(as.character(x), "\\s*(;|\\band\\b)\\s*")))[1]
  if (is.na(a) || !nzchar(a)) return(NA_character_)
  # "Keller, A.G." -> Keller ; "A.G. Keller" -> Keller
  surname <- if (grepl(",", a)) sub(",.*$", "", a) else sub("^.*\\s", "", a)
  surname <- gsub("[^A-Za-z]", "", surname)
  if (nzchar(surname)) surname else NA_character_
}

STOPWORDS <- c("the","and","for","with","from","into","using","used","their",
               "this","that","have","been","were","was","are","its","via",
               "towards","toward","based","case","study","studies","new",
               "approach","approaches","analysis","review","role","effects",
               "effect","among","between","under","over","within","across")

short_title <- function(x, n = 3) {
  if (is.na(x) || !nzchar(trimws(as.character(x)))) return(NA_character_)
  w <- unlist(strsplit(gsub("[^a-z0-9 ]", " ", tolower(as.character(x))), "\\s+"))
  w <- w[nchar(w) > 3 & !(w %in% STOPWORDS)]
  if (!length(w)) return(NA_character_)
  paste(w[seq_len(min(n, length(w)))], collapse = "_")
}

make_stems <- function(df) {
  au <- vapply(df$author, first_author, character(1), USE.NAMES = FALSE)
  ti <- vapply(df$title,  short_title,  character(1), USE.NAMES = FALSE)
  yr <- gsub("[^0-9]", "", as.character(df$year))
  yr[nchar(yr) != 4] <- NA_character_
  
  # assemble whatever pieces exist, in order
  stem <- mapply(function(a, y, t, d, ttl) {
    parts <- c(a, y, t)
    parts <- parts[!is.na(parts) & nzchar(parts)]
    if (length(parts)) paste(parts, collapse = "_")
    else if (!is.na(d)) safe_name(d)
    else safe_name(substr(ttl, 1, 50))
  }, au, yr, ti, df$doi, df$title, USE.NAMES = FALSE)
  
  stem <- safe_name(stem)
  stem <- substr(stem, 1, 100)                 # keep filesystem-safe lengths
  
  # disambiguate any repeats: ..._b, ..._c
  dup <- stats::ave(seq_along(stem), stem, FUN = seq_along)
  ifelse(dup > 1, paste0(stem, "_", letters[pmin(dup, 26)]), stem)
}

# httr2 with a browser UA, redirect following and retries
try_download <- function(url, dest, timeout = 90) {
  if (is.na(url) || !nzchar(url)) return(FALSE)
  ok <- FALSE
  try({
    httr2::request(url) |>
      httr2::req_user_agent(UA) |>
      httr2::req_headers(Accept = "application/pdf,*/*") |>
      httr2::req_timeout(timeout) |>
      httr2::req_retry(max_tries = 3, backoff = ~ 2) |>
      httr2::req_error(is_error = function(resp) FALSE) |>   # handle status ourselves
      httr2::req_perform(path = dest)
    ok <- valid_pdf(dest)
  }, silent = TRUE)
  if (!ok && file.exists(dest)) unlink(dest)
  ok
}

# ------------------------------------------------------- 1. parse the RIS ----

refs <- read_bibliography(ris_path) |> as.data.frame()

doi_col   <- intersect(c("doi", "DO", "DI"), names(refs))[1]
title_col <- intersect(c("title", "TI", "T1"), names(refs))[1]
if (is.na(title_col)) stop("No title column found in the RIS.")

refs$doi   <- if (!is.na(doi_col)) tolower(trimws(refs[[doi_col]])) else NA_character_
refs$title <- refs[[title_col]]
refs$doi   <- sub("^https?://(dx\\.)?doi\\.org/", "", refs$doi)
refs$doi[refs$doi == "" | refs$doi == "na"] <- NA_character_

# author and year, under whatever names the RIS reader produced
auth_col <- intersect(c("author", "authors", "AU", "A1"), names(refs))[1]
year_col <- intersect(c("year", "date", "PY", "Y1"), names(refs))[1]
refs$author <- if (!is.na(auth_col)) as.character(refs[[auth_col]]) else NA_character_
refs$year   <- if (!is.na(year_col)) as.character(refs[[year_col]]) else NA_character_

message(sprintf("%d references, %d with DOIs (%.0f%%)",
                nrow(refs), sum(!is.na(refs$doi)), 100 * mean(!is.na(refs$doi))))

# --------------------------------------- 1b. what do we already have? --------
# Decided up front, so nothing already on disk costs a single network call.

refs$stem   <- make_stems(refs)
refs$dest   <- file.path(out_dir, paste0(refs$stem, ".pdf"))
refs$file   <- NA_character_
refs$source <- NA_character_

cat("\nFilename preview:\n")
print(utils::head(data.frame(stem = refs$stem), 8), row.names = FALSE)
cat("\n")

already <- vapply(refs$dest, valid_pdf, logical(1))
refs$file[already]   <- refs$dest[already]
refs$source[already] <- "cached"

message(sprintf("%d already on disk, %d to attempt", sum(already), sum(!already)))

todo_idx <- which(!already)
if (length(todo_idx) == 0) message("Nothing to do.")

# --------------------------- 1c. recover missing DOIs (only for the todo) ----

missing <- intersect(todo_idx, which(is.na(refs$doi)))
if (length(missing) > 0 && requireNamespace("rcrossref", quietly = TRUE)) {
  message("Recovering ", length(missing), " missing DOIs via Crossref ...")
  for (i in missing) {
    hit <- tryCatch(rcrossref::cr_works(query.bibliographic = refs$title[i],
                                        limit = 1)$data,
                    error = function(e) NULL)
    if (!is.null(hit) && nrow(hit) > 0 && !is.na(hit$title[1])) {
      a <- gsub("[^a-z0-9 ]", "", tolower(refs$title[i]))
      b <- gsub("[^a-z0-9 ]", "", tolower(hit$title[1]))
      if (utils::adist(a, b) / max(nchar(a), 1) < 0.15) refs$doi[i] <- tolower(hit$doi[1])
    }
    Sys.sleep(0.2)
  }
  # stems only fall back to the DOI when author/year/title were all missing,
  # so recompute for those rows
  refs$stem <- make_stems(refs)
  refs$dest <- file.path(out_dir, paste0(refs$stem, ".pdf"))
  message(sprintf("  now %d with DOIs", sum(!is.na(refs$doi))))
}

# ------------------------------------------------- 2. query OpenAlex once ----

dois <- unique(na.omit(refs$doi[todo_idx]))
message("Querying OpenAlex for ", length(dois), " DOIs ...")

fetch_batch <- function(b) tryCatch(
  openalexR::oa_fetch(entity = "works", doi = b, mailto = email, verbose = FALSE),
  error = function(e) { message("  batch failed: ", conditionMessage(e)); NULL })

works <- split(dois, ceiling(seq_along(dois) / 50)) |>
  map(fetch_batch) |> compact() |> bind_rows()

pick <- function(df, cands) {
  hit <- intersect(cands, names(df))
  if (length(hit)) df[[hit[1]]] else rep(NA, nrow(df))
}

meta <- tibble(
  doi       = sub("^https?://(dx\\.)?doi\\.org/", "", tolower(pick(works, "doi"))),
  work_id   = sub("^https://openalex\\.org/", "", pick(works, c("id", "ids.openalex"))),
  oa_status = pick(works, c("oa_status", "open_access.oa_status")),
  pdf_url   = pick(works, c("pdf_url", "best_oa_location.pdf_url",
                            "best_oa_location.url_for_pdf")),
  pmcid     = pick(works, c("pmcid", "ids.pmcid"))
) |> distinct(doi, .keep_all = TRUE)

refs <- left_join(refs, meta, by = "doi")
message(sprintf("  OpenAlex matched %d, of which %d report a PDF url",
                sum(!is.na(refs$work_id)), sum(!is.na(refs$pdf_url))))

# -------------------------------------------------------- 3. download loop ----

message("Downloading ...")
pb <- utils::txtProgressBar(min = 0, max = length(todo_idx), style = 3)

for (n in seq_along(todo_idx)) {
  i <- todo_idx[n]
  utils::setTxtProgressBar(pb, n)
  dest <- refs$dest[i]
  
  if (valid_pdf(dest)) {                 # may have appeared via a renamed DOI
    refs$file[i] <- dest; refs$source[i] <- "cached"; next
  }
  
  # (a) OpenAlex content archive -- $0.01/file, needs a key
  if (!is.na(oa_key) && !is.na(refs$work_id[i])) {
    u <- sprintf("https://content.openalex.org/works/%s.pdf?api_key=%s",
                 refs$work_id[i], oa_key)
    if (try_download(u, dest)) {
      refs$file[i] <- dest; refs$source[i] <- "openalex_archive"; Sys.sleep(0.3); next
    }
  }
  
  # (b) open-access location from OpenAlex
  if (!is.na(refs$pdf_url[i]) && try_download(refs$pdf_url[i], dest)) {
    refs$file[i] <- dest; refs$source[i] <- "oa_location"; Sys.sleep(1); next
  }
  
  # (c) Europe PMC, for anything with a PMC id
  if (!is.na(refs$pmcid[i])) {
    pid <- sub("^.*PMC", "PMC", refs$pmcid[i])
    u <- sprintf("https://europepmc.org/articles/%s?pdf=render", pid)
    if (try_download(u, dest)) {
      refs$file[i] <- dest; refs$source[i] <- "europepmc"; Sys.sleep(1); next
    }
  }
  
  # (d) Unpaywall, as a second opinion
  if (!is.na(refs$doi[i]) && requireNamespace("roadoi", quietly = TRUE)) {
    up <- tryCatch(roadoi::oadoi_fetch(refs$doi[i], email = email),
                   error = function(e) NULL)
    u <- tryCatch(up$best_oa_location[[1]]$url_for_pdf[1], error = function(e) NA)
    if (!is.null(u) && !is.na(u) && try_download(u, dest)) {
      refs$file[i] <- dest; refs$source[i] <- "unpaywall"
    }
    Sys.sleep(1)
  }
  
  if (n %% 25 == 0) {                   # checkpoint, so a crash loses little
    write.csv(refs[, c("title","doi","work_id","oa_status","source","file")],
              log_path, row.names = FALSE)
  }
}
close(pb)

# ------------------------------------------------------ 4. report and log ----

got <- !is.na(refs$file)
message(sprintf("\nHave %d of %d (%.0f%%)", sum(got), nrow(refs), 100 * mean(got)))
print(table(refs$source, useNA = "no"))
cat("\nBy OA status:\n"); print(table(refs$oa_status, got, useNA = "ifany"))

write.csv(refs[, c("stem","title","author","year","doi","work_id",
                   "oa_status","source","file")],
          log_path, row.names = FALSE)

todo <- refs[!got, c("stem", "title", "doi", "oa_status")]
if (nrow(todo) > 0) {
  todo$library_lookup <- ifelse(is.na(todo$doi), NA, paste0("https://doi.org/", todo$doi))
  todo <- todo[order(todo$oa_status), ]      # open-access failures first: retryable
  write.csv(todo, file.path(out_dir, "_needs_manual_retrieval.csv"), row.names = FALSE)
  message(nrow(todo), " still missing -> _needs_manual_retrieval.csv")
}
