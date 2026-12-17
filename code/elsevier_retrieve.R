# =============================================================================
# elsevier_retrieve.R -- full-text retrieval via Elsevier's Article API
#
# Endpoint:  https://api.elsevier.com/content/article/doi/{doi}
# Requires:  an API key from dev.elsevier.com, plus institutional entitlement
#            (campus IP, VPN, or an institutional token from your library)
#
# Strategy, in order:
#   1. view=ENTITLED  -- cheap entitlement check, so quota is not spent on
#                        articles that will return 403 anyway
#   2. Accept: application/pdf with amsRedirect=true
#   3. Accept: text/xml as fallback. XML entitlement is frequently granted
#      where PDF is not, and for text mining it is the better artifact.
# =============================================================================

library(httr2)
library(dplyr)

api_key   <- Sys.getenv("ELSEVIER_API_KEY")      # set in .Renviron
inst_token <- Sys.getenv("ELSEVIER_INSTTOKEN")   # optional, from your library
out_dir   <- "data/pdfs/elsevier"
csv_path  <- "data/missing_pdfs.csv"

stopifnot(nzchar(api_key))
dir.create(file.path(out_dir, "pdf"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_dir, "xml"), recursive = TRUE, showWarnings = FALSE)

BASE <- "https://api.elsevier.com/content/article/doi/"

# ---------------------------------------------------------------- helpers ----

valid_pdf <- function(p, min_bytes = 10000) {
  file.exists(p) && file.size(p) >= min_bytes &&
    identical(readBin(p, "raw", 4), charToRaw("%PDF"))
}

# shared request skeleton
els_req <- function(doi) {
  r <- request(paste0(BASE, doi)) |>
    req_headers(`X-ELS-APIKey` = api_key) |>
    req_timeout(90) |>
    req_retry(max_tries = 3, backoff = ~ 2) |>
    req_error(is_error = function(resp) FALSE)      # inspect status ourselves
  if (nzchar(inst_token)) r <- req_headers(r, `X-ELS-Insttoken` = inst_token)
  r
}

# Step 1: does this key/IP have access at all? Costs one cheap call.
check_entitlement <- function(doi) {
  resp <- tryCatch(
    els_req(doi) |>
      req_url_query(view = "ENTITLED") |>
      req_headers(Accept = "application/json") |>
      req_perform(),
    error = function(e) NULL)
  if (is.null(resp)) return(NA_character_)
  if (resp_status(resp) == 200) {
    body <- tryCatch(resp_body_string(resp), error = function(e) "")
    # the ENTITLED view reports entitlement status in the payload
    if (grepl("ENTITLED", body, ignore.case = TRUE) &&
        !grepl("NOT_ENTITLED", body, ignore.case = TRUE)) "entitled" else "not_entitled"
  } else {
    paste0("http_", resp_status(resp))
  }
}

# Step 2/3: fetch one representation
fetch_one <- function(doi, accept, dest, ams = FALSE) {
  r <- els_req(doi) |> req_headers(Accept = accept)
  if (ams) r <- req_url_query(r, amsRedirect = "true")

  resp <- tryCatch(req_perform(r, path = dest), error = function(e) NULL)
  if (is.null(resp)) return(list(ok = FALSE, status = NA))

  st <- resp_status(resp)
  ok <- if (grepl("pdf", accept)) valid_pdf(dest) else
          (st == 200 && file.exists(dest) && file.size(dest) > 2000)
  if (!ok && file.exists(dest)) unlink(dest)
  list(ok = ok, status = st)
}

# ---- Zotero-style filenames: "Keller et al. - 2025 - Short title" ----------

first_surname <- function(x) {
  if (is.na(x) || !nzchar(trimws(as.character(x)))) return(NA_character_)
  a <- trimws(strsplit(as.character(x), "\\s*;\\s*")[[1]][1])
  s <- if (grepl(",", a)) sub(",.*$", "", a) else sub("^.*\\s", "", a)
  s <- gsub("[^A-Za-z-]", "", s)
  if (nzchar(s)) s else NA_character_
}

n_authors <- function(x) {
  if (is.na(x) || !nzchar(trimws(as.character(x)))) return(0L)
  length(strsplit(as.character(x), "\\s*;\\s*")[[1]])
}

zotero_stem <- function(authors, year, title, title_chars = 60) {
  sur <- first_surname(authors)
  n   <- n_authors(authors)
  
  auth <- if (is.na(sur)) "Unknown"
  else if (n == 1) sur
  else if (n == 2) paste(sur, "and al.")      # see note below
  else paste(sur, "et al.")
  
  yr <- gsub("[^0-9]", "", as.character(year))
  yr <- if (nchar(yr) >= 4) substr(yr, 1, 4) else "n.d."
  
  ti <- gsub("[/:\\\\?*|<>\"]", " ", as.character(title))   # illegal in filenames
  ti <- gsub("\\s+", " ", trimws(ti))
  ti <- substr(ti, 1, title_chars)
  ti <- sub("\\s+\\S*$", "", ti)                            # don't cut mid-word
  
  paste0(auth, " - ", yr, " - ", ti)
}

# ------------------------------------------------------------------ run ------

d <- read.csv(csv_path, stringsAsFactors = FALSE)
els <- d |> filter(publisher == "Elsevier", !is.na(doi), doi != "NA")
els <- els[6:227, ]
cat(sprintf("%d Elsevier records to attempt\n\n", nrow(els)))

log <- data.frame(doi = els$doi, entitled = NA_character_,
                  pdf_status = NA, xml_status = NA,
                  file = NA_character_, stringsAsFactors = FALSE)

pb <- txtProgressBar(0, nrow(els), style = 3)
for (i in seq_len(nrow(els))) {
  setTxtProgressBar(pb, i)
  doi  <- els$doi[i]
  stem <- zotero_stem(els$author[i],
                      els$year[i],
                      els$title[i])
  
  pdf_dest <- file.path(out_dir, "pdf", paste0(stem, ".pdf"))
  xml_dest <- file.path(out_dir, "xml", paste0(stem, ".xml"))

  if (valid_pdf(pdf_dest)) {                       # resume
    log$file[i] <- pdf_dest; next
  }

  ent <- check_entitlement(doi)
  log$entitled[i] <- ent
  Sys.sleep(0.2)

  if (identical(ent, "not_entitled")) next         # don't spend quota

  p <- fetch_one(doi, "application/pdf", pdf_dest, ams = TRUE)
  log$pdf_status[i] <- p$status
  if (p$ok) { log$file[i] <- pdf_dest; Sys.sleep(0.3); next }

  # XML is often entitled where PDF is not, and is better for text mining
  x <- fetch_one(doi, "text/xml", xml_dest)
  log$xml_status[i] <- x$status
  if (x$ok) log$file[i] <- xml_dest

  Sys.sleep(0.3)
}
close(pb)

# ---------------------------------------------------------------- report -----

got <- !is.na(log$file)
cat(sprintf("\n\nRetrieved %d of %d (%.0f%%)\n", sum(got), nrow(log),
            100 * mean(got)))
cat("  PDF:", sum(grepl("\\.pdf$", log$file), na.rm = TRUE), "\n")
cat("  XML:", sum(grepl("\\.xml$", log$file), na.rm = TRUE), "\n\n")
cat("Entitlement check:\n");  print(table(log$entitled, useNA = "ifany"))
cat("\nPDF request status:\n"); print(table(log$pdf_status, useNA = "ifany"))
cat("\nXML request status:\n"); print(table(log$xml_status, useNA = "ifany"))

#write.csv(log, file.path(out_dir, "_elsevier_log.csv"), row.names = FALSE)

cat("\nStatus codes: 200 ok | 401 bad key | 403 not entitled |",
    "404 not found | 429 quota exceeded\n")
