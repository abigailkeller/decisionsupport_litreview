# =============================================================================
# diagnose_keywords()  +  write_ris()
#
# The usual cause of "tags too long" is a list-column: synthesisr returns
# keywords as a list, and as.character() on a list produces one literal
# string -- 'c("kw1", "kw2", ...)' -- instead of separate keywords.
# =============================================================================

# ---- run this FIRST to see what you actually have ---------------------------
diagnose_keywords <- function(df, col = "keywords") {
  if (!col %in% names(df)) { message("No '", col, "' column."); return(invisible(NULL)) }
  k <- df[[col]]
  cat("class:      ", paste(class(k), collapse = "/"), "\n")
  cat("is.list:    ", is.list(k), "\n")
  if (is.list(k)) {
    cat("lengths:    "); print(summary(lengths(k)))
    cat("\nfirst entry:\n"); print(k[[which(lengths(k) > 0)[1]]])
  } else {
    n <- nchar(as.character(k))
    cat("nchar:      "); print(summary(n))
    cat("\nlongest entry (first 400 chars):\n")
    cat(substr(as.character(k)[which.max(n)], 1, 400), "\n")
  }
  invisible(NULL)
}

# ---- the writer -------------------------------------------------------------

write_ris <- function(df, file, type = "JOUR",
                      max_tag_chars = 100,    # Zotero server limit is 255
                      max_tags      = 25,
                      keep_keywords = TRUE,
                      verbose       = TRUE) {
  
  df <- as.data.frame(df)
  col <- function(name) if (name %in% names(df)) df[[name]] else rep(NA, nrow(df))
  has <- function(x) length(x) == 1 && !is.na(x) && nzchar(trimws(as.character(x)))
  
  clean <- function(x) {
    x <- gsub("[\r\n\t]+", " ", as.character(x))
    x <- gsub("[[:cntrl:]]", "", x)
    trimws(gsub(" {2,}", " ", x))
  }
  
  # Turn one cell of the keywords column into a character vector of tags,
  # whether it arrives as a list, a delimited string, or an R-deparsed blob.
  split_keywords <- function(cell) {
    if (is.null(cell)) return(character(0))
    if (is.list(cell)) cell <- unlist(cell, use.names = FALSE)
    v <- as.character(cell)
    v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) return(character(0))
    
    # 'c("a", "b")' left behind by as.character() on a list
    v <- sub('^c\\((.*)\\)$', "\\1", v)
    v <- gsub('\\\\"', '"', v)
    
    # synthesisr collapses keyword lists with " and ", so that separator comes
    # first; then the conventional delimiters, then runs of 2+ spaces.
    # Note: this also splits genuine keywords containing "and" ("command and
    # control"), which is unavoidable once the source has lost the structure.
    parts <- unlist(strsplit(v, '\\s+and\\s+|\\s*[;,|]\\s*|\\s{2,}'),
                    use.names = FALSE)
    parts <- gsub('^["\']+|["\']+$', "", trimws(parts))
    parts <- parts[nzchar(parts)]
    
    # anything still absurdly long was never a keyword list
    parts <- parts[nchar(parts) <= max_tag_chars]
    unique(parts)
  }
  
  author  <- col("author");   title    <- col("title")
  journal <- col("journal");  year     <- col("year")
  doi     <- col("doi");      volume   <- col("volume")
  issue   <- col("issue");    pages    <- col("pages")
  abstract<- col("abstract"); keywords <- if ("keywords" %in% names(df)) df$keywords else NULL
  url     <- col("url");      itype    <- col("type")
  
  out <- character(0); kept <- 0L; dropped <- 0L
  
  for (i in seq_len(nrow(df))) {
    
    ty  <- if (has(itype[i])) clean(itype[i]) else type
    rec <- paste0("TY  - ", ty)
    
    if (has(author[i])) {
      aus <- unlist(strsplit(clean(author[i]), "\\s*(;|\\band\\b)\\s*"))
      aus <- substr(trimws(aus), 1, 255); aus <- aus[nzchar(aus)]
      rec <- c(rec, paste0("AU  - ", aus))
    }
    
    if (has(title[i]))   rec <- c(rec, paste0("TI  - ", clean(title[i])))
    if (has(journal[i])) rec <- c(rec, paste0("T2  - ", clean(journal[i])))
    if (has(year[i]))    rec <- c(rec, paste0("PY  - ", clean(year[i])))
    if (has(volume[i]))  rec <- c(rec, paste0("VL  - ", clean(volume[i])))
    if (has(issue[i]))   rec <- c(rec, paste0("IS  - ", clean(issue[i])))
    
    if (has(pages[i])) {
      p <- trimws(unlist(strsplit(clean(pages[i]), "\\s*[-\u2013\u2014]+\\s*")))
      rec <- c(rec, paste0("SP  - ", p[1]))
      if (length(p) > 1 && nzchar(p[2])) rec <- c(rec, paste0("EP  - ", p[2]))
    }
    
    if (has(doi[i])) {
      d <- sub("^https?://(dx\\.)?doi\\.org/", "", clean(doi[i]))
      rec <- c(rec, paste0("DO  - ", d))
      if (!has(url[i])) rec <- c(rec, paste0("UR  - https://doi.org/", d))
    }
    if (has(url[i])) rec <- c(rec, paste0("UR  - ", clean(url[i])))
    
    if (keep_keywords && !is.null(keywords)) {
      cell <- if (is.list(keywords)) keywords[[i]] else keywords[i]
      kw <- split_keywords(cell)
      if (length(kw) > max_tags) { dropped <- dropped + length(kw) - max_tags
      kw <- kw[seq_len(max_tags)] }
      kept <- kept + length(kw)
      if (length(kw)) rec <- c(rec, paste0("KW  - ", kw))
    }
    
    if (has(abstract[i])) rec <- c(rec, paste0("AB  - ", clean(abstract[i])))
    
    out <- c(out, rec, "ER  - ", "")
  }
  
  con <- file(file, open = "wb", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(out, con, useBytes = TRUE)
  
  if (verbose) {
    chk <- readLines(file, warn = FALSE)
    kwl <- chk[grepl("^KW  - ", chk)]
    message(sprintf("Wrote %d records (%d TY, %d ER)",
                    nrow(df), sum(grepl("^TY  - ", chk)), sum(grepl("^ER  - ", chk))))
    message(sprintf("Tags: %d written, longest %d chars, %d over 255",
                    length(kwl),
                    if (length(kwl)) max(nchar(kwl)) - 6 else 0,
                    sum(nchar(kwl) - 6 > 255)))
    if (length(kwl)) {
      cat("\nSample tags:\n"); cat(paste0("  ", head(sub("^KW  - ", "", kwl), 10)), sep = "\n")
    }
  }
  
  invisible(length(out))
}