library(tidyverse)
library(revtools)

source("code/write_ris.R")

# import screening data
screened <- read.csv("data/abstract_screening_results.csv", 
                     encoding = "UTF-8") %>% 
  filter(deduplication_status == "not_duplicate")

# manually remove duplicates
screened <- screened[-which(screened$citation_title == "Development and Application of a Spreadsheet-Based Spatial Decision Support System (SDSS)")[1], ]

# count included
table(screened$citation_screening_status)
# 692 included - note that some of these include books/book chapters, these were not removed prior to colandr screen
# 1062 excluded

# import bibliographic information
data <- rbind(
  read_bibliography("data/decisionsupport_refs1_clean.ris"), #995
  read_bibliography("data/decisionsupport_refs2_clean.ris") # 761
)

# manually remove duplicates
data <- data[-which(data$title == "Development and Application of a Spreadsheet-Based Spatial Decision Support System (SDSS)")[1], ]
data <- data[-which(data$title == "THE CLIMATE-SMART MANGROVE DECISION-SUPPORT TOOL: HELPING MANGROVE PRACTITIONERS CLIMATE SMART MANGROVE CONSERVATION AND RESTORATION")[1], ]

# updated screened
screened[grep("WILDSPACE", screened$citation_title), "citation_title"] <-
  "The WILDSPACE<U+00E2><U+0084><U+00A2> decision support system"
screened[grep("Taiz City", screened$citation_title), "citation_title"] <-
  "Detection of Urban Growth in Taiz City, Yemen, Between 1981 and 2022 by Using Google Earth<U+00E2><U+0084><U+00A2> and Geographical Information System Data"
screened[grep("Sai Yok", screened$citation_title), "citation_title"] <-
  "Elephant habitat modeling in Sai Yok National Park using high-resolution Pl<U+00C3><U+00A9>iades data"
screened[grep("Thrace", screened$citation_title), "citation_title"] <-
  "Land degradation neutrality model and decision support system based on land use/land cover and climate change in the TR21 Thrace Region/T<U+00C3><U+00BC>rkiye"
screened[grep("applying ICT", screened$citation_title), "citation_title"] <-
  "Asset life-cycle in the mining industry - How to improve economic and environmental decision-making by applying ICT" 
screened[grep("agrometeorological", screened$citation_title), "citation_title"] <-
  "Outputs uncertainty analysis of four crop protection models relative to agrometeorological inputs measurement errors"

# join
match <- left_join(screened, data, by = c("citation_title" = "title")) %>% 
  filter(citation_screening_status == "included",
         type %in% c("CPAPER", "JOUR")) %>% 
  rename("title" = "citation_title")


# write_ris <- function(df, file, type = "JOUR") {
#   
#   # pull a column if it exists, else NA for every row
#   col <- function(name) if (name %in% names(df)) df[[name]] else rep(NA, nrow(df))
#   
#   has <- function(x) !is.na(x) && nzchar(trimws(as.character(x)))
#   
#   author  <- col("author");  title   <- col("title")
#   journal <- col("journal"); year    <- col("year")
#   doi     <- col("doi");     volume  <- col("volume")
#   issue   <- col("issue");   pages   <- col("pages")
#   abstract<- col("abstract");keywords<- col("keywords")
#   url     <- col("url");     itype   <- col("type")
#   
#   out <- character(0)
#   
#   for (i in seq_len(nrow(df))) {
#     
#     ty <- if (has(itype[i])) as.character(itype[i]) else type
#     rec <- paste0("TY  - ", ty)
#     
#     if (has(author[i])) {
#       aus <- unlist(strsplit(as.character(author[i]), "\\s*(;|\\band\\b)\\s*"))
#       aus <- trimws(aus); aus <- aus[nzchar(aus)]
#       rec <- c(rec, paste0("AU  - ", aus))
#     }
#     
#     if (has(title[i]))    rec <- c(rec, paste0("TI  - ", title[i]))
#     if (has(journal[i]))  rec <- c(rec, paste0("T2  - ", journal[i]))   # full journal name
#     if (has(year[i]))     rec <- c(rec, paste0("PY  - ", year[i]))
#     if (has(volume[i]))   rec <- c(rec, paste0("VL  - ", volume[i]))
#     if (has(issue[i]))    rec <- c(rec, paste0("IS  - ", issue[i]))
#     
#     # RIS wants start and end pages separately
#     if (has(pages[i])) {
#       p <- trimws(unlist(strsplit(as.character(pages[i]), "\\s*[-–—]+\\s*")))
#       rec <- c(rec, paste0("SP  - ", p[1]))
#       if (length(p) > 1 && nzchar(p[2])) rec <- c(rec, paste0("EP  - ", p[2]))
#     }
#     
#     if (has(doi[i])) {
#       d <- sub("^https?://(dx\\.)?doi\\.org/", "", trimws(as.character(doi[i])))
#       rec <- c(rec, paste0("DO  - ", d))
#       if (!has(url[i])) rec <- c(rec, paste0("UR  - https://doi.org/", d))
#     }
#     if (has(url[i]))  rec <- c(rec, paste0("UR  - ", url[i]))
#     
#     if (has(keywords[i])) {
#       kw <- trimws(unlist(strsplit(as.character(keywords[i]), "\\s*[;,]\\s*")))
#       rec <- c(rec, paste0("KW  - ", kw[nzchar(kw)]))
#     }
#     
#     # abstracts must be one line: RIS has no continuation convention
#     if (has(abstract[i])) {
#       ab <- gsub("[\r\n]+", " ", as.character(abstract[i]))
#       rec <- c(rec, paste0("AB  - ", trimws(ab)))
#     }
#     
#     out <- c(out, rec, "ER  - ", "")
#   }
#   
#   con <- file(file, open = "wb", encoding = "UTF-8")
#   on.exit(close(con))
#   writeLines(out, con, useBytes = TRUE)
#   invisible(length(out))
# }

# =============================================================================
# write_ris()  -- write a data frame of references to a Zotero-importable RIS
#
# Guards against the two things that break Zotero sync:
#   * tags (KW) longer than Zotero's 255-character server limit
#   * stray newlines inside any field, which split one record into several
# =============================================================================

# write_ris <- function(df, file, type = "JOUR",
#                       max_tag_chars = 200,     # Zotero's server limit is 255
#                       max_tags      = 30,      # per item; keyword dumps get huge
#                       keep_keywords = TRUE,
#                       verbose       = TRUE) {
#   
#   col <- function(name) if (name %in% names(df)) df[[name]] else rep(NA, nrow(df))
#   has <- function(x) !is.na(x) && nzchar(trimws(as.character(x)))
#   
#   # every value written must be a single line with no control characters
#   clean <- function(x) {
#     x <- gsub("[\r\n\t]+", " ", as.character(x))
#     x <- gsub("[[:cntrl:]]", "", x)
#     trimws(gsub(" {2,}", " ", x))
#   }
#   
#   author  <- col("author");   title    <- col("title")
#   journal <- col("journal");  year     <- col("year")
#   doi     <- col("doi");      volume   <- col("volume")
#   issue   <- col("issue");    pages    <- col("pages")
#   abstract<- col("abstract"); keywords <- col("keywords")
#   url     <- col("url");      itype    <- col("type")
#   
#   out <- character(0)
#   n_tags_dropped <- 0L
#   n_tags_kept    <- 0L
#   
#   for (i in seq_len(nrow(df))) {
#     
#     ty  <- if (has(itype[i])) clean(itype[i]) else type
#     rec <- paste0("TY  - ", ty)
#     
#     if (has(author[i])) {
#       aus <- unlist(strsplit(clean(author[i]), "\\s*(;|\\band\\b)\\s*"))
#       aus <- trimws(aus); aus <- aus[nzchar(aus)]
#       aus <- substr(aus, 1, 255)
#       rec <- c(rec, paste0("AU  - ", aus))
#     }
#     
#     if (has(title[i]))   rec <- c(rec, paste0("TI  - ", clean(title[i])))
#     if (has(journal[i])) rec <- c(rec, paste0("T2  - ", clean(journal[i])))
#     if (has(year[i]))    rec <- c(rec, paste0("PY  - ", clean(year[i])))
#     if (has(volume[i]))  rec <- c(rec, paste0("VL  - ", clean(volume[i])))
#     if (has(issue[i]))   rec <- c(rec, paste0("IS  - ", clean(issue[i])))
#     
#     if (has(pages[i])) {
#       p <- trimws(unlist(strsplit(clean(pages[i]), "\\s*[-\u2013\u2014]+\\s*")))
#       rec <- c(rec, paste0("SP  - ", p[1]))
#       if (length(p) > 1 && nzchar(p[2])) rec <- c(rec, paste0("EP  - ", p[2]))
#     }
#     
#     if (has(doi[i])) {
#       d <- sub("^https?://(dx\\.)?doi\\.org/", "", clean(doi[i]))
#       rec <- c(rec, paste0("DO  - ", d))
#       if (!has(url[i])) rec <- c(rec, paste0("UR  - https://doi.org/", d))
#     }
#     if (has(url[i])) rec <- c(rec, paste0("UR  - ", clean(url[i])))
#     
#     # ---- keywords: the field that breaks Zotero sync ------------------------
#     # Over-long "keywords" are almost always a free-text blob that was never a
#     # keyword list. Drop those rather than truncating, since a truncated blob
#     # is a meaningless tag either way.
#     if (keep_keywords && has(keywords[i])) {
#       kw <- trimws(unlist(strsplit(clean(keywords[i]), "\\s*[;,]\\s*")))
#       kw <- kw[nzchar(kw)]
#       bad <- nchar(kw) > max_tag_chars
#       n_tags_dropped <- n_tags_dropped + sum(bad)
#       kw <- kw[!bad]
#       if (length(kw) > max_tags) {
#         n_tags_dropped <- n_tags_dropped + (length(kw) - max_tags)
#         kw <- kw[seq_len(max_tags)]
#       }
#       n_tags_kept <- n_tags_kept + length(kw)
#       if (length(kw)) rec <- c(rec, paste0("KW  - ", kw))
#     }
#     
#     if (has(abstract[i])) rec <- c(rec, paste0("AB  - ", clean(abstract[i])))
#     
#     out <- c(out, rec, "ER  - ", "")
#   }
#   
#   con <- file(file, open = "wb", encoding = "UTF-8")
#   on.exit(close(con))
#   writeLines(out, con, useBytes = TRUE)
#   
#   if (verbose) {
#     message(sprintf("Wrote %d records to %s", nrow(df), file))
#     if (keep_keywords)
#       message(sprintf("  tags: %d kept, %d dropped (over %d chars or past %d per item)",
#                       n_tags_kept, n_tags_dropped, max_tag_chars, max_tags))
#     # post-write sanity check
#     chk <- readLines(file, warn = FALSE)
#     stopifnot(sum(grepl("^TY  - ", chk)) == nrow(df),
#               sum(grepl("^ER  - ", chk)) == nrow(df))
#     over <- chk[grepl("^KW  - ", chk) & nchar(chk) - 6 > 255]
#     if (length(over)) warning(length(over), " KW lines still exceed 255 chars")
#     message("  structure check passed")
#   }
#   
#   invisible(length(out))
# }

write_ris(match, "data/abstracts_include.ris")
