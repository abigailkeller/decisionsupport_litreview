library(tidyverse)
library(dplyr)
library(stringr)

source("code/match_pdfs_to_df.R")

# import bibliographic information
data <- rbind(
  read_bibliography("data/decisionsupport_refs1_clean.ris"),
  read_bibliography("data/decisionsupport_refs2_clean.ris")
)

# import colandr abstract screen results
colandr_data <- read_bibliography("data/abstracts_include.ris")

# add extra data columns
col_merge <- colnames(colandr_data)[colnames(colandr_data) %in% colnames(data)]
colandr_data <- left_join(colandr_data, data, col_merge)

# normalize
cols <- list(author = "author", year = "year", title = "title")
d <- colandr_data %>% 
  mutate(
    .row     = row_number(),
    .surname = vapply(.data[[cols$author]], first_surname, character(1), USE.NAMES = FALSE),
    .year    = gsub("[^0-9]", "", as.character(.data[[cols$year]])),
    .title_n = norm(.data[[cols$title]])
  )
d$.year[nchar(d$.year) != 4] <- NA_character_

# get which pdfs were retrieved
files <- c(
  list.files("data/pdfs/zotero", pattern = "\\.pdf$", full.names = FALSE),
  list.files("data/pdfs/wiley", pattern = "\\.pdf$", full.names = FALSE),
  list.files("data/pdfs/elsevier/pdf", pattern = "\\.pdf$", full.names = FALSE)
           )

parsed <- lapply(files, parse_name)

pdfs <- tibble(
  file = files,
  surname = vapply(parsed, function(p)
    tolower(gsub("[^A-Za-z]", "",
                 sub("\\s+et al\\.?$", "", p$author))), character(1)),
  year    = vapply(parsed, function(p) as.character(p$year), character(1)),
  title_n = vapply(parsed, function(p) norm(p$title), character(1))
)

# match
d$pdf_file <- NA_character_
d$match_by <- NA_character_
claimed    <- rep(FALSE, nrow(pdfs))

prefix_n <- 35          # characters of title compared; lower if titles are short

for (i in seq_len(nrow(d))) {
  
  hit <- which(!claimed &
                 pdfs$year == d$.year[i] &
                 startsWith(d$.title_n[i], substr(pdfs$title_n, 1, prefix_n)))
  
  if (length(hit)) {
    d$pdf_file[i] <- pdfs$file[hit[1]]
    d$match_by[i] <- "title_year"
    claimed[hit[1]] <- TRUE
    next
  }
  
  hit <- which(!claimed &
                 pdfs$year == d$.year[i] &
                 pdfs$surname == d$.surname[i])
  
  if (length(hit) == 1) {          # only accept an unambiguous fallback
    d$pdf_file[i] <- pdfs$file[hit]
    d$match_by[i] <- "author_year"
    claimed[hit] <- TRUE
  }
}

# add column for present pdf
matched_rows <- which(!is.na(d$pdf_file)) 
d$pdf_avail <- ""
d$pdf_avail[matched_rows] <- "yes"

# save csv for full text
write.csv(d[, c("pdf_avail", "author", "title", "year", "journal", "volume", 
                "pages", "doi", "url", "keywords", "issue")], 
          "data/full_text_screen.csv")

