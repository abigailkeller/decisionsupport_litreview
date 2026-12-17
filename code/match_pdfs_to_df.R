# =============================================================================
# match_pdfs_to_df.R
#
# Match a folder of PDFs named "Author et al. - Year - Title beginning.pdf"
# against a data frame with author, year, and title columns.
#
# The filename truncates the title, so matching is done on a normalised title
# PREFIX plus the year, with a surname + year fallback. Returns the data frame
# with the matched filename attached, plus the unmatched rows and any PDFs
# that matched nothing.
# =============================================================================

# strip everything that varies between a filename and a database field
norm <- function(x) {
  x |>
    as.character() |>
    tolower() |>
    gsub("[^a-z0-9 ]", " ", x = _) |>
    gsub("\\s+", " ", x = _) |>
    trimws()
}

first_surname <- function(x) {
  if (length(x) != 1 || is.na(x) || !nzchar(trimws(as.character(x)))) return(NA_character_)
  a <- trimws(strsplit(as.character(x), "\\s*(;|\\band\\b|&)\\s*")[[1]][1])
  if (is.na(a) || !nzchar(a)) return(NA_character_)
  s <- if (grepl(",", a)) sub(",.*$", "", a) else sub("^.*\\s", "", a)
  s <- tolower(gsub("[^A-Za-z]", "", s))
  if (nzchar(s)) s else NA_character_
}

# ---- parse the filenames ----------------------------------------------------

parse_name <- function(f) {
  stem  <- sub("\\.pdf$", "", f)
  parts <- strsplit(stem, "\\s+-\\s+")[[1]]
  if (length(parts) >= 3) {
    list(author = parts[1],
         year   = parts[2],
         title  = paste(parts[-(1:2)], collapse = " - "))
  } else {
    list(author = NA_character_, year = NA_character_, title = stem)
  }
}

