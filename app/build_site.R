# =============================================================================
# Vocabulary Crossword: build the playable web version for the portfolio site
# -----------------------------------------------------------------------------
# 1. Prepares the small data files the web app reads (in app/)
# 2. Converts the app into a static website with Shinylive, saved in the
#    portfolio repository's crossword/ folder
#    (playable at https://boemokseboni.github.io/crossword/ once pushed)
#
# Run this whole file in RStudio (Ctrl + A, then Ctrl + Enter) whenever the
# app or the data changes. It needs an internet connection the first time,
# to download Shinylive.
# =============================================================================

repo_dir      <- "C:/Users/boemo/Documents/GitHub/vocabulary-crossword"
portfolio_dir <- "C:/Users/boemo/Documents/GitHub/boemokseboni.github.io"
site_dir      <- file.path(portfolio_dir, "crossword")
app_dir       <- file.path(repo_dir, "app")

for (pkg in c("shiny", "shinylive")) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
    library(pkg, character.only = TRUE)
  }
}

# --- 1. Data for the web app -------------------------------------------------

# Puzzles, unchanged
invisible(file.copy(file.path(repo_dir, "data", "puzzles.rds"),
          file.path(app_dir, "puzzles.rds"), overwrite = TRUE))

# Each clue's part of speech (used to pick the matching dictionary entry)
word_bank <- read.csv(file.path(repo_dir, "data", "word_bank.csv"))
write.csv(word_bank[, c("clue", "pos")], file.path(app_dir, "clue_pos.csv"),
          row.names = FALSE)

# Merriam-Webster text, cut to exactly what the learn panel shows
# (same rules as Code/04_app.R)
shorten <- function(text, max_chars) {
  if (is.na(text) || nchar(text) <= max_chars) return(text)
  cut <- substr(text, 1, max_chars)
  cut <- sub("\\s+\\S*$", "", cut)
  paste0(sub("[,;:]$", "", cut), "...")
}
first_meanings <- function(text, n = 2) {
  if (is.na(text)) return(NA)
  paste(head(strsplit(text, "; ", fixed = TRUE)[[1]], n), collapse = "; ")
}
short_origin <- function(text, max_chars = 160) {
  if (is.na(text) || !grepl(" ", trimws(text)) || grepl("^see ", text)) return(NA)
  first <- strsplit(text, "; ", fixed = TRUE)[[1]][1]
  words <- strsplit(first, " ", fixed = TRUE)[[1]]
  bare  <- gsub("[[:punct:]]", "", words)
  keep  <- c(TRUE, bare[-1] != bare[-length(bare)] | bare[-1] == "")
  shorten(paste(words[keep], collapse = " "), max_chars)
}

mw_file <- file.path(repo_dir, "data", "api_cache", "mw_details.csv")
if (!file.exists(mw_file)) {
  stop("mw_details.csv not found in data/api_cache/. Copy it from the Final Project folder.")
}
mw <- read.csv(mw_file, fileEncoding = "UTF-8")
learn <- data.frame(
  word           = mw$word,
  wanted_pos     = mw$wanted_pos,
  part_of_speech = mw$part_of_speech,
  meanings       = sapply(mw$meanings, function(m) shorten(first_meanings(m), 200)),
  example        = mw$example,
  origin         = sapply(mw$etymology, short_origin),
  first_use      = mw$first_use
)
write.csv(learn, file.path(app_dir, "learn.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")
cat("Prepared", nrow(learn), "learn-panel entries\n")

# --- 2. Build the website ------------------------------------------------------

# Only the app's own files go into the website
unlink(site_dir, recursive = TRUE)
shinylive::export(app_dir, site_dir,
                  template_params = list(title = "Vocabulary Crossword"))

# The portfolio site is built with Jekyll, which skips files whose names start
# with "_" or "." unless they are listed under include: in _config.yml
hidden <- list.files(site_dir, pattern = "^[_.]", recursive = TRUE, all.files = TRUE)
if (length(hidden) > 0) {
  cat("\nThese files start with '_' or '.' and need an include: entry in _config.yml:\n")
  print(hidden)
} else {
  cat("\nNo hidden files: the site folder is ready for Jekyll.\n")
}

cat("\nWebsite saved in", site_dir, "\n")
cat("Test it locally with:  httpuv::runStaticServer(\"", site_dir, "\")\n", sep = "")
