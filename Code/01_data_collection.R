# =============================================================================
# Vocabulary Crossword: A WordNet-Powered Puzzle Game in R
# -----------------------------------------------------------------------------
# Author:  Boemo Seboni
# Course:  DSS 665 - R Statistical Programming, Saint Joseph's University
# Date:    December 2026
#
# Description:
#   An interactive vocabulary-building crossword game built entirely in R.
#   The script pulls its own word bank from two web APIs, cleans and analyzes
#   it, generates criss-cross crossword grids, and serves the game through a
#   Shiny app.
#
#   - Word bank: synonym groups and clues come from WordNet via the Datamuse
#     API. Each clue maps to a group of words that share its meaning, ranked
#     by how common each word is. The Easy, Medium and Hard modes share the
#     same clues but use progressively rarer answers.
#   - "Learn this word" panel: once a word is solved, the app shows its
#     etymology and first known use, pulled from the Merriam-Webster
#     Collegiate Dictionary API, so each puzzle also teaches where the
#     vocabulary comes from.
#
# Data sources (pulled in Section 1 of this script):
#   1. Datamuse API (https://www.datamuse.com/api/)
#        - WordNet synonym sets and definitions (Princeton University)
#        - Word frequencies per million words (Google Books Ngrams)
#   2. Merriam-Webster Collegiate Dictionary API (https://dictionaryapi.com)
#        - Etymology and first known use for each answer word
#        - Free key for non-commercial use, read from the MW_API_KEY
#          environment variable (never stored in this script)
#   All API results are cached in data/api_cache/, so the script can be
#   rerun without an internet connection or API key once the first pull
#   is complete.
#
# How to run:
#   1. Change the setwd() path in Section 0 to the project folder (the one
#      that contains Code/ and data/, not the Code/ folder itself).
#   2. Optional: add MW_API_KEY=your-key to ~/.Renviron and restart R
#      (only needed to refresh the Merriam-Webster data).
#   3. Run the whole script top to bottom (Ctrl + Shift + Enter in RStudio).
#      The first run calls the APIs and takes several minutes.
# =============================================================================

# -----------------------------------------------------------------------------
# 0. Setup: packages, working directory and reproducibility
# -----------------------------------------------------------------------------

# Packages used in this project
#   httr     - sends requests to the Datamuse web API (new package)
#   jsonlite - converts the API's JSON responses into R data (new package)
#   ggplot2  - charts for the exploratory analysis (covered in class)
#   shiny    - the interactive crossword game
packages <- c("httr", "jsonlite", "ggplot2", "shiny")

# Install any package that is missing, then load every package
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Working directory: change this to wherever the project folder lives
setwd("C:/Users/boemo/OneDrive/Desktop/School Documents/DSS 665 - R Statistical Programming/Final Project")
getwd()

# Folders for cached API data and saved outputs (no warning if they exist)
data_dir   <- "data"
cache_dir  <- file.path(data_dir, "api_cache")
output_dir <- "output"
dir.create(data_dir,   showWarnings = FALSE)
dir.create(cache_dir,  showWarnings = FALSE)
dir.create(output_dir, showWarnings = FALSE)

# Fix the random seed so every puzzle layout can be reproduced exactly
set.seed(2026)

# Record software versions so results can be replicated
cat("R version:", R.version.string, "\n")
for (pkg in packages) {
  cat(pkg, "version:", as.character(packageVersion(pkg)), "\n")
}

# -----------------------------------------------------------------------------
# 1. Data collection: pulling WordNet data from the Datamuse API
# -----------------------------------------------------------------------------

# Base address of the Datamuse "words" endpoint
datamuse_url <- "https://api.datamuse.com/words"

# Optional API key (required by Datamuse from February 1, 2027).
# Leave as "" until then.
datamuse_key <- ""

# Send one query to the Datamuse API and return the results as a data frame.
#   params - a named list of query settings, e.g. list(rel_syn = "laconic")
#   pause  - seconds to wait after each call, to be polite to the server
# Returns NULL if the request fails, and an empty data frame if the request
# worked but no words matched (so the two cases can be handled differently).
datamuse_get <- function(params, pause = 0.1) {
  if (datamuse_key != "") {
    params$key <- datamuse_key
  }
  
  response <- tryCatch(
    GET(datamuse_url, query = params, timeout(20)),
    error = function(e) NULL
  )
  Sys.sleep(pause)
  
  # Stop here if there was no connection or the server returned an error
  if (is.null(response) || status_code(response) != 200) {
    return(NULL)
  }
  
  raw_text <- content(response, as = "text", encoding = "UTF-8")
  results  <- fromJSON(raw_text)
  
  # An empty JSON array means the request worked but no words matched
  if (length(results) == 0) {
    return(data.frame())
  }
  results
}

# Test: synonyms of "laconic", with definitions (d), parts of speech (p)
# and word frequency (f)
test <- datamuse_get(list(rel_syn = "laconic", md = "dpf", max = 10))
str(test)
test$word
test$tags[[1]]
test$defs[[1]]

# --- 1b. Merriam-Webster Collegiate Dictionary API (etymology) ---------------

# The key is read from the .Renviron file so it never appears in the script.
# Without a key, this step is skipped and the saved results are used instead.
mw_key <- Sys.getenv("MW_API_KEY")
mw_url <- "https://www.dictionaryapi.com/api/v3/references/collegiate/json/"

# Remove Merriam-Webster's formatting codes while keeping linked words, e.g.
#   "{it}laconicus{/it}"           -> "laconicus"
#   "{et_link|hackney|hackney:2}"  -> "hackney"
clean_mw_text <- function(x) {
  # Cross-reference codes: keep the word shown to readers (the first field)
  x <- gsub("\\{(a_link|d_link|i_link|et_link|mat|sx|dxt)\\|([^|}:]*)[^}]*\\}",
            "\\2", x)
  # Remove all remaining formatting codes, e.g. {it} and {/it}
  x <- gsub("\\{[^}]*\\}", "", x)
  x <- gsub("\\s+", " ", x)        # collapse repeated spaces
  trimws(x)
}

# Find every example sentence ("vis" = verbal illustration) inside an entry's
# definitions. The definitions are deeply nested lists, so this function
# calls itself on each layer until it finds pairs that look like
# list("vis", list(list(t = "example sentence"), ...)).
find_examples <- function(x) {
  if (!is.list(x)) {
    return(character(0))
  }
  if (length(x) == 2 && identical(x[[1]], "vis")) {
    return(unlist(lapply(x[[2]], function(v) v$t)))
  }
  unlist(lapply(x, find_examples))
}

# Blank details for a word Merriam-Webster does not have, so it is saved and
# not requested again
mw_empty <- function(word, wanted_pos = NA) {
  data.frame(word = word, wanted_pos = wanted_pos, part_of_speech = NA,
             meanings = NA, example = NA, etymology = NA, first_use = NA)
}

# Look up one word and return a one-row data frame with its part of speech,
# today's meanings, an example sentence, its etymology and its first known use.
#   - request failed (no key, no connection, limit reached) -> NULL, retried later
#   - word not in the dictionary                            -> blank row, saved
mw_get_word <- function(word, wanted_pos = NA, pause = 0.2) {
  if (mw_key == "") {
    return(NULL)
  }
  
  response <- tryCatch(
    GET(paste0(mw_url, word), query = list(key = mw_key), timeout(20)),
    error = function(e) NULL
  )
  Sys.sleep(pause)
  
  if (is.null(response) || status_code(response) != 200) {
    return(NULL)
  }
  
  # A reply that is not valid JSON (e.g. a "key not authorized" or limit
  # message) counts as a failed request
  entries <- tryCatch(
    fromJSON(content(response, as = "text", encoding = "UTF-8"),
             simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(entries)) {
    return(NULL)
  }
  
  # Not in the dictionary: no entries, or a list of spelling suggestions
  if (length(entries) == 0 || is.character(entries[[1]])) {
    return(mw_empty(word, wanted_pos))
  }
  
  # Entries whose headword matches the word (ids look like "laconic:1")
  ids   <- sapply(entries, function(e) sub(":.*$", "", e$meta$id))
  match <- which(tolower(ids) == tolower(word))
  if (length(match) == 0) {
    return(mw_empty(word, wanted_pos))
  }
  
  # Use the entry for the wanted part of speech if there is one ("collect"
  # as a verb, not the noun in its first entry); otherwise the first entry
  fls <- sapply(entries[match], function(e) if (is.null(e$fl)) "" else e$fl)
  if (!is.na(wanted_pos) && wanted_pos %in% fls) {
    match <- match[fls == wanted_pos]
  }
  entry <- entries[[match[1]]]
  
  # Part of speech, e.g. "adjective"
  part_of_speech <- if (!is.null(entry$fl)) entry$fl else NA
  
  # Today's meanings: up to three short definitions, joined with semicolons
  meanings <- NA
  if (length(entry$shortdef) > 0) {
    meanings <- paste(unlist(entry$shortdef), collapse = "; ")
  }
  
  # First example sentence, if the entry has one
  examples <- find_examples(entry$def)
  example  <- if (length(examples) > 0) clean_mw_text(unname(examples[1])) else NA
  
  # Etymology is stored as pairs like list("text", "Latin ..."); keep the text parts
  etymology <- NA
  if (!is.null(entry$et)) {
    text_parts <- sapply(entry$et, function(part) {
      if (part[[1]] == "text") part[[2]] else ""
    })
    etymology <- clean_mw_text(paste(text_parts, collapse = " "))
  }
  
  first_use <- if (!is.null(entry$date)) clean_mw_text(entry$date) else NA
  
  data.frame(word = word, wanted_pos = wanted_pos, part_of_speech = part_of_speech,
             meanings = meanings, example = example,
             etymology = etymology, first_use = first_use)
}

# Test
mw_get_word("laconic")
mw_get_word("hackneyed")

# --- 1c. Helpers for reading Datamuse results ---------------------------------

# Word frequency (per million words) from tags like "f:3.235737"
get_frequency <- function(tags) {
  f <- grep("^f:", tags, value = TRUE)
  if (length(f) == 0) {
    return(NA)
  }
  as.numeric(sub("^f:", "", f[1]))
}

# Main part of speech; Datamuse lists the most common one first
get_pos <- function(tags) {
  pos <- tags[tags %in% c("adj", "v", "n", "adv")]
  if (length(pos) == 0) {
    return(NA)
  }
  pos[1]
}

# Convert frequency per million to the Zipf scale (about 1 = very rare,
# 7 = extremely common), the standard measure of how common a word is
to_zipf <- function(per_million) {
  round(log10(per_million) + 3, 2)
}

# Store a word's list of definitions as one text value, separated by " || "
collapse_defs <- function(defs) {
  if (length(defs) == 0) {
    return(NA)
  }
  paste(defs, collapse = " || ")
}

# --- 1d. Seed words: "means like" searches for vocabulary themes ------------

# Design choice: purposive sampling. These 32 themes focus on words that
# describe people (character, speech, emotion and intellect), the areas
# vocabulary-building books concentrate on. Opposites are paired (brave /
# cowardly, generous / greedy) so the word bank does not lean positive or
# negative. Limitation: results describe this word bank, not English overall.
themes <- c("talkative", "quiet", "brave", "cowardly", "arrogant", "humble",
            "stubborn", "lazy", "hardworking", "generous", "greedy", "honest",
            "deceitful", "angry", "calm", "sad", "happy", "wise", "foolish",
            "clever", "praise", "criticize", "flatter", "argue", "persuade",
            "complain", "boring", "beautiful", "secret", "rude", "polite",
            "strange")

# Design choice: up to 300 words per theme, ranked by Datamuse's relevance
words_per_theme <- 300

# Pull one theme and return a tidy data frame (NULL if the call fails)
pull_theme <- function(theme) {
  res <- datamuse_get(list(ml = theme, md = "dpf", max = words_per_theme))
  if (is.null(res) || nrow(res) == 0) {
    return(NULL)
  }
  # Some responses have no tags or definitions at all; fill with empty lists
  if (is.null(res$tags)) res$tags <- vector("list", nrow(res))
  if (is.null(res$defs)) res$defs <- vector("list", nrow(res))
  
  data.frame(
    word      = res$word,
    theme     = theme,
    relevance = res$score,
    pos       = sapply(res$tags, get_pos),
    freq_pm   = sapply(res$tags, get_frequency),
    is_proper = sapply(res$tags, function(t) "prop" %in% t),
    defs      = sapply(res$defs, collapse_defs)
  )
}

# Pull every theme once and cache the result; later runs read the file
seed_file <- file.path(cache_dir, "seed_words_raw.csv")

if (file.exists(seed_file)) {
  seeds_raw <- read.csv(seed_file)
  cat("Loaded", nrow(seeds_raw), "cached seed candidates\n")
} else {
  seeds_raw <- do.call(rbind, lapply(themes, pull_theme))
  write.csv(seeds_raw, seed_file, row.names = FALSE)
  cat("Pulled", nrow(seeds_raw), "seed candidates from",
      length(themes), "themes\n")
}

# Design choices (crossword constraints, not results from the data):
#   - 4 to 12 letters: shorter words make weak vocabulary answers, and longer
#     ones are hard to fit into a compact grid
#   - adjectives, verbs and nouns: the parts of speech vocabulary books focus on
min_letters  <- 4
max_letters  <- 12
keep_pos     <- c("adj", "v", "n")
word_pattern <- paste0("^[a-z]{", min_letters, ",", max_letters, "}$")

seeds <- seeds_raw

# Structural filters only: right length and letters, kept part of speech,
# not a name, has definitions, and appears in Google Books (frequency above 0;
# a frequency of 0 cannot be ranked for difficulty)
keep <- grepl(word_pattern, seeds$word) &
  seeds$pos %in% keep_pos &
  !seeds$is_proper &
  !is.na(seeds$defs) &
  !is.na(seeds$freq_pm) & seeds$freq_pm > 0

seeds <- seeds[keep, ]
seeds$zipf <- to_zipf(seeds$freq_pm)

# A word can appear under several themes; keep its most relevant match
seeds <- seeds[order(-seeds$relevance), ]
seeds <- seeds[!duplicated(seeds$word), ]

cat("Seed words after structural filters:", nrow(seeds), "\n")
table(seeds$pos)

# --- Explore word frequency before choosing a cutoff ------------------------
# Zipf scale: about 1 = very rare, 3 = uncommon, 5+ = everyday words
summary(seeds$zipf)
quantile(seeds$zipf, probs = seq(0, 1, by = 0.1))

ggplot(seeds, aes(x = zipf)) +
  geom_histogram(binwidth = 0.25, fill = "steelblue", color = "white") +
  labs(title = "How common are the seed words?",
       x = "Zipf frequency (higher = more common)",
       y = "Number of words")

# A few words per frequency band, to judge where "vocabulary words" begin
seeds$band <- cut(seeds$zipf, breaks = c(-Inf, 1.5, 2.5, 3.5, 4.5, Inf))
for (b in levels(seeds$band)) {
  in_band <- seeds$word[seeds$band == b]
  cat(b, ":", head(in_band, 12), "\n")
}

# --- Data-driven cutoff, chosen from the bands above ------------------------
#   1.5 and below : archaic words and spelling variants (caitiff, slumbrous)
#   1.5 to 3.5    : vocabulary words (loquacious, garrulous, dauntless, placid)
#   3.5 to 4.5    : everyday words (calm, silent, bold), kept for now as
#                   anchors for Easy puzzles
#   above 4.5     : very common words (soft, small, difficult), excluded
# The range is deliberately wide at this stage: narrowing later needs no new
# API calls. Section 2 decides which synonym groups are hard enough to keep.
zipf_min <- 1.5
zipf_max <- 4.5

vocab_seeds <- seeds[seeds$zipf > zipf_min & seeds$zipf <= zipf_max, ]

cat("Vocabulary seed words kept:", nrow(vocab_seeds), "\n")
table(vocab_seeds$pos)

# --- 1e. Synonym groups: WordNet synonyms for every seed word ----------------

# Results are saved every batch_size seeds, so an interrupted run can be
# restarted and will continue where it stopped
syn_file   <- file.path(cache_dir, "synonyms_raw.csv")
batch_size <- 200

# Pull the WordNet synonyms of one seed word, with definitions, parts of
# speech and frequencies.
#   - request failed  -> NULL (not saved, so it is retried on the next run)
#   - no synonyms     -> one row with NA (saved, so it is not requested again)
pull_synonyms <- function(seed) {
  res <- datamuse_get(list(rel_syn = seed, md = "dpf", max = 50))
  if (is.null(res)) {
    return(NULL)
  }
  if (nrow(res) == 0) {
    return(data.frame(seed = seed, synonym = NA, pos = NA, freq_pm = NA,
                      is_proper = NA, defs = NA))
  }
  if (is.null(res$tags)) res$tags <- vector("list", nrow(res))
  if (is.null(res$defs)) res$defs <- vector("list", nrow(res))
  
  data.frame(
    seed      = seed,
    synonym   = res$word,
    pos       = sapply(res$tags, get_pos),
    freq_pm   = sapply(res$tags, get_frequency),
    is_proper = sapply(res$tags, function(t) "prop" %in% t),
    defs      = sapply(res$defs, collapse_defs)
  )
}

# Skip seeds that are already in the cache
done_seeds <- character(0)
if (file.exists(syn_file)) {
  done_seeds <- unique(read.csv(syn_file)$seed)
}
todo_seeds <- setdiff(vocab_seeds$word, done_seeds)
cat("Seeds already cached:", length(done_seeds),
    "| seeds to pull:", length(todo_seeds), "\n")

# Pull the remaining seeds in batches, appending each batch to the cache
if (length(todo_seeds) > 0) {
  for (start in seq(1, length(todo_seeds), by = batch_size)) {
    end      <- min(start + batch_size - 1, length(todo_seeds))
    batch_df <- do.call(rbind, lapply(todo_seeds[start:end], pull_synonyms))
    
    if (!is.null(batch_df)) {
      first_write <- !file.exists(syn_file)
      write.table(batch_df, syn_file, sep = ",", qmethod = "double",
                  row.names = FALSE, col.names = first_write,
                  append = !first_write)
    }
    cat("Pulled", end, "of", length(todo_seeds), "seeds\n")
  }
}

# --- Check the result -------------------------------------------------------
synonyms_raw <- read.csv(syn_file)
cat("Synonym rows in cache:", nrow(synonyms_raw), "\n")

# Seeds whose request failed every time (rerun this section to retry them)
missing_seeds <- setdiff(vocab_seeds$word, unique(synonyms_raw$seed))
cat("Seeds still missing after this run:", length(missing_seeds), "\n")

# How many synonyms each seed has (10 = ten or more)
group_size <- tapply(!is.na(synonyms_raw$synonym), synonyms_raw$seed, sum)
cat("Seeds with at least one synonym:", sum(group_size > 0),
    "of", length(group_size), "\n")
table(pmin(group_size, 10))

# Example group
synonyms_raw[synonyms_raw$seed == "loquacious", c("synonym", "pos", "freq_pm")]

# =============================================================================
# 2. Building and cleaning the word bank
# =============================================================================

# --- 2a. Synonym groups: each seed plus its cleaned synonyms -----------------

# Seed details needed below
seed_info <- vocab_seeds[, c("word", "pos")]
names(seed_info) <- c("seed", "seed_pos")

# Attach each seed's part of speech to its synonyms
syn <- synonyms_raw[!is.na(synonyms_raw$synonym), ]
syn <- merge(syn, seed_info, by = "seed")
cat("Synonym rows to start:", nrow(syn), "\n")

# Same structural filters as the seeds in Section 1d
syn <- syn[grepl(word_pattern, syn$synonym) &
             !syn$is_proper &
             !is.na(syn$defs) &
             !is.na(syn$freq_pm) & syn$freq_pm > 0, ]
cat("After structural filters:", nrow(syn), "\n")

# Same frequency floor as the seeds: below Zipf 1.5 are archaic words and
# spelling variants (unfearing, unglamourous). No upper limit here, because
# common synonyms such as "bold" become the Easy answers.
syn$zipf <- to_zipf(syn$freq_pm)
syn <- syn[syn$zipf > zipf_min, ]
cat("After frequency floor:", nrow(syn), "\n")

# Part-of-speech match: keep a synonym only if at least one of its
# definitions is for the seed's part of speech (definitions start with
# "adj\t", "v\t" or "n\t"). Definitions are checked instead of the first tag,
# because the tag shows only the most common use: "gabby" is tagged as a
# noun but also has adjective definitions.
has_pos_def <- function(defs, pos) {
  grepl(paste0("(^|\\|\\| )", pos, "\t"), defs)
}
syn <- syn[mapply(has_pos_def, syn$defs, syn$seed_pos), ]
cat("After part-of-speech match:", nrow(syn), "\n")

# One row per group member: the seed itself plus each of its synonyms
seed_rows <- data.frame(seed = vocab_seeds$word, word = vocab_seeds$word,
                        defs = vocab_seeds$defs, zipf = vocab_seeds$zipf,
                        is_seed = TRUE)
syn_rows  <- data.frame(seed = syn$seed, word = syn$synonym,
                        defs = syn$defs, zipf = syn$zipf,
                        is_seed = FALSE)
members <- rbind(seed_rows, syn_rows)

# Same-meaning check (text mining): Datamuse merges synonyms from all of a
# word's meanings, so large groups can mix senses ("fond" also returns
# "foolish"). Keep a synonym only if its definitions mention the seed or
# another group member, or the seed's definitions mention it.
same_meaning <- function(g) {
  seed_defs <- g$defs[g$is_seed][1]
  keep <- g$is_seed
  for (i in which(!g$is_seed)) {
    others   <- g$word[-i]
    mentions <- paste0("\\b(", paste(others, collapse = "|"), ")\\b")
    keep[i]  <- grepl(mentions, g$defs[i], perl = TRUE) |
      grepl(paste0("\\b", g$word[i], "\\b"), seed_defs, perl = TRUE)
  }
  g[keep, ]
}

before_check <- sum(!members$is_seed)
members <- do.call(rbind, lapply(split(members, members$seed), same_meaning))
cat("Synonyms kept by the same-meaning check:", sum(!members$is_seed),
    "of", before_check, "\n")

# A group needs at least two words, so Easy and Hard can differ
n_members <- table(members$seed)
members   <- members[members$seed %in% names(n_members)[n_members >= 2], ]

# Remove duplicate groups: "laconic" and "terse" can return the same set
group_key  <- tapply(members$word, members$seed,
                     function(w) paste(sort(w), collapse = "|"))
keep_seeds <- names(group_key)[!duplicated(group_key)]
members    <- members[members$seed %in% keep_seeds, ]
rownames(members) <- NULL

# --- Check the result -------------------------------------------------------
group_size <- table(members$seed)
cat("Synonym groups:", length(group_size), "\n")
cat("Group members:", nrow(members),
    "| unique words:", length(unique(members$word)), "\n")
table(pmin(group_size, 10))

# Show the first group that contains a word, most common word first
show_group <- function(w) {
  s <- members$seed[members$word == w][1]
  if (is.na(s)) {
    cat(w, ": not in any group\n")
    return(invisible(NULL))
  }
  g <- members[members$seed == s, ]
  g <- g[order(-g$zipf), ]
  cat(w, "-> group of", s, ":", paste0(g$word, " (", g$zipf, ")"), "\n")
}

# The same words as before, to compare
for (w in c("loquacious", "laconic", "dauntless", "prosaic", "unsung",
            "domineering", "clumsy", "fond")) {
  show_group(w)
}

# --- 2b. Clues: the definition the group agrees on, and answers that match --

# Labels that make a definition unsuitable as a clue (old, rare, regional or
# offensive senses), e.g. "(obsolete) Physically short or truncated."
bad_labels <- paste0("\\b(obsolete|archaic|rare|dated|dialect|dialectal|slang|",
                     "vulgar|derogatory|offensive|nonstandard|India|Britain|",
                     "British|UK|US|Scotland|Ireland|Australia|Canada)\\b")

# Definitions that only point to another word instead of explaining it,
# e.g. "Alternative spelling of ..." or "Senses relating to curliness."
meta_defs <- paste0("^(Senses relating to|Alternative|Misspelling|Plural of|",
                    "Simple past|Past participle|Present participle|",
                    "Comparative|Superlative)|(form|spelling) of\\b")

# Design choice: clues longer than this are hard to read in a clue list
max_clue_chars <- 90

# Pattern that catches a word and its other forms, so clues can't give the
# answer away: long words match on their first five letters
# (loquacious -> "loqua", which also catches "loquacity")
forms_pattern <- function(words) {
  pats <- ifelse(nchar(words) >= 6, substr(words, 1, 5), paste0(words, "\\b"))
  paste0("\\b(", paste(pats, collapse = "|"), ")")
}

# A word's definitions for one part of speech, without the "adj\t" prefix
pos_defs <- function(defs, pos) {
  d <- strsplit(defs, " || ", fixed = TRUE)[[1]]
  d <- d[startsWith(d, paste0(pos, "\t"))]
  trimws(sub("^[a-z]+\t", "", d))
}

# Every definition of the seed that could work as a clue: right part of
# speech, no unwanted label, explains the word, doesn't contain the seed or
# one of its forms, and is between 10 and max_clue_chars characters long
candidate_clues <- function(defs, pos, seed) {
  d <- pos_defs(defs, pos)
  label <- ifelse(grepl("^\\(", d), sub("^(\\([^)]*\\)).*$", "\\1", d), "")
  d <- d[!grepl(bad_labels, label, ignore.case = TRUE, perl = TRUE)]
  d <- sub("^\\([^)]*\\)\\s*", "", d)                     # strip harmless labels
  d <- gsub("\\s*\\[[^]]*\\]", "", d)                     # notes like "[from 17th c.]"
  d <- sub("\\s*\\([^)]*\\)\\.?$", "", d)                 # trailing notes like "(of sounds)"
  d <- d[!grepl(meta_defs, d, ignore.case = TRUE, perl = TRUE)]
  d <- d[!grepl(forms_pattern(seed), d, ignore.case = TRUE, perl = TRUE)]
  d <- sub("[\\s.;:,]+$", "", d, perl = TRUE)            # trailing punctuation
  d[nchar(d) >= 10 & nchar(d) <= max_clue_chars]
}

# Text mining helpers: the meaningful words in a piece of text, reduced to
# their first five letters so related forms match ("courage", "courageous")
stop_words <- c("that", "this", "with", "from", "which", "what", "into", "about",
                "their", "being", "having", "showing", "lacking", "without",
                "especially", "usually", "often", "very", "more", "most", "such",
                "other", "something", "someone", "somebody", "person", "thing",
                "manner", "quality", "state", "characterized", "marked", "using",
                "given", "tending", "able", "like", "make", "made", "cause")

key_words <- function(text) {
  w <- tolower(unlist(strsplit(text, "[^A-Za-z]+")))
  w <- w[nchar(w) >= 4 & !(w %in% stop_words)]
  unique(substr(w, 1, 5))
}

# Does a member agree with a clue? Yes if the clue names the member, or the
# member's definitions share at least one key word with the clue
agrees <- function(clue, member, member_defs) {
  grepl(paste0("\\b", member, "\\b"), clue, ignore.case = TRUE, perl = TRUE) ||
    length(intersect(key_words(clue), key_words(member_defs))) > 0
}

# For one group: score every candidate clue by how many other members agree
# with it, keep the best (ties go to the earlier, more common definition),
# then keep only answers that agree with that clue and are not named in it
build_group <- function(s) {
  g    <- members[members$seed == s, ]
  pos  <- groups$pos[groups$seed == s]
  cand <- candidate_clues(g$defs[g$is_seed][1], pos, s)
  if (length(cand) == 0) return(NULL)
  
  others     <- g[!g$is_seed, ]
  other_defs <- sapply(others$defs, function(d) paste(pos_defs(d, pos), collapse = " "))
  
  scores <- sapply(cand, function(cl) {
    sum(mapply(agrees, cl, others$word, other_defs))
  })
  clue <- cand[which.max(scores)]
  
  named_in_clue <- sapply(others$word, function(w) {
    grepl(paste0("\\b", w, "\\b"), clue, ignore.case = TRUE, perl = TRUE)
  })
  keep_other <- !named_in_clue &
    mapply(agrees, clue, others$word, other_defs)
  
  kept <- rbind(g[g$is_seed, ], others[keep_other, ])
  if (nrow(kept) < 2) return(NULL)      # Easy and Hard need different words
  kept$clue <- clue
  kept
}

groups <- merge(data.frame(seed = names(group_size)),
                vocab_seeds[, c("word", "pos", "theme")],
                by.x = "seed", by.y = "word")

answers <- do.call(rbind, lapply(groups$seed, build_group))
rownames(answers) <- NULL

# One row per group, with its clue
groups <- merge(groups, unique(answers[, c("seed", "clue")]), by = "seed")

# --- Check the result -------------------------------------------------------
cat("Groups with an agreed clue and at least two answers:", nrow(groups), "\n")
table(pmin(table(answers$seed), 10))
summary(nchar(groups$clue))

# Show the group that contains a word: its clue and answers, most common first
show_word <- function(w) {
  s <- answers$seed[answers$word == w][1]
  if (is.na(s)) {
    cat(w, ": not in the word bank\n")
    return(invisible(NULL))
  }
  g <- answers[answers$seed == s, ]
  g <- g[order(-g$zipf), ]
  cat(w, ":", g$clue[1], "\n   ->", paste0(g$word, " (", g$zipf, ")"), "\n")
}

# The same groups as the last run, to compare
for (w in c("awkward", "laconic", "loquacious", "stipulate", "timid",
            "glitter", "nonchalance", "immodest", "sinister", "grumble",
            "inexpensive", "lurid", "tongue")) {
  show_word(w)
}

# --- 2c. Final filters, difficulty tiers and human review --------------------

# Spelling variants: British and American spellings of one word
# (lustreless / lusterless) count as a single answer; keep the more common.
# The key is only used for comparing words within a group.
spelling_key <- function(w) {
  w <- gsub("tre", "ter", w)
  w <- gsub("our", "or", w)
  w <- gsub("is(e|ed|es|ing|ation)$", "iz\\1", w)
  gsub("ll", "l", w)
}
answers$spell_key <- spelling_key(answers$word)
answers <- answers[order(answers$seed, -answers$zipf), ]
answers <- answers[!duplicated(answers[, c("seed", "spell_key")]), ]

# Data-driven choice: large groups are where meanings mix (in testing,
# "lurid" pulled in "happy" and "intelligent"), while groups of 2-5 answers
# held one meaning. Design choice: at least 3 answers, so Easy, Medium and
# Hard are always three different words.
min_answers <- 3
max_answers <- 5

n_ans   <- table(answers$seed)
keep    <- names(n_ans)[n_ans >= min_answers & n_ans <= max_answers]
answers <- answers[answers$seed %in% keep, ]
groups  <- groups[groups$seed %in% keep, ]
cat("Groups with", min_answers, "to", max_answers, "answers:", nrow(groups), "\n")

# Difficulty tiers within each group, ranked by how common each word is:
#   Easy = most common word, Medium = middle word, Hard = rarest word
make_tiers <- function(g) {
  g <- g[order(-g$zipf), ]
  n <- nrow(g)
  medium_row <- ceiling(n / 2)
  data.frame(
    seed        = g$seed[1],
    clue        = g$clue[1],
    easy        = g$word[1],
    medium      = g$word[medium_row],
    hard        = g$word[n],
    easy_zipf   = g$zipf[1],
    medium_zipf = g$zipf[medium_row],
    hard_zipf   = g$zipf[n],
    n_answers   = n,
    all_answers = paste(g$word, collapse = ", ")
  )
}

word_bank <- do.call(rbind, lapply(split(answers, answers$seed), make_tiers))
word_bank <- merge(word_bank, groups[, c("seed", "pos", "theme")], by = "seed")

# Data-driven choice: the Hard answer must be a vocabulary word, i.e. at or
# below Zipf 3.5, the upper edge of the vocabulary band found in Section 1d
vocab_max <- 3.5
word_bank <- word_bank[word_bank$hard_zipf <= vocab_max, ]
cat("Groups with a vocabulary-level Hard answer:", nrow(word_bank), "\n")

# Human review: automated cleaning cannot catch every mismatched meaning, so
# entries can be rejected by hand. The first run writes a review file with
# keep = "y" for every entry; change keep to "n" in Excel to drop an entry.
# The file is read on every run, so decisions are part of the reproducible
# pipeline. New entries not yet in the file are kept by default.
review_file <- file.path(data_dir, "word_bank_review.csv")
if (!file.exists(review_file)) {
  review <- word_bank[, c("seed", "clue", "easy", "medium", "hard")]
  review$keep <- "y"
  write.csv(review, review_file, row.names = FALSE)
}
review   <- read.csv(review_file)
rejected <- review$seed[tolower(trimws(review$keep)) == "n"]
word_bank <- word_bank[!(word_bank$seed %in% rejected), ]
rownames(word_bank) <- NULL
cat("Rejected in human review:", length(rejected), "\n")

# Clue edits from the review: where clue_edit is filled in, it replaces the
# original clue (unclear wording, clues that gave an answer away, clues that
# did not match their answers). The original clue stays in the review file.
if ("clue_edit" %in% names(review)) {
  edited <- review[!is.na(review$clue_edit) & trimws(review$clue_edit) != "",
                   c("seed", "clue_edit")]
  rows   <- match(edited$seed, word_bank$seed)
  keep   <- !is.na(rows)
  word_bank$clue[rows[keep]] <- edited$clue_edit[keep]
  cat("Clues rewritten in human review:", sum(keep), "\n")
}

# Save the word bank: this is the project's main dataset
write.csv(word_bank, file.path(data_dir, "word_bank.csv"), row.names = FALSE)

# --- Check the result -------------------------------------------------------
cat("Final word bank:", nrow(word_bank), "clues |", ncol(word_bank), "columns\n")
table(word_bank$pos)
table(word_bank$n_answers)

# How far apart are Easy and Hard? (bigger gap = clearer difficulty levels)
summary(word_bank$easy_zipf - word_bank$hard_zipf)

# Fifteen random entries
word_bank[sample(nrow(word_bank), 15), c("clue", "easy", "medium", "hard")]

# --- 2d. Merriam-Webster details for every answer word -----------------------
# Only words that appear as an answer in the final word bank are looked up:
# the Easy, Medium and Hard columns. Results are cached, so no word is
# requested twice (free key: 1,000 lookups per day).
#
# Details are stored per word AND part of speech, so the dictionary entry
# matches the puzzle's meaning: "collect" is a verb in the word bank, but
# Merriam-Webster's first entry is the noun ("a short prayer"). A few words
# answer clues with two parts of speech ("calm" as a noun and an adjective).
mw_file   <- file.path(cache_dir, "mw_details.csv")
pos_names <- c(adj = "adjective", n = "noun", v = "verb")

answer_pos <- unique(data.frame(
  word       = c(word_bank$easy, word_bank$medium, word_bank$hard),
  wanted_pos = unname(pos_names[rep(word_bank$pos, 3)])
))
answer_words <- sort(unique(answer_pos$word))
cat("Distinct answer words:", length(answer_words),
    "| word and part-of-speech pairs:", nrow(answer_pos), "\n")

# Cached details. Rows saved before the part-of-speech check have no
# wanted_pos: they are kept where their entry already has the wanted part of
# speech (or Merriam-Webster does not have the word); the rest are looked up
# again so the right entry can be chosen.
mw_cache <- NULL
if (file.exists(mw_file)) {
  mw_cache <- read.csv(mw_file, fileEncoding = "UTF-8")
  if (!"wanted_pos" %in% names(mw_cache)) mw_cache$wanted_pos <- NA
  old      <- is.na(mw_cache$wanted_pos)
  old_rows <- merge(mw_cache[old, names(mw_cache) != "wanted_pos"],
                    answer_pos, by = "word")
  old_rows <- old_rows[is.na(old_rows$part_of_speech) |
                         old_rows$part_of_speech == old_rows$wanted_pos, ]
  mw_cache <- rbind(mw_cache[!old, ], old_rows[, names(mw_cache)])
}

cached <- if (is.null(mw_cache)) character(0) else
  paste(mw_cache$word, mw_cache$wanted_pos)
todo   <- answer_pos[!(paste(answer_pos$word, answer_pos$wanted_pos) %in% cached), ]
cat("Pairs already cached:", nrow(answer_pos) - nrow(todo),
    "| to look up:", nrow(todo), "\n")

if (nrow(todo) > 0 && mw_key == "") {
  cat("No Merriam-Webster key found: using cached details only.\n")
} else if (nrow(todo) > 0) {
  for (start in seq(1, nrow(todo), by = batch_size)) {
    end      <- min(start + batch_size - 1, nrow(todo))
    batch    <- todo[start:end, ]
    batch_df <- do.call(rbind, mapply(mw_get_word, batch$word, batch$wanted_pos,
                                      SIMPLIFY = FALSE))
    
    # If every request in a batch failed, the daily limit or the connection
    # is the likely cause: stop and continue on a later run
    if (is.null(batch_df)) {
      cat("Every request in this batch failed. Stopping; rerun later to continue.\n")
      break
    }
    
    # Add the batch to the cache and save the whole file
    mw_cache <- rbind(mw_cache, batch_df[, names(batch_df)])
    write.csv(mw_cache, mw_file, row.names = FALSE, fileEncoding = "UTF-8")
    cat("Looked up", end, "of", nrow(todo), "pairs |",
        nrow(batch) - nrow(batch_df), "failed in this batch (will retry)\n")
  }
}

# --- Check the result -------------------------------------------------------
if (!file.exists(mw_file)) {
  stop("No Merriam-Webster details found. Add MW_API_KEY to .Renviron ",
       "and rerun, or copy mw_details.csv into data/api_cache/.")
}
mw_details <- read.csv(mw_file, fileEncoding = "UTF-8")
if (!"wanted_pos" %in% names(mw_details)) mw_details$wanted_pos <- NA
mw_details <- merge(answer_pos, mw_details, by = c("word", "wanted_pos"))
cat("Pairs with Merriam-Webster details:", nrow(mw_details),
    "of", nrow(answer_pos), "\n")

# Entries whose part of speech still differs from the puzzle's
# (Merriam-Webster has no entry for that part of speech)
cat("Part of speech differs from the puzzle:",
    sum(!is.na(mw_details$part_of_speech) &
          mw_details$part_of_speech != mw_details$wanted_pos), "\n")

# How many pairs have each kind of detail
colSums(!is.na(mw_details[, c("part_of_speech", "meanings", "example",
                              "etymology", "first_use")]))

# Five random examples
mw_details[sample(nrow(mw_details), 5), ]