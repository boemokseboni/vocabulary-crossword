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
#   it, builds criss-cross crossword grids and serves the game in Shiny.
#   Easy, Medium and Hard puzzles share the same clues but use progressively
#   rarer answers, and every solved puzzle ends with a "learn the words"
#   panel showing each answer's meaning, example, origin and first known use.
#
# Sections:
#   0. Setup
#   1. Data collection (Datamuse and Merriam-Webster APIs)
#   2. Building and cleaning the word bank
#   3. Exploratory data analysis
#   4. Statistical modeling
#   5. Puzzle builder
#   6. The game (Shiny app)
#
# Data sources:
#   - Datamuse API (https://www.datamuse.com/api/): WordNet synonym sets
#     (Princeton University), Wiktionary definitions (CC BY-SA) used as clues,
#     and word frequencies from Google Books Ngrams
#   - Merriam-Webster Collegiate Dictionary API (https://dictionaryapi.com):
#     part of speech, meanings, example, etymology and first known use for
#     every answer word (free key for non-commercial use)
#   API results are cached in data/api_cache/, so the script reruns without
#   an internet connection once the first pull is complete.
#
# How to run:
#   1. Change the setwd() path in Section 0 to the project folder (the one
#      that contains Code/ and data/).
#   2. Optional: add MW_API_KEY=your-key to ~/.Renviron and restart R. The key
#      is only needed to pull new Merriam-Webster details and never appears
#      in this script.
#   3. Select all (Ctrl + A) and run (Ctrl + Enter) in RStudio. Avoid the
#      "Run App" button: it runs everything but hides the printed results.
#      With the cached data and the prebuilt puzzles (data/puzzles.rds), it
#      takes about 1 minute and ends by opening the game.
# =============================================================================


# =============================================================================
# 0. Setup
# =============================================================================

# Packages used in this project
#   httr       - sends requests to the web APIs
#   jsonlite   - converts the APIs' JSON replies into R data
#   ggplot2    - charts for the exploratory analysis
#   factoextra - elbow plot and cluster plot for k-means clustering
#   shiny      - the interactive crossword game
packages <- c("httr", "jsonlite", "ggplot2", "factoextra", "shiny")

# Install any package that is missing, then load every package
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Working directory: the project folder (the one that contains Code/ and data/)
setwd("C:/Users/boemo/OneDrive/Desktop/School Documents/DSS 665 - R Statistical Programming/Final Project")

# Folders for cached API data and saved outputs
data_dir   <- "data"
cache_dir  <- file.path(data_dir, "api_cache")
output_dir <- "output"
dir.create(data_dir,   showWarnings = FALSE)
dir.create(cache_dir,  showWarnings = FALSE)
dir.create(output_dir, showWarnings = FALSE)

# Random seed, so every random step can be reproduced
set.seed(2026)


# The Section 5e test of how many attempts the puzzle builder needs takes
# about 5 minutes; its results are summarized in the comments there.
# Set to TRUE to rerun it.
run_slow_checks <- FALSE

# =============================================================================
# 1. Data collection: Datamuse and Merriam-Webster APIs
# =============================================================================

# --- 1a. Datamuse API (WordNet synonyms, definitions and frequencies) -------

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

# --- 1b. Merriam-Webster Collegiate Dictionary API --------------------------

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
#   3.5 to 4.5    : everyday words (calm, silent, bold), kept as anchors
#                   for Easy answers
#   above 4.5     : very common words (soft, small, difficult), excluded
# The range is deliberately wide: Section 2 decides which synonym groups are
# hard enough to keep, without new API calls.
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

# Synonyms already in the cache; only the remaining seeds are requested
synonyms_raw <- NULL
if (file.exists(syn_file)) {
  synonyms_raw <- read.csv(syn_file)
}
todo_seeds <- setdiff(vocab_seeds$word, synonyms_raw$seed)
cat("Seeds already cached:", length(unique(synonyms_raw$seed)),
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
      synonyms_raw <- rbind(synonyms_raw, batch_df)
    }
    cat("Pulled", end, "of", length(todo_seeds), "seeds\n")
  }
}

# --- Check the result -------------------------------------------------------
cat("Synonym rows in cache:", nrow(synonyms_raw), "\n")

# Seeds whose request failed every time (rerun this section to retry them)
missing_seeds <- setdiff(vocab_seeds$word, unique(synonyms_raw$seed))
cat("Seeds still missing after this run:", length(missing_seeds), "\n")

# How many synonyms each seed has (10 = ten or more)
group_size <- tapply(!is.na(synonyms_raw$synonym), synonyms_raw$seed, sum)
cat("Seeds with at least one synonym:", sum(group_size > 0),
    "of", length(group_size), "\n")
table(pmin(group_size, 10))

# Example: the synonyms of "loquacious"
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

# Example groups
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

# Example groups with their clues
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

# Data-driven choice: large groups are where meanings mix (e.g.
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

# Pairs already in the cache; only the rest are looked up
mw_cache <- NULL
if (file.exists(mw_file)) {
  mw_cache <- read.csv(mw_file, fileEncoding = "UTF-8")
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
    mw_cache <- rbind(mw_cache, batch_df)
    write.csv(mw_cache, mw_file, row.names = FALSE, fileEncoding = "UTF-8")
    cat("Looked up", end, "of", nrow(todo), "pairs |",
        nrow(batch) - nrow(batch_df), "failed in this batch (will retry)\n")
  }
}

# --- Check the result -------------------------------------------------------
# Without the cached file and a key, the game still runs without word details
if (!is.null(mw_cache)) {
  mw_details <- merge(answer_pos, mw_cache, by = c("word", "wanted_pos"))
  cat("Pairs with Merriam-Webster details:", nrow(mw_details),
      "of", nrow(answer_pos), "\n")
  
  # Pairs whose entry still has another part of speech (Merriam-Webster has
  # no entry for the wanted one)
  cat("Part of speech differs from the puzzle:",
      sum(!is.na(mw_details$part_of_speech) &
            mw_details$part_of_speech != mw_details$wanted_pos), "\n")
  
  # How many pairs have each kind of detail, and five random examples
  print(colSums(!is.na(mw_details[, c("part_of_speech", "meanings", "example",
                                      "etymology", "first_use")])))
  print(mw_details[sample(nrow(mw_details), 5), ])
} else {
  mw_details <- NULL
  cat("No Merriam-Webster details found: the game runs without them.\n")
}

# =============================================================================
# 3. Exploratory data analysis
# =============================================================================

# --- 3a. First look at the word bank ------------------------------------------
cat("Clues:", nrow(word_bank), "| columns:", ncol(word_bank), "\n")
str(word_bank)
summary(word_bank[, c("easy_zipf", "medium_zipf", "hard_zipf", "n_answers")])

# --- 3b. One row per answer word ----------------------------------------------
# The word bank has one row per clue, which is the unit the game uses. To
# compare the difficulty tiers, reshape it so each answer word is its own row:
# three rows per clue (Easy, Medium, Hard).
words_long <- rbind(
  data.frame(seed = word_bank$seed, tier = "Easy",   word = word_bank$easy,
             zipf = word_bank$easy_zipf,   pos = word_bank$pos),
  data.frame(seed = word_bank$seed, tier = "Medium", word = word_bank$medium,
             zipf = word_bank$medium_zipf, pos = word_bank$pos),
  data.frame(seed = word_bank$seed, tier = "Hard",   word = word_bank$hard,
             zipf = word_bank$hard_zipf,   pos = word_bank$pos)
)
words_long$tier   <- factor(words_long$tier, levels = c("Easy", "Medium", "Hard"))
words_long$length <- nchar(words_long$word)
words_long$pos    <- factor(words_long$pos, levels = c("adj", "n", "v"),
                            labels = c("Adjective", "Noun", "Verb"))

# Check the reshape: three rows per clue and no missing values
cat("Rows:", nrow(words_long), "| expected:", 3 * nrow(word_bank), "\n")
colSums(is.na(words_long))

# One clue's three rows, to see the new shape
words_long[words_long$seed == word_bank$seed[1], ]

# Compare the tiers: how common the words are, and how long
tier_stats <- data.frame(
  words         = as.vector(table(words_long$tier)),
  mean_zipf     = tapply(words_long$zipf,   words_long$tier, mean),
  median_zipf   = tapply(words_long$zipf,   words_long$tier, median),
  sd_zipf       = tapply(words_long$zipf,   words_long$tier, sd),
  mean_length   = tapply(words_long$length, words_long$tier, mean),
  median_length = tapply(words_long$length, words_long$tier, median)
)
round(tier_stats, 2)

# Words that are the answer to more than one clue
word_counts <- table(words_long$word)
repeats     <- word_counts[word_counts > 1]
cat("Distinct answer words:", length(word_counts),
    "| used in more than one clue:", length(repeats), "\n")
head(sort(repeats, decreasing = TRUE), 15)

# --- 3c. Do the difficulty tiers overlap? -------------------------------------
# Tiers are assigned within each clue (most common word = Easy), so the same
# word could be Easy in one clue and Hard in another. Check how often that
# happens, and how much the tiers' frequencies overlap overall.

# Repeated words: in how many different tiers does each one appear?
rep_long       <- words_long[words_long$word %in% names(repeats), ]
tiers_per_word <- tapply(as.character(rep_long$tier), rep_long$word,
                         function(t) length(unique(t)))
table(tiers_per_word)

# Examples of words that appear in more than one tier
mixed <- names(tiers_per_word)[tiers_per_word > 1]
mixed_rows <- rep_long[rep_long$word %in% mixed, c("word", "tier", "zipf", "seed")]
head(mixed_rows[order(mixed_rows$word, mixed_rows$tier), ], 20)

# Overall overlap: frequency ranges of the three tiers side by side
tapply(words_long$zipf, words_long$tier, range)

# Median frequency of each tier (also used for Figure 1)
tier_medians <- data.frame(
  tier   = factor(levels(words_long$tier), levels = levels(words_long$tier)),
  median = as.vector(tapply(words_long$zipf, words_long$tier, median))
)

# Share of Hard answers that are more common than the median Easy answer,
# and share of Easy answers that are rarer than the median Hard answer
mean(words_long$zipf[words_long$tier == "Hard"] > tier_medians$median[1])
mean(words_long$zipf[words_long$tier == "Easy"] < tier_medians$median[3])

# Figure 1: frequency distribution of each tier, with tier medians
tier_colors <- c(Easy = "#257DE0", Medium = "#F47230", Hard = "#00B894")

tier_medians$label <- paste0(tier_medians$tier, " median\n",
                             format(round(tier_medians$median, 2), nsmall = 2))

# Height for the median labels: just above the tallest curve
peak_height <- max(tapply(words_long$zipf, words_long$tier,
                          function(z) max(density(z)$y)))

fig1 <- ggplot(words_long, aes(x = zipf, fill = tier, color = tier)) +
  geom_density(alpha = 0.15, linewidth = 0.8) +
  geom_segment(data = tier_medians,
               aes(x = median, xend = median, y = 0, yend = peak_height * 1.08,
                   color = tier),
               linetype = "dashed", linewidth = 0.7, show.legend = FALSE) +
  geom_text(data = tier_medians,
            aes(x = median, y = peak_height * 1.12, label = label),
            inherit.aes = FALSE, vjust = 0, size = 3.3, color = "grey25",
            lineheight = 0.9) +
  expand_limits(y = peak_height * 1.3) +
  scale_fill_manual(values = tier_colors) +
  scale_color_manual(values = tier_colors) +
  scale_x_continuous(breaks = 2:5,
                     labels = c("2\n(1 per 10 million words)",
                                "3\n(1 per million)",
                                "4\n(10 per million)",
                                "5\n(100 per million)")) +
  labs(title = "How common are the answers at each difficulty level?",
       subtitle = paste("Each curve shows how the", nrow(word_bank),
                        "answers in a tier are spread across word frequency;",
                        "\ndashed lines mark each tier's median"),
       x = "Word frequency (Zipf scale: each step = 10 times more common)",
       y = "Share of answers (density)",
       fill = "Tier", color = "Tier",
       caption = "Source: word frequencies from Google Books Ngrams, via the Datamuse API") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank())
print(fig1)
ggsave(file.path(output_dir, "fig1_zipf_by_tier.png"), fig1,
       width = 8, height = 5.5, dpi = 300)

# --- 3d. Word length by tier --------------------------------------------------
# Each puzzle uses one tier's answers, so word length per tier decides how big
# the crossword grid needs to be.

# Number of answers of each length, by tier
table(words_long$length, words_long$tier)

# Length summary per tier
tapply(words_long$length, words_long$tier, summary)

# Share of each tier's answers (%) that fit grids of different widths:
# a word fits a grid of width w if it has w letters or fewer
grid_widths <- 7:12
fit_share <- sapply(grid_widths, function(w) {
  tapply(words_long$length <= w, words_long$tier, mean)
})
colnames(fit_share) <- paste0("fits_", grid_widths)
round(fit_share * 100, 1)

# =============================================================================
# 4. Statistical modeling
# =============================================================================

# --- 4a. Are longer words rarer? Simple linear regression ---------------------
# Unit of analysis: each distinct answer word once. A word that answers several
# clues has a single frequency and length, so counting it more than once would
# give it extra weight.
words_unique <- words_long[!duplicated(words_long$word),
                           c("word", "zipf", "length", "pos")]
cat("Distinct words:", nrow(words_unique), "\n")

# Strength and direction of the linear relationship
cor(words_unique$length, words_unique$zipf)

# Model: word frequency explained by word length
slr <- lm(zipf ~ length, data = words_unique)
summary(slr)

# Scatterplot with the fitted line (jitter spreads out words of equal length)
plot(jitter(words_unique$length), words_unique$zipf,
     xlab = "Word length (letters)", ylab = "Zipf frequency",
     main = "Word length and word frequency", col = "grey40")
abline(slr, col = "red", lwd = 2)

# Assumption check: residuals should be roughly normal
hist(resid(slr), breaks = 30, main = "Residuals of the length model",
     xlab = "Residual (Zipf)")
shapiro.test(resid(slr))

# --- 4b. Adding part of speech: multiple linear regression --------------------
# Part of speech enters as dummy variables (Adjective is the reference group),
# so each coefficient compares nouns or verbs with adjectives of the same length.
table(words_unique$pos)

mlr <- lm(zipf ~ length + pos, data = words_unique)
summary(mlr)

# Does adding part of speech improve on the length-only model? (F-test)
anova(slr, mlr)

# Assumption checks: residuals vs fitted values, and residual distribution
plot(fitted(mlr), resid(mlr), col = "grey40",
     xlab = "Fitted Zipf frequency", ylab = "Residual",
     main = "Residuals vs fitted values (length + part of speech)")
abline(h = 0, lty = 2, col = "red")
hist(resid(mlr), breaks = 30, main = "Residuals of the length + part-of-speech model",
     xlab = "Residual (Zipf)")

# --- 4c. General exploration: how do the clue-level variables relate? ---------
# One row per clue. Includes every numeric property of a clue, plus answer
# lengths and clue length, which are not examined above.
clue_vars <- data.frame(
  easy_zipf   = word_bank$easy_zipf,
  medium_zipf = word_bank$medium_zipf,
  hard_zipf   = word_bank$hard_zipf,
  tier_gap    = word_bank$easy_zipf - word_bank$hard_zipf,
  n_answers   = word_bank$n_answers,
  clue_chars  = nchar(word_bank$clue),
  easy_len    = nchar(word_bank$easy),
  medium_len  = nchar(word_bank$medium),
  hard_len    = nchar(word_bank$hard)
)
summary(clue_vars)

# Correlation matrix (values from -1 to 1; 0 = no linear relationship)
round(cor(clue_vars), 2)

# Scatterplot matrix of the variables not examined above
pairs(clue_vars[, c("hard_zipf", "tier_gap", "n_answers", "clue_chars", "hard_len")],
      col = rgb(0.26, 0.57, 0.78, 0.4), pch = 16,
      main = "Clue-level variables")

# --- 4d. Do clues fall into natural difficulty groups? k-means clustering ----
# Features: how common each tier's answer is, and how long it is (the two
# properties that vary by tier). Left out, with reasons:
#   tier_gap   - computed from the Zipf columns, so it would count them twice
#   n_answers  - a by-product of the data cleaning, not a property of difficulty
#   clue_chars - unrelated to every other variable in 4c
cluster_features <- clue_vars[, c("easy_zipf", "medium_zipf", "hard_zipf",
                                  "easy_len", "medium_len", "hard_len")]

# Standardize so Zipf scores and letter counts are on the same scale
# (each column gets mean 0 and standard deviation 1)
cluster_scaled <- scale(cluster_features)
round(apply(cluster_scaled, 2, mean), 2)
round(apply(cluster_scaled, 2, sd), 2)

# Elbow method: total within-cluster variation for k = 1 to 8 clusters.
# k-means starts from random points, so the seed is set for reproducibility.
set.seed(2026)
fviz_nbclust(cluster_scaled, kmeans, method = "wss", nstart = 25, k.max = 8)

# The same values as numbers, with the % reduction from each extra cluster
set.seed(2026)
wss <- sapply(1:8, function(k) {
  kmeans(cluster_scaled, centers = k, nstart = 25)$tot.withinss
})
data.frame(k = 1:8, within_ss = round(wss, 1),
           pct_reduction = c(NA, round(-diff(wss) / head(wss, -1) * 100, 1)))

# Elbow choice: k = 3. From the 4th cluster on, each extra cluster reduces
# within-cluster variation by less than 10%, with no further bend.
set.seed(2026)
k3 <- kmeans(cluster_scaled, centers = 3, nstart = 25)
k3$size

# Share of total variation explained by the cluster grouping
round(k3$betweenss / k3$totss * 100, 1)

# Cluster profiles in the original units (Zipf and letters), which are
# easier to interpret than the scaled centers
profiles <- aggregate(cluster_features, by = list(cluster = k3$cluster), FUN = mean)
round(profiles, 2)

# Cluster plot: with six features, factoextra shows the clues on the two
# principal components that capture the most variation
fviz_cluster(k3, data = cluster_scaled, geom = "point",
             ellipse.type = "convex", ggtheme = theme_minimal(),
             main = "Clues grouped by k-means (k = 3)")

# Five example clues from each cluster
for (cl in 1:3) {
  cat("\nCluster", cl, "\n")
  print(head(word_bank[k3$cluster == cl, c("clue", "easy", "medium", "hard")], 5))
}

# --- 4e. Which words answer more than one clue? Logistic regression ----------
# Outcome: 1 if a word is the answer to two or more clues, 0 if only one.
# The puzzle builder must never use a word twice, so knowing which kinds of
# words repeat helps plan for it.
words_unique$repeated <- as.integer(word_counts[words_unique$word] > 1)
table(words_unique$repeated)
round(mean(words_unique$repeated) * 100, 1)   # % of words that repeat

logit_model <- glm(repeated ~ zipf + length + pos,
                   family = "binomial", data = words_unique)
summary(logit_model)

# Odds ratios: how the odds of repeating change per one-unit increase in each
# predictor (above 1 = more likely to repeat), with 95% confidence intervals
round(exp(cbind(odds_ratio = coef(logit_model), confint.default(logit_model))), 2)

# --- 4f. What predicts the gap between Easy and Hard? -------------------------
# Expected in part by construction: a group with more answers spans a wider
# range of frequencies, so its rarest and most common words sit further apart.
# The question is how large that effect is.
tapply(clue_vars$tier_gap, clue_vars$n_answers, mean)
tapply(clue_vars$tier_gap, clue_vars$n_answers, length)

boxplot(tier_gap ~ n_answers, data = clue_vars,
        col = "grey37",
        xlab = "Number of answers in the group",
        ylab = "Easy Zipf minus Hard Zipf",
        main = "Easy-to-Hard gap by group size")

gap_model <- lm(tier_gap ~ n_answers, data = clue_vars)
summary(gap_model)

# --- 4g. Does word frequency differ by part of speech? One-way ANOVA ----------
# Unlike 4b, this ignores word length. Comparing the two results shows whether
# length was behind any difference between parts of speech.

# Group summaries
tapply(words_unique$zipf, words_unique$pos, mean)
tapply(words_unique$zipf, words_unique$pos, sd)

# Graph first
boxplot(zipf ~ pos, data = words_unique, col = "grey37",
        ylab = "Zipf frequency", xlab = "Part of speech",
        main = "Word frequency by part of speech")

# One-way ANOVA and pairwise comparisons
pos_aov <- aov(zipf ~ pos, data = words_unique)
summary(pos_aov)
TukeyHSD(pos_aov)

# Assumption checks: normal residuals and equal variances across groups
shapiro.test(resid(pos_aov))
bartlett.test(zipf ~ pos, data = words_unique)

# Rank-based alternative that does not assume normality
kruskal.test(zipf ~ pos, data = words_unique)

# Do parts of speech differ in length? (helps explain any gap between 4b and 4g)
tapply(words_unique$length, words_unique$pos, mean)

# =============================================================================
# 5. Puzzle builder
# =============================================================================

# --- 5a. Choosing the clues for a puzzle --------------------------------------
# Design choice: 8 clues per puzzle
clues_per_puzzle <- 8

# Each clue's full list of answers (all levels), and the key words of its
# wording (key_words() from Section 2b)
word_bank$answer_set <- strsplit(word_bank$all_answers, ", ")
word_bank$clue_keys  <- lapply(word_bank$clue, key_words)

# Choose the clues for one puzzle. The puzzle number is the random seed, so
# puzzle 12 is always the same puzzle. A clue is skipped if it shares an
# answer word, or a key word in its wording, with a clue already chosen.
pick_clues <- function(puzzle_id) {
  set.seed(puzzle_id)
  chosen       <- integer(0)
  used_answers <- character(0)
  used_keys    <- character(0)
  for (i in sample(nrow(word_bank))) {
    same_answer  <- any(word_bank$answer_set[[i]] %in% used_answers)
    same_wording <- any(word_bank$clue_keys[[i]] %in% used_keys)
    if (!same_answer && !same_wording) {
      chosen       <- c(chosen, i)
      used_answers <- c(used_answers, word_bank$answer_set[[i]])
      used_keys    <- c(used_keys, word_bank$clue_keys[[i]])
    }
    if (length(chosen) == clues_per_puzzle) break
  }
  word_bank[chosen, ]
}

# Puzzle #1
p1 <- pick_clues(1)
p1[, c("clue", "easy", "medium", "hard")]

# The same puzzle number always gives the same clues
identical(pick_clues(1), p1)

# A different number gives different clues
pick_clues(2)[, c("clue", "easy", "medium", "hard")]

# Check the first rule on 500 puzzles: no word appears twice within a puzzle
no_repeats <- sapply(1:500, function(id) {
  all_words <- unlist(pick_clues(id)$answer_set)
  !any(duplicated(all_words))
})
all(no_repeats)

# Check the second rule on 500 puzzles: no two clues share a key word
no_shared_wording <- sapply(1:500, function(id) {
  !any(duplicated(unlist(pick_clues(id)$clue_keys)))
})
all(no_shared_wording)

# How evenly are clues used across those 500 puzzles?
clue_use <- table(factor(unlist(lapply(1:500, function(id) pick_clues(id)$seed)),
                         levels = word_bank$seed))
summary(as.vector(clue_use))

# --- 5b. Puzzle difficulty: how hard is each puzzle at each level? -----------
# Design choice: difficulty is based on answer frequency only.
# A puzzle's raw difficulty is the average Zipf frequency of its 8 answers at
# the chosen level (lower = rarer words = harder).
levels_game <- c(Easy = "easy", Medium = "medium", Hard = "hard")

puzzle_zipf <- function(puzzle, level) {
  mean(puzzle[[paste0(level, "_zipf")]])
}

# Puzzle #1 at each level
sapply(levels_game, function(lv) puzzle_zipf(p1, lv))

# Raw difficulty of puzzles 1-500 at each level
difficulty <- data.frame(
  puzzle_id = rep(1:500, times = 3),
  level     = factor(rep(levels_game, each = 500), levels = levels_game),
  mean_zipf = c(sapply(1:500, function(id) puzzle_zipf(pick_clues(id), "easy")),
                sapply(1:500, function(id) puzzle_zipf(pick_clues(id), "medium")),
                sapply(1:500, function(id) puzzle_zipf(pick_clues(id), "hard")))
)

# Spread of puzzle difficulty within each level
tapply(difficulty$mean_zipf, difficulty$level, summary)

# Do the levels overlap at the puzzle level? Share of Easy puzzles that are
# harder (lower average Zipf) than the median Hard puzzle, and the reverse
hard_median <- median(difficulty$mean_zipf[difficulty$level == "hard"])
easy_median <- median(difficulty$mean_zipf[difficulty$level == "easy"])
mean(difficulty$mean_zipf[difficulty$level == "easy"] < hard_median)
mean(difficulty$mean_zipf[difficulty$level == "hard"] > easy_median)

# Distribution of puzzle difficulty by level
boxplot(mean_zipf ~ level, data = difficulty, col = "grey37",
        names = c("Easy", "Medium", "Hard"),
        ylab = "Average Zipf of the 8 answers (lower = harder)",
        main = "Puzzle difficulty by level (puzzles 1-500)")

# --- 5c. The crossword grid and the placement rules -------------------------
# Words are placed on a large working grid, then the grid is trimmed to the
# area actually used. Empty cells are stored as "".
work_size <- 30   # working grid: room to grow in every direction
max_grid  <- 13   # design choice: the final grid is at most 13 x 13

new_grid <- function() {
  matrix("", nrow = work_size, ncol = work_size)
}

# The cells a word covers, given the row and column of its first letter and
# its direction ("across" or "down")
word_cells <- function(word, row, col, dir) {
  n <- nchar(word)
  if (dir == "across") {
    data.frame(row = rep(row, n), col = col:(col + n - 1))
  } else {
    data.frame(row = row:(row + n - 1), col = rep(col, n))
  }
}

# Write a word's letters into the grid (in capitals, as in a crossword)
place_word <- function(grid, word, row, col, dir) {
  cells <- word_cells(word, row, col, dir)
  grid[cbind(cells$row, cells$col)] <- strsplit(toupper(word), "")[[1]]
  grid
}

# Cut the grid down to the rows and columns that contain letters
trim_grid <- function(grid) {
  used_rows <- which(rowSums(grid != "") > 0)
  used_cols <- which(colSums(grid != "") > 0)
  grid[min(used_rows):max(used_rows), min(used_cols):max(used_cols), drop = FALSE]
}

# Print a grid in the console, with "." for empty cells
show_grid <- function(grid) {
  g <- trim_grid(grid)
  g[g == ""] <- "."
  for (r in 1:nrow(g)) {
    cat(g[r, ], "\n")
  }
}

# Example: two Hard answers from Puzzle #1, placed by hand so they cross
# ("careen" across, "remiss" down through its R)
g <- new_grid()
g <- place_word(g, "careen", row = 15, col = 13, dir = "across")
g <- place_word(g, "remiss", row = 15, col = 15, dir = "down")
show_grid(g)
dim(trim_grid(g))

# Letter in a cell, or "" if the cell is outside the grid
cell_at <- function(grid, r, c) {
  if (r < 1 || r > nrow(grid) || c < 1 || c > ncol(grid)) {
    return("")
  }
  grid[r, c]
}

# Can a word go here? Returns the number of crossings if the placement is
# legal, or -1 if it breaks a rule. Crossword rules:
#   1. the word stays inside the working grid
#   2. every cell is empty or already holds the same letter (a crossing)
#   3. the cells just before and just after the word are empty, so it does
#      not join onto another word
#   4. a new letter has no letters beside it, so the word does not sit
#      alongside another word and create unintended letter pairs
#   5. no two crossings in a row (that would mean lying on top of a word)
can_place <- function(grid, word, row, col, dir) {
  letters_w <- strsplit(toupper(word), "")[[1]]
  n         <- length(letters_w)
  
  # One step along the word: across moves right, down moves down
  dr <- if (dir == "across") 0 else 1
  dc <- if (dir == "across") 1 else 0
  
  # The cells the word would cover
  rows <- row + dr * (0:(n - 1))
  cols <- col + dc * (0:(n - 1))
  
  # Rule 1
  if (min(rows, cols) < 1 || max(rows, cols) > work_size) {
    return(-1)
  }
  
  # Rule 3
  if (cell_at(grid, row - dr, col - dc) != "" ||
      cell_at(grid, rows[n] + dr, cols[n] + dc) != "") {
    return(-1)
  }
  
  crossings  <- 0
  last_cross <- FALSE
  for (i in 1:n) {
    r <- rows[i]
    c <- cols[i]
    if (grid[r, c] == letters_w[i]) {
      if (last_cross) return(-1)                      # Rule 5
      crossings  <- crossings + 1
      last_cross <- TRUE
    } else if (grid[r, c] == "") {
      if (cell_at(grid, r - dc, c - dr) != "" ||
          cell_at(grid, r + dc, c + dr) != "") {
        return(-1)                                    # Rule 4
      }
      last_cross <- FALSE
    } else {
      return(-1)                                      # Rule 2
    }
  }
  crossings
}

# Check each rule on the example grid (1 = legal with one crossing, -1 = illegal)
can_place(g, "creep", row = 15, col = 13, dir = "down")    # legal: crosses the C
can_place(g, "shake", row = 19, col = 15, dir = "across")  # legal: crosses an S
can_place(g, "sway",  row = 13, col = 14, dir = "down")    # breaks rule 4
can_place(g, "dire",  row = 15, col = 19, dir = "across")  # breaks rule 3
can_place(g, "careen", row = 15, col = 28, dir = "across") # breaks rule 1
can_place(g, "fear",     row = 15, col = 14, dir = "down")   # breaks rule 2: F would replace CAREEN's A
can_place(g, "scareens", row = 15, col = 12, dir = "across") # breaks rule 5: lies on top of CAREEN

# Every legal spot where a word could cross the words already on the grid.
# For each letter of the word, find the cells holding that letter, line the
# word up through that cell (across and down), and keep the spots that pass
# can_place() with at least one crossing.
find_spots <- function(grid, word) {
  letters_w <- strsplit(toupper(word), "")[[1]]
  rows <- integer(0)
  cols <- integer(0)
  dirs <- character(0)
  for (i in seq_along(letters_w)) {
    matches <- which(grid == letters_w[i], arr.ind = TRUE)
    if (nrow(matches) == 0) next
    for (m in 1:nrow(matches)) {
      for (dir in c("across", "down")) {
        # Start the word so that its letter i lands on the matching cell
        row <- matches[m, 1]
        col <- matches[m, 2]
        if (dir == "across") col <- col - (i - 1)
        if (dir == "down")   row <- row - (i - 1)
        if (can_place(grid, word, row, col, dir) >= 1) {
          rows <- c(rows, row)
          cols <- c(cols, col)
          dirs <- c(dirs, dir)
        }
      }
    }
  }
  # A word crossing at two letters is found twice; keep one copy
  spots <- unique(data.frame(row = unname(rows), col = unname(cols), dir = dirs))
  rownames(spots) <- NULL
  spots
}

# Legal spots on the example grid for the other Hard answers of Puzzle #1
others <- setdiff(p1$hard, c("careen", "remiss"))
sapply(others, function(w) nrow(find_spots(g, w)))

find_spots(g, others[1])

# --- 5d. Independent checks of the placement rules --------------------------
# Reads every run of 2+ letters across each row and down each column, the way a
# player would see them. Does not use can_place() or find_spots().
grid_runs <- function(grid) {
  lines <- c(lapply(1:nrow(grid), function(r) grid[r, ]),
             lapply(1:ncol(grid), function(c) grid[, c]))
  runs <- character(0)
  for (line in lines) {
    text   <- paste(ifelse(line == "", " ", line), collapse = "")
    pieces <- strsplit(trimws(text), " +")[[1]]
    runs   <- c(runs, pieces[nchar(pieces) >= 2])
  }
  runs
}

# A grid is valid if its runs of letters are exactly the placed words
check_grid <- function(grid, words) {
  identical(sort(grid_runs(grid)), sort(toupper(words)))
}

# The checker must be able to fail: SWAY forced into a spot that breaks rule 4
# (place_word() does not check the rules) creates the letter pair "YE"
bad <- place_word(g, "sway", row = 13, col = 14, dir = "down")
show_grid(bad)
check_grid(g, c("careen", "remiss"))          # should be TRUE
check_grid(bad, c("careen", "remiss", "sway")) # should be FALSE

# Random stress test: grow 1,000 grids from random puzzles and levels, placing
# each answer at a randomly chosen legal spot, and check every grid
set.seed(2026)
n_trials    <- 1000
test_ids    <- sample(1:5000, n_trials)
test_levels <- sample(levels_game, n_trials, replace = TRUE)
test_puzzles <- lapply(test_ids, pick_clues)

# pick_clues() sets its own seed for each puzzle, so the seed is set again here
# to make the random spot choices below reproducible
set.seed(2026)
stress <- data.frame(puzzle_id = test_ids, level = test_levels,
                     placed = NA, valid = NA)
for (t in 1:n_trials) {
  words  <- sample(test_puzzles[[t]][[test_levels[t]]])
  grid   <- place_word(new_grid(), words[1], row = 15, col = 10, dir = "across")
  placed <- words[1]
  for (w in words[-1]) {
    spots <- find_spots(grid, w)
    if (nrow(spots) > 0) {
      s      <- spots[sample(nrow(spots), 1), ]
      grid   <- place_word(grid, w, s$row, s$col, s$dir)
      placed <- c(placed, w)
    }
  }
  stress$placed[t] <- length(placed)
  stress$valid[t]  <- check_grid(grid, placed)
}

# Every grid should pass the independent check
table(stress$valid)

# How many of the 8 words fit when spots are picked at random?
table(stress$placed)

# --- 5e. Building a full puzzle ------------------------------------------------
# Design choices:
#   - each attempt places the answers in a random order; each word goes to
#     the legal spot that keeps the grid most compact (shortest longer side,
#     then smallest area), with ties broken at random
#   - an attempt counts only if every answer is placed and the trimmed grid
#     fits within max_grid x max_grid
#   - n_attempts attempts per puzzle and level, and the smallest usable grid
#     is kept; if none of them is usable, attempts continue up to max_attempts
#   - compact spots, because random spots fit all 8 answers in only 62% of
#     the stress-test grids in 5d
n_attempts   <- 30
max_attempts <- 500

# One attempt: place the words in a random order, each at its most compact
# legal spot. Returns the working grid and where each word went.
build_attempt <- function(words) {
  words  <- sample(words)
  grid   <- place_word(new_grid(), words[1], row = 15, col = 10, dir = "across")
  placed <- data.frame(word = words[1], row = 15, col = 10, dir = "across")
  
  # Edges of the area used so far
  top    <- 15
  bottom <- 15
  left   <- 10
  right  <- 10 + nchar(words[1]) - 1
  
  for (w in words[-1]) {
    spots <- find_spots(grid, w)
    if (nrow(spots) == 0) next
    
    # Height and width of the used area if the word went in each spot
    n      <- nchar(w)
    end_r  <- spots$row + ifelse(spots$dir == "down", n - 1, 0)
    end_c  <- spots$col + ifelse(spots$dir == "across", n - 1, 0)
    height <- pmax(bottom, end_r) - pmin(top, spots$row) + 1
    width  <- pmax(right, end_c) - pmin(left, spots$col) + 1
    
    # Most compact spot: shortest longer side first, then smallest area;
    # ties are broken at random
    score <- pmax(height, width) * 1000 + height * width
    best  <- which(score == min(score))
    s     <- spots[best[sample(length(best), 1)], ]
    
    grid   <- place_word(grid, w, s$row, s$col, s$dir)
    placed <- rbind(placed, data.frame(word = w, row = s$row,
                                       col = s$col, dir = s$dir))
    top    <- min(top, s$row)
    left   <- min(left, s$col)
    bottom <- max(bottom, s$row + if (s$dir == "down") n - 1 else 0)
    right  <- max(right, s$col + if (s$dir == "across") n - 1 else 0)
  }
  list(grid = grid, placed = placed)
}

# Build one puzzle at one level. Returns the trimmed grid, where each word
# sits in it (with its clue), how many attempts were usable and how many
# were tried; NULL if no attempt worked.
build_puzzle <- function(puzzle_id, level, attempts = n_attempts) {
  clues <- pick_clues(puzzle_id)
  words <- clues[[level]]
  
  # pick_clues() sets the seed to the puzzle number; this second seed makes
  # each level's layout reproducible too (and different from the other levels)
  set.seed(puzzle_id * 3 + match(level, levels_game))
  
  best   <- NULL
  usable <- 0
  tried  <- 0
  while (tried < max_attempts && (tried < attempts || usable == 0)) {
    tried   <- tried + 1
    attempt <- build_attempt(words)
    if (nrow(attempt$placed) < length(words)) next
    trimmed <- trim_grid(attempt$grid)
    if (nrow(trimmed) > max_grid || ncol(trimmed) > max_grid) next
    usable <- usable + 1
    if (is.null(best) || length(trimmed) < length(best$grid)) {
      # Shift word positions to match the trimmed grid
      used_rows   <- which(rowSums(attempt$grid != "") > 0)
      used_cols   <- which(colSums(attempt$grid != "") > 0)
      placed      <- attempt$placed
      placed$row  <- placed$row - min(used_rows) + 1
      placed$col  <- placed$col - min(used_cols) + 1
      placed$clue <- clues$clue[match(placed$word, words)]
      best <- list(grid = trimmed, placed = placed)
    }
  }
  if (!is.null(best)) {
    best$usable <- usable
    best$tried  <- tried
  }
  best
}

# Puzzle #1 at every level, each checked with the independent checker
for (lv in levels_game) {
  pz <- build_puzzle(1, lv)
  cat("\nPuzzle #1,", lv, "level:", nrow(pz$grid), "x", ncol(pz$grid),
      "| usable attempts:", pz$usable, "of", n_attempts,
      "| valid:", check_grid(pz$grid, pz$placed$word), "\n")
  show_grid(pz$grid)
}
pz$placed

# How many attempts are needed? The same 50 random puzzles are built at every
# level with 30, 60 and 100 attempts. Each puzzle and level always starts from
# the same seed, so a larger limit repeats the smaller limit's attempts and
# then adds more. Results: 100 / 100 / 98% of Easy / Medium / Hard puzzles
# built at every limit, every grid valid, median grid 121 / 120 / 110 cells;
# 30 attempts were chosen as the fastest. Runs only if run_slow_checks is TRUE.
if (run_slow_checks) {
  set.seed(2026)
  sample_ids      <- sample(1:5000, 50)
  attempt_options <- c(30, 60, 100)
  
  builder_test <- data.frame()
  for (k in attempt_options) {
    for (id in sample_ids) {
      for (lv in levels_game) {
        start <- Sys.time()
        pz    <- build_puzzle(id, lv, attempts = k)
        secs  <- as.numeric(difftime(Sys.time(), start, units = "secs"))
        builder_test <- rbind(builder_test, data.frame(
          attempts  = k,
          puzzle_id = id,
          level     = lv,
          built     = !is.null(pz),
          valid     = if (is.null(pz)) NA else check_grid(pz$grid, pz$placed$word),
          cells     = if (is.null(pz)) NA else length(pz$grid),
          usable    = if (is.null(pz)) 0 else pz$usable,
          seconds   = secs
        ))
      }
    }
  }
  
  # Share of puzzles built (%), by attempt limit and level
  print(round(tapply(builder_test$built,
                     list(builder_test$attempts, builder_test$level), mean) * 100, 1))
  
  # Every built grid should pass the independent check
  print(table(builder_test$valid, useNA = "ifany"))
  
  # Median grid size (cells) and median seconds per puzzle, by attempt limit
  print(aggregate(cbind(cells, seconds) ~ attempts, data = builder_test, FUN = median))
}

# --- 5f. Clue numbers ----------------------------------------------------------
# Crossword numbering: every cell where a word starts gets a number, counting
# left to right, top to bottom. An across and a down word that start in the
# same cell share its number.
number_words <- function(placed) {
  starts <- unique(placed[, c("row", "col")])
  starts <- starts[order(starts$row, starts$col), ]
  starts$number <- 1:nrow(starts)
  placed <- merge(placed, starts, by = c("row", "col"))
  placed <- placed[order(placed$dir, placed$number), ]
  rownames(placed) <- NULL
  placed
}

# Does every word sit exactly where its row, col and dir say? Reads the
# letters out of the grid at each stated position and compares.
check_positions <- function(pz) {
  all(mapply(function(word, row, col, dir) {
    n     <- nchar(word)
    rows  <- if (dir == "down")   row:(row + n - 1) else rep(row, n)
    cols  <- if (dir == "across") col:(col + n - 1) else rep(col, n)
    if (max(rows) > nrow(pz$grid) || max(cols) > ncol(pz$grid)) return(FALSE)
    paste(pz$grid[cbind(rows, cols)], collapse = "") == toupper(word)
  }, pz$placed$word, pz$placed$row, pz$placed$col, pz$placed$dir))
}

# Numbering of the Hard grid of Puzzle #1
pz <- build_puzzle(1, "hard")
number_words(pz$placed)[, c("number", "dir", "word", "row", "col")]
check_positions(pz)

# Check positions on 100 random puzzles and levels
set.seed(2026)
pos_ids    <- sample(1:5000, 100)
pos_levels <- sample(levels_game, 100, replace = TRUE)
pos_ok <- mapply(function(id, lv) {
  p <- build_puzzle(id, lv)
  if (is.null(p)) NA else check_positions(p)
}, pos_ids, pos_levels)
table(pos_ok, useNA = "ifany")

# --- 5g. Building every puzzle ahead of time -----------------------------------
# Design choices:
#   - n_puzzles complete puzzles (all three levels) are built once and saved;
#     the game only loads them, so players never wait for a grid
#   - puzzle numbers are tried in order (1, 2, 3, ...); a number that cannot
#     be built at every level is skipped and recorded
# The saved file is reused on later runs; delete data/puzzles.rds to rebuild
# it whenever the word bank changes.
n_puzzles   <- 500
puzzle_file <- file.path(data_dir, "puzzles.rds")

# Build one puzzle number at all three levels; NULL if any level fails
build_all_levels <- function(puzzle_id) {
  clues <- pick_clues(puzzle_id)
  built <- list()
  for (lv in levels_game) {
    pz <- build_puzzle(puzzle_id, lv)
    if (is.null(pz)) return(NULL)
    built[[lv]] <- list(grid      = pz$grid,
                        words     = number_words(pz$placed),
                        mean_zipf = mean(clues[[paste0(lv, "_zipf")]]))
  }
  list(puzzle_id = puzzle_id,
       clues     = clues[, c("seed", "clue", "easy", "medium", "hard")],
       levels    = built)
}

if (file.exists(puzzle_file)) {
  puzzles <- readRDS(puzzle_file)
  cat("Loaded", length(puzzles), "prebuilt puzzles\n")
} else {
  puzzles <- list()
  skipped <- integer(0)
  id      <- 0
  start   <- Sys.time()
  while (length(puzzles) < n_puzzles) {
    id <- id + 1
    p  <- build_all_levels(id)
    if (is.null(p)) {
      skipped <- c(skipped, id)
      next
    }
    puzzles[[length(puzzles) + 1]] <- p
    if (length(puzzles) %% 50 == 0) cat("Built", length(puzzles), "puzzles\n")
  }
  attr(puzzles, "skipped") <- skipped
  saveRDS(puzzles, puzzle_file)
  cat("Built", length(puzzles), "puzzles in",
      round(as.numeric(difftime(Sys.time(), start, units = "mins")), 1), "minutes\n")
}

# --- Check the result ------------------------------------------------------------
skipped <- attr(puzzles, "skipped")
cat("Puzzle numbers tried:", length(puzzles) + length(skipped),
    "| skipped:", length(skipped), "\n")
skipped

# Every saved grid passes both independent checks
grids_ok <- sapply(puzzles, function(p) {
  all(sapply(p$levels, function(l) {
    check_grid(l$grid, l$words$word) &&
      check_positions(list(grid = l$grid, placed = l$words))
  }))
})
all(grids_ok)

# One row per puzzle and level: grid size and difficulty
puzzle_summary <- do.call(rbind, lapply(puzzles, function(p) {
  do.call(rbind, lapply(levels_game, function(lv) {
    l <- p$levels[[lv]]
    data.frame(puzzle_id = p$puzzle_id, level = lv,
               rows = nrow(l$grid), cols = ncol(l$grid),
               mean_zipf = l$mean_zipf)
  }))
}))
puzzle_summary$level <- factor(puzzle_summary$level, levels = levels_game)

# Grid size (longer side) by level, and difficulty by level
table(pmax(puzzle_summary$rows, puzzle_summary$cols), puzzle_summary$level)
tapply(puzzle_summary$mean_zipf, puzzle_summary$level, summary)

# Does skipping change the puzzles? Compare the Hard answers of skipped and
# kept puzzle numbers (average length and average Zipf)
if (length(skipped) > 0) {
  hard_profile <- function(id) {
    cl <- pick_clues(id)
    c(length = mean(nchar(cl$hard)), zipf = mean(cl$hard_zipf))
  }
  kept_ids <- sapply(puzzles, function(p) p$puzzle_id)
  rbind(kept    = rowMeans(sapply(kept_ids, hard_profile)),
        skipped = rowMeans(sapply(skipped, hard_profile)))
}

# =============================================================================
# 6. The game (Shiny app)
# =============================================================================
# The player picks a level and gets a random prebuilt puzzle, fills in the
# grid from the clues, and can check answers or ask for help. Once the puzzle
# is solved, a panel shows each answer's meaning, example and origin.

# --- 6a. Helpers ---------------------------------------------------------------

# Difficulty score from 1 (easiest) to 10 (hardest), based on the average Zipf
# frequency of a puzzle's answers. The scale runs from the most common to the
# rarest average across all puzzles and levels, so a score means the same
# thing at every level.
all_zipf   <- unlist(lapply(puzzles, function(p) {
  sapply(p$levels, function(l) l$mean_zipf)
}))
zipf_range <- range(all_zipf)

difficulty_score <- function(mean_zipf) {
  round(1 + 9 * (zipf_range[2] - mean_zipf) / (zipf_range[2] - zipf_range[1]))
}

# Some clues come from the dictionary in lower case; start each with a capital
sentence_case <- function(text) {
  paste0(toupper(substr(text, 1, 1)), substring(text, 2))
}

# Long-text limit for the learn panel: cut text after max_chars characters,
# at the end of a word, and add "...". In the Merriam-Webster details, 90% of
# meanings are under 200 characters and most etymologies under 250.
shorten <- function(text, max_chars) {
  if (is.na(text) || nchar(text) <= max_chars) return(text)
  cut <- substr(text, 1, max_chars)
  cut <- sub("\\s+\\S*$", "", cut)        # drop the last, partial word
  paste0(sub("[,;:]$", "", cut), "...")   # and any comma or colon before "..."
}

# Dictionary meanings: the first n of Merriam-Webster's short definitions
first_meanings <- function(text, n = 2) {
  if (is.na(text)) return(NA)
  paste(head(strsplit(text, "; ", fixed = TRUE)[[1]], n), collapse = "; ")
}

# Origin: only the first part (up to the first semicolon), which names the
# word's source; later parts trace older roots. Words repeated right after
# themselves are removed: Merriam-Webster links a word to a related entry,
# and the link text was kept when cleaning ("to lose lose", "con- con-").
# A single word ("crank") is only a pointer to another entry, so it is dropped.
short_origin <- function(text, max_chars = 160) {
  if (is.na(text) || !grepl(" ", trimws(text))) return(NA)
  first <- strsplit(text, "; ", fixed = TRUE)[[1]][1]
  words <- strsplit(first, " ", fixed = TRUE)[[1]]
  bare  <- gsub("[[:punct:]]", "", words)
  keep  <- c(TRUE, bare[-1] != bare[-length(bare)] | bare[-1] == "")
  shorten(paste(words[keep], collapse = " "), max_chars)
}

# --- 6b. User interface --------------------------------------------------------

# Look and feel: colours and fonts follow the author's portfolio site
# (slate header and navigation bar, light grey page, Abril Fatface headings,
# Lato text, pill-shaped buttons). Letter cells stay white, and green and red
# are kept for checking answers.
app_style <- tags$style(HTML("
  body { background: #f2f4f6; font-family: 'Lato', sans-serif; color: #2c3640; }
  h1, h2, h3, .xw-title { font-family: 'Abril Fatface', serif; font-weight: 400;
                          letter-spacing: 0.04em; }
  h4 { color: #4a5866; font-weight: 700; }

  /* Navigation bar */
  .navbar-default { background: #2c3640; border: none; border-radius: 0;
                    box-shadow: 0 2px 6px rgba(0, 0, 0, 0.15); }
  .navbar-default .navbar-brand { color: #ffffff; font-family: 'Abril Fatface', serif;
                                  letter-spacing: 0.04em; }
  .navbar-default .navbar-nav > li > a { color: #dce5ee; }
  .navbar-default .navbar-nav > .active > a,
  .navbar-default .navbar-nav > .active > a:hover,
  .navbar-default .navbar-nav > li > a:hover { background: #445264; color: #ffffff; }

  /* Cards: sidebar, welcome sections, learn panel */
  .well, .xw-card { background: #ffffff; border: 1px solid #dde4eb; border-radius: 10px;
                    box-shadow: 0 1px 3px rgba(44, 54, 64, 0.06); }
  .xw-card { padding: 18px 22px; margin-bottom: 20px; }

  /* Buttons: pills with a powder-blue border, slate on hover */
  .btn-default { border: 1.5px solid #7d93a8; border-radius: 999px; background: #ffffff;
                 color: #3d6a96; font-weight: 700; }
  .btn-default:focus { background: #ffffff; color: #3d6a96; outline: none; }
  .btn-default:hover, .btn-default:active, .btn-default:active:focus {
    background: #4a5866; border-color: #4a5866; color: #ffffff; }

  /* Welcome page */
  .xw-hero { background-image: linear-gradient(120deg, #4a5866, #7d93a8); color: #ffffff;
             border-radius: 10px; padding: 40px 36px; margin: 10px 0 24px 0; }
  .xw-hero h1 { font-size: 46px; margin: 0 0 8px 0; }
  .xw-hero p { font-size: 20px; margin-bottom: 22px; }
  .xw-hero .btn-default { font-size: 17px; padding: 8px 22px; }
  .xw-card ol, .xw-card ul { padding-left: 20px; }
  .xw-card li { margin-bottom: 4px; }
  .xw-footer { color: #7d8a97; font-size: 13px; text-align: center; margin: 10px 0 30px 0; }
  .xw-footer a { color: #3d6a96; }

  /* Grid: letter cells are white squares with a thin border; cells without
     a letter stay empty, as in a criss-cross puzzle */
  .xw-grid { border-collapse: collapse; margin: 10px auto 20px auto; }
  .xw-grid td { width: 34px; height: 34px; padding: 0; }
  .xw-cell { position: relative; border: 1px solid #445264; background: #fff; }
  .xw-num { position: absolute; top: 1px; left: 3px; font-size: 10px;
            line-height: 1; color: #445264; pointer-events: none; }
  .xw-cell input { width: 100%; height: 100%; border: none; padding: 0; outline: none;
                   text-align: center; font-size: 18px; font-weight: bold; color: #2c3640;
                   text-transform: uppercase; background: transparent; }
  .xw-cell.xw-active { background: #dce5ee; }
  .xw-cell input:focus { box-shadow: inset 0 0 0 2px #3d6a96; }
  .xw-clue { cursor: pointer; padding: 2px 6px; border-radius: 4px; }
  .xw-clue.xw-active { background: #dce5ee; }
  .xw-cell.xw-right { background: #c9ecc9; }
  .xw-cell.xw-wrong { background: #f6c6c6; }
  .xw-clue.xw-done { color: #9a9a9a; text-decoration: line-through; }
  .xw-solved { color: #1a7f37; font-weight: bold; font-size: 18px; }
  .xw-timer-row { margin: 0 0 6px 0; }
  .xw-timer { color: #4a5866; font-weight: 700; }

  /* Pause / play symbol next to the timer, drawn with CSS (two grey bars,
     or a grey triangle while paused) so it looks the same on every computer */
  .xw-pause { display: inline-block; position: relative; width: 14px; height: 16px;
              margin-left: 12px; vertical-align: -2px; cursor: pointer; }
  .xw-pause::before { content: ''; position: absolute; left: 1px; top: 0; width: 4px;
                      height: 16px; background: #8a96a3; box-shadow: 7px 0 0 #8a96a3; }
  body.xw-is-paused .xw-pause::before { left: 2px; width: 0; height: 0; background: none;
    box-shadow: none; border-style: solid; border-width: 8px 0 8px 13px;
    border-color: transparent transparent transparent #8a96a3; }

  /* Level picker: a drop-down in the same pill style as the buttons */
  .xw-level select { width: 100%; border: 1.5px solid #7d93a8; border-radius: 999px;
    background: #ffffff; color: #3d6a96; font-weight: 700; padding: 6px 14px;
    text-align: center; text-align-last: center; cursor: pointer; }

  /* Paused: the grid and clues are blurred and cannot be used */
  body.xw-is-paused .xw-grid, body.xw-is-paused #clue_list {
    filter: blur(6px); pointer-events: none; user-select: none; }
  .xw-cell input.xw-revealed { color: #3d6a96; }
  .xw-hint { color: #3d6a96; }
  .xw-bank { font-weight: bold; letter-spacing: 1px; margin: 2px 0; color: #445264; }

  /* Learn panel */
  .xw-learn { margin: 10px 0 30px 0; }
  .xw-learn-word { margin-top: 12px; padding-top: 10px; border-top: 1px solid #e3e8ee; }
  .xw-learn-word p { margin: 2px 0; }
  .xw-credit { font-size: 12px; color: #7d8a97; margin-top: 12px; }
"))

# Moving around the grid while typing, checking colours and revealed words.
# This JavaScript runs in the browser (see the comments inside).
grid_script <- tags$script(HTML('
    // Moving around the grid while typing. Shiny cannot move the cursor between
    // boxes from R, so this small JavaScript runs in the browser.
    //   - typing a letter moves to the next box of the current word
    //   - Backspace clears a box and moves back; arrow keys move between boxes
    //   - Enter skips to the next box; clicking a box again switches
    //     between across and down
    //   - clicking a clue jumps to the start of its word
    // The current word and its clue are highlighted.
    var xwDir = "across";

    // The box at row r, column c (null if there is none)
    function xwCell(r, c) {
      var boxes = document.querySelectorAll(".xw-grid input");
      for (var i = 0; i < boxes.length; i++) {
        if (boxes[i].dataset.r == r && boxes[i].dataset.c == c) return boxes[i];
      }
      return null;
    }

    // The boxes of the word through a box in a direction
    function xwWord(box, dir) {
      var dr = dir === "down" ? 1 : 0, dc = dir === "across" ? 1 : 0;
      var r = +box.dataset.r, c = +box.dataset.c;
      while (xwCell(r - dr, c - dc)) { r -= dr; c -= dc; }
      var word = [], b;
      while ((b = xwCell(r, c))) { word.push(b); r += dr; c += dc; }
      return word;
    }

    function xwHighlight(box) {
      // Use the other direction if there is no word this way
      if (xwWord(box, xwDir).length < 2) xwDir = xwDir === "across" ? "down" : "across";
      document.querySelectorAll(".xw-active").forEach(function (e) {
        e.classList.remove("xw-active");
      });
      var word = xwWord(box, xwDir);
      word.forEach(function (b) { b.parentElement.classList.add("xw-active"); });
      document.querySelectorAll(".xw-clue").forEach(function (clue) {
        if (clue.dataset.r == word[0].dataset.r && clue.dataset.c == word[0].dataset.c &&
            clue.dataset.dir == xwDir) clue.classList.add("xw-active");
      });
      // Tell Shiny which word is selected, for the Check word button
      Shiny.setInputValue("xw_word", { id: word[0].id, dir: xwDir });
    }

    // Grey out and cross off a clue once all of its boxes are filled
    // (right or wrong), as in the New York Times crossword
    function xwUpdateClues() {
      document.querySelectorAll(".xw-clue").forEach(function (clue) {
        var start = xwCell(clue.dataset.r, clue.dataset.c);
        if (!start) return;
        var full = xwWord(start, clue.dataset.dir).every(function (b) {
          return b.value !== "";
        });
        clue.classList.toggle("xw-done", full);
      });
    }

    function xwMove(box, step) {
      var dr = xwDir === "down" ? step : 0, dc = xwDir === "across" ? step : 0;
      var next = xwCell(+box.dataset.r + dr, +box.dataset.c + dc);
      if (next) { next.focus(); next.select(); }
      return next;
    }

    // After typing a letter: jump to the next EMPTY box of the word, skipping
    // letters already filled in (e.g. from a crossing word). If the rest of
    // the word is full, just move one box. Filled boxes can still be clicked
    // and typed over.
    // Players who type the whole word anyway are also handled: the skipped
    // letters are remembered, and typing the same letter next is treated as
    // retyping it, so the rest of the word does not shift by one box.
    var xwSkipped = [];

    function xwAdvance(box) {
      var word = xwWord(box, xwDir);
      var here = word.indexOf(box);
      for (var i = here + 1; i < word.length; i++) {
        if (word[i].value === "") {
          word[i].focus();
          word[i].select();
          xwSkipped = word.slice(here + 1, i);
          return;
        }
      }
      xwMove(box, 1);
    }

    // Tell Shiny a box changed when JavaScript (not typing) changed it.
    // A changed box loses its green or red check colour.
    function xwSet(box, value) {
      box.value = value;
      $(box).trigger("change");
      box.parentElement.classList.remove("xw-right", "xw-wrong");
      xwUpdateClues();
    }

    // Colour checked boxes sent from R: green if right, red if wrong
    Shiny.addCustomMessageHandler("xw_marks", function (m) {
      for (var i = 0; i < m.r.length; i++) {
        var box = xwCell(m.r[i], m.c[i]);
        if (!box) continue;
        box.parentElement.classList.remove("xw-right", "xw-wrong");
        box.parentElement.classList.add(m.right[i] ? "xw-right" : "xw-wrong");
      }
    });

    document.addEventListener("focusin", function (e) {
      if (e.target.matches(".xw-grid input")) xwHighlight(e.target);
    });

    document.addEventListener("mousedown", function (e) {
      xwSkipped = [];
      if (e.target.matches(".xw-grid input") && e.target === document.activeElement) {
        xwDir = xwDir === "across" ? "down" : "across";
        xwHighlight(e.target);
      }
      var clue = e.target.closest(".xw-clue");
      if (clue) {
        e.preventDefault();
        xwDir = clue.dataset.dir;
        var start = xwCell(clue.dataset.r, clue.dataset.c);
        if (start) { start.focus(); start.select(); xwHighlight(start); }
      }
    });

    // When the clue list is redrawn (e.g. first-letter hints turned on),
    // restore the crossed-off clues and the highlighted clue
    $(document).on("shiny:value", function (e) {
      if (e.name !== "clue_list") return;
      setTimeout(function () {
        xwUpdateClues();
        if (document.activeElement.matches(".xw-grid input")) {
          xwHighlight(document.activeElement);
        }
      }, 0);
    });
    
    // Pause: blur the grid and clues (sent from R)
    Shiny.addCustomMessageHandler("xw_pause", function (paused) {
      document.body.classList.toggle("xw-is-paused", paused);
    });

    // Fill in a revealed word sent from R; revealed letters are shown in blue
    Shiny.addCustomMessageHandler("xw_fill", function (m) {
      for (var i = 0; i < m.r.length; i++) {
        var box = xwCell(m.r[i], m.c[i]);
        if (!box) continue;
        xwSet(box, m.letter[i]);
        box.classList.add("xw-revealed");
      }
    });

    document.addEventListener("input", function (e) {
      var box = e.target;
      if (!box.matches(".xw-grid input")) return;
      box.classList.remove("xw-revealed");
      // Keep only the last letter typed, in capitals
      var letter = box.value.replace(/[^A-Za-z]/g, "").slice(-1).toUpperCase();
      xwSet(box, letter);
      if (letter !== "") xwAdvance(box);
    });

    document.addEventListener("keydown", function (e) {
      var box = e.target;
      if (!box.matches(".xw-grid input")) return;
      // Retyping a skipped letter: accept it without moving
      if (/^[a-zA-Z]$/.test(e.key) && xwSkipped.length > 0 &&
          e.key.toUpperCase() === xwSkipped[0].value) {
        e.preventDefault();
        xwSkipped.shift();
        return;
      }
      xwSkipped = [];
      var arrows = { ArrowRight: ["across", 1], ArrowLeft: ["across", -1],
                     ArrowDown: ["down", 1], ArrowUp: ["down", -1] };
      if (arrows[e.key]) {
        e.preventDefault();
        xwDir = arrows[e.key][0];
        if (!xwMove(box, arrows[e.key][1])) xwHighlight(box);
      } else if (e.key === "Backspace" && box.value === "") {
        e.preventDefault();
        var prev = xwMove(box, -1);
        if (prev) xwSet(prev, "");
      } else if (e.key === "Enter") {
        e.preventDefault();
        xwMove(box, 1);
      }
    });
'))

# Welcome tab: what the game is and how it works, like a project README
welcome_page <- fluidRow(column(
  10, offset = 1,
  tags$div(
    class = "xw-hero",
    tags$h1("Vocabulary Crossword"),
    tags$p("Build your vocabulary one crossword at a time."),
    actionButton("start", "Start playing")
  ),
  fluidRow(
    column(6, tags$div(
      class = "xw-card",
      tags$h4("How to play"),
      tags$ol(
        tags$li("Pick a level: Easy, Medium or Hard. You get a random puzzle."),
        tags$li("Click a clue or a box and type. The cursor moves along the word and skips letters you already have."),
        tags$li("Click a box twice to switch between across and down. Arrow keys and Backspace work too."),
        tags$li("A clue is crossed off once its word is filled in."),
        tags$li("Fill every box correctly to solve the puzzle.")
      )
    )),
    column(6, tags$div(
      class = "xw-card",
      tags$h4("Levels and difficulty"),
      tags$p("Every clue has several answers that mean the same thing. Easy uses the most ",
             "common word, Medium a less common one, and Hard the rarest, so the same ",
             "clues get harder at each level."),
      tags$p("The difficulty score from 1 to 10 shows how rare a puzzle's answers are, ",
             "on one scale across all levels.")
    ))
  ),
  fluidRow(
    column(6, tags$div(
      class = "xw-card",
      tags$h4("Help when you need it"),
      tags$ul(
        tags$li(tags$strong("Check word / Check puzzle:"), " right letters turn green, wrong ones red."),
        tags$li(tags$strong("Word bank:"), " the puzzle's answers in alphabetical order."),
        tags$li(tags$strong("First letters:"), " each clue shows its answer's first letter."),
        tags$li(tags$strong("Reveal word:"), " fills in the selected word in blue."),
        tags$li(tags$strong("Clear grid:"), " start the same puzzle again.")
      )
    )),
    column(6, tags$div(
      class = "xw-card",
      tags$h4("Learn the words"),
      tags$p("Once a puzzle is solved, a panel shows every answer's meaning in the ",
             "puzzle, its dictionary meanings, an example, where the word comes from ",
             "and when it was first used.")
    ))
  ),
  tags$div(
    class = "xw-card",
    tags$h4("Where the words come from"),
    tags$p(paste0("All ", length(puzzles), " puzzles are built in R from a word bank of ",
                  nrow(word_bank), " clues. Synonym groups come from WordNet and clues ",
                  "from Wiktionary definitions, both through the Datamuse API; word ",
                  "frequencies (which set the levels) come from Google Books; and the word ",
                  "details come from Merriam-Webster's Collegiate Dictionary API."))
  ),
  tags$p(class = "xw-footer",
         "Built in R by Boemo Seboni | DSS 665 Final Project, Saint Joseph's University | ",
         tags$a(href = "https://boemokseboni.github.io", target = "_blank", "boemokseboni.github.io"))
))

# Play tab: the game itself
play_page <- sidebarLayout(
  sidebarPanel(
    width = 2,
    tags$div(class = "xw-level",
             selectInput("level", "Level", choices = levels_game, selectize = FALSE)),
    actionButton("new_puzzle", "New puzzle", width = "100%"),
    tags$hr(),
    actionButton("check_word",   "Check word",   width = "100%"),
    tags$br(), tags$br(),
    actionButton("check_puzzle", "Check puzzle", width = "100%"),
    tags$br(), tags$br(),
    actionButton("clear_grid",   "Clear grid",   width = "100%"),
    tags$hr(),
    tags$strong("Help"),
    checkboxInput("show_bank",  "Show word bank",     value = FALSE),
    checkboxInput("show_first", "Show first letters", value = FALSE),
    actionButton("reveal_word", "Reveal word", width = "100%"),
    uiOutput("word_bank")
  ),
  mainPanel(
    width = 10,
    uiOutput("puzzle_info"),
    # Timer with a pause / play symbol next to it
    tags$div(class = "xw-timer-row",
             uiOutput("timer", inline = TRUE),
             actionLink("pause", "", class = "xw-pause", title = "Pause or resume")),
    uiOutput("status"),
    fluidRow(
      column(7, uiOutput("grid")),
      column(5, uiOutput("clue_list"))
    ),
    uiOutput("learn_panel")
  )
)

# The app: a navigation bar with the Welcome and Play tabs
ui <- navbarPage(
  title  = "Vocabulary Crossword",
  id     = "tabs",
  header = tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Abril+Fatface&family=Lato:wght@400;700&display=swap"),
    app_style,
    grid_script
  ),
  tabPanel("Welcome", welcome_page),
  tabPanel("Play",    play_page)
)

# --- 6c. Server: game logic ----------------------------------------------------

server <- function(input, output, session) {
  
  # The puzzle being played (its position in the list of prebuilt puzzles).
  # No seed is set here on purpose: each new game should be a different
  # puzzle. Every puzzle itself is fixed and reproducible from its number.
  current <- reactiveVal(sample(length(puzzles), 1))
  
  # Game counter: gives each game's grid cells new input ids, so letters
  # typed in an earlier game never carry over into the next one
  game <- reactiveVal(1)
  
  # "Start playing" on the Welcome tab opens the Play tab
  observeEvent(input$start, {
    updateNavbarPage(session, "tabs", selected = "Play")
  })
  
  # Progress line, updated when the player checks the puzzle
  progress <- reactiveVal("")
  
  # A new random puzzle when the player changes level or asks for one
  observeEvent(list(input$level, input$new_puzzle), {
    current(sample(length(puzzles), 1))
    game(game() + 1)
    progress("")
  }, ignoreInit = TRUE)
  
  # The current puzzle at the chosen level
  level_data <- reactive({
    puzzles[[current()]]$levels[[input$level]]
  })
  
  output$puzzle_info <- renderUI({
    tags$p(
      tags$strong(paste0("Puzzle #", puzzles[[current()]]$puzzle_id)),
      paste0(" | Difficulty: ", difficulty_score(level_data()$mean_zipf), " / 10")
    )
  })
  
  # Clues listed under Across and Down, with each answer's length
  output$clue_list <- renderUI({
    words <- level_data()$words
    clue_lines <- function(dir) {
      d <- words[words$dir == dir, ]
      lapply(1:nrow(d), function(i) {
        tags$p(class = "xw-clue",
               `data-r` = d$row[i], `data-c` = d$col[i], `data-dir` = dir,
               tags$strong(d$number[i]), " ", sentence_case(d$clue[i]),
               paste0(" (", nchar(d$word[i]), ")"),
               # Help: the first letter of the answer
               if (isTRUE(input$show_first)) {
                 tags$span(class = "xw-hint",
                           paste0(" starts with ", toupper(substr(d$word[i], 1, 1))))
               })
      })
    }
    tagList(
      tags$h4("Across"), clue_lines("across"),
      tags$h4("Down"),   clue_lines("down")
    )
  })
  
  # The grid: one text box per letter cell, with clue numbers in the corner
  output$grid <- renderUI({
    grid  <- level_data()$grid
    words <- level_data()$words
    rows <- lapply(1:nrow(grid), function(r) {
      cells <- lapply(1:ncol(grid), function(c) {
        if (grid[r, c] == "") {
          return(tags$td())
        }
        number <- words$number[words$row == r & words$col == c][1]
        tags$td(
          class = "xw-cell",
          if (!is.na(number)) tags$span(class = "xw-num", number),
          tags$input(id = paste0("cell_", game(), "_", r, "_", c),
                     type = "text", autocomplete = "off",
                     `data-r` = r, `data-c` = c)
        )
      })
      tags$tr(cells)
    })
    tags$table(class = "xw-grid", rows)
  })
  
  # --- Checking answers ----------------------------------------------------------
  
  # Every letter cell of the grid: its answer and what the player has typed
  typed_cells <- reactive({
    grid  <- level_data()$grid
    cells <- which(grid != "", arr.ind = TRUE)
    typed <- mapply(function(r, c) {
      value <- input[[paste0("cell_", game(), "_", r, "_", c)]]
      if (is.null(value)) "" else toupper(value)
    }, cells[, 1], cells[, 2])
    data.frame(r = cells[, 1], c = cells[, 2],
               answer = grid[cells], typed = unname(typed))
  })
  
  # Which of those cells belong to a word, given its start, direction, length
  in_word <- function(cells, row, col, dir, n) {
    if (dir == "across") {
      cells$r == row & cells$c >= col & cells$c < col + n
    } else {
      cells$c == col & cells$r >= row & cells$r < row + n
    }
  }
  
  # Send the check colours for some cells to the grid (filled cells only)
  send_marks <- function(cells) {
    filled <- cells[cells$typed != "", ]
    session$sendCustomMessage("xw_marks", list(
      r     = as.list(filled$r),
      c     = as.list(filled$c),
      right = as.list(filled$typed == filled$answer)
    ))
  }
  
  # Check puzzle: colour every filled cell and count the correct words
  observeEvent(input$check_puzzle, {
    cells <- typed_cells()
    words <- level_data()$words
    send_marks(cells)
    correct <- sapply(1:nrow(words), function(i) {
      w <- in_word(cells, words$row[i], words$col[i], words$dir[i],
                   nchar(words$word[i]))
      all(cells$typed[w] == cells$answer[w])
    })
    progress(paste(sum(correct), "of", nrow(words), "words correct"))
  })
  
  # The word the player has selected in the grid (NULL if none). The grid
  # sends the id of the word's first box ("cell_<game>_<row>_<col>") and
  # its direction.
  selected_word <- reactive({
    if (is.null(input$xw_word)) return(NULL)
    parts <- strsplit(input$xw_word$id, "_")[[1]]
    if (as.numeric(parts[2]) != game()) return(NULL)   # a word from an old game
    words <- level_data()$words
    w <- words[words$row == as.numeric(parts[3]) &
                 words$col == as.numeric(parts[4]) &
                 words$dir == input$xw_word$dir, ]
    if (nrow(w) == 0) NULL else w
  })
  
  # Check word: colour only the selected word
  observeEvent(input$check_word, {
    w <- selected_word()
    if (is.null(w)) return()
    cells <- typed_cells()
    send_marks(cells[in_word(cells, w$row, w$col, w$dir, nchar(w$word)), ])
  })
  
  # Clear grid: the same puzzle with empty boxes
  observeEvent(input$clear_grid, {
    game(game() + 1)
    progress("")
  })
  
  # --- Help ----------------------------------------------------------------------
  
  # Reveal word: fill in the selected word
  observeEvent(input$reveal_word, {
    w <- selected_word()
    if (is.null(w)) return()
    cells <- typed_cells()
    cells <- cells[in_word(cells, w$row, w$col, w$dir, nchar(w$word)), ]
    session$sendCustomMessage("xw_fill", list(
      r      = as.list(cells$r),
      c      = as.list(cells$c),
      letter = as.list(cells$answer)
    ))
  })
  
  # Word bank: the answers at this level in alphabetical order, so the list
  # does not show which answer belongs to which clue
  output$word_bank <- renderUI({
    if (!isTRUE(input$show_bank)) return(NULL)
    bank <- sort(toupper(level_data()$words$word))
    tagList(tags$br(), tags$strong("Word bank"),
            lapply(bank, function(w) tags$p(class = "xw-bank", w)))
  })
  
  # The puzzle is solved when every box holds the right letter
  solved <- reactive({
    cells <- typed_cells()
    all(cells$typed == cells$answer)
  })
  
  # --- Timer ---------------------------------------------------------------------
  # Starts when a game is first shown on the Play tab (not while the player is
  # reading the Welcome tab) and stops when the puzzle is solved. A new
  # puzzle, a new level or Clear grid starts a new game, so the timer resets.
  # Pause stops the clock and blurs the grid; leaving the Play tab pauses too.
  elapsed     <- reactiveVal(0)      # seconds counted before the clock last started
  run_start   <- reactiveVal(NULL)   # when the clock last started (NULL = stopped)
  paused      <- reactiveVal(FALSE)
  solved_secs <- reactiveVal(NULL)
  timer_game  <- reactiveVal(0)      # the game the timer belongs to
  
  # Seconds on the clock right now
  clock_secs <- function() {
    running <- if (is.null(run_start())) 0 else
      as.integer(difftime(Sys.time(), run_start(), units = "secs"))
    elapsed() + running
  }
  
  set_paused <- function(value) {
    paused(value)
    session$sendCustomMessage("xw_pause", value)
  }
  
  pause_clock <- function() {
    elapsed(isolate(clock_secs()))
    run_start(NULL)
    set_paused(TRUE)
  }
  
  resume_clock <- function() {
    run_start(Sys.time())
    set_paused(FALSE)
  }
  
  # A new game shown on the Play tab: start the clock from zero
  observe({
    if (identical(input$tabs, "Play") && timer_game() != game()) {
      timer_game(game())
      elapsed(0)
      solved_secs(NULL)
      resume_clock()
    }
  })
  
  # Pause / Resume button (does nothing once the puzzle is solved)
  observeEvent(input$pause, {
    if (!is.null(solved_secs()) || timer_game() != game()) return()
    if (paused()) resume_clock() else pause_clock()
  })
  
  # Leaving the Play tab pauses a running clock
  observeEvent(input$tabs, {
    if (input$tabs != "Play" && !is.null(run_start()) && is.null(solved_secs())) {
      pause_clock()
    }
  })
  
  # Record the finishing time once, when the puzzle is first solved
  observe({
    if (solved() && is.null(isolate(solved_secs())) && isolate(timer_game()) == isolate(game())) {
      solved_secs(isolate(clock_secs()))
      run_start(NULL)
    }
  })
  
  # Seconds as minutes:seconds, e.g. 222 -> "3:42"
  format_time <- function(secs) {
    sprintf("%d:%02d", secs %/% 60, secs %% 60)
  }
  
  output$timer <- renderUI({
    if (timer_game() != game()) return(NULL)
    if (!is.null(solved_secs())) {
      return(tags$span(class = "xw-timer", paste("Time:", format_time(solved_secs()))))
    }
    if (paused()) {
      return(tags$span(class = "xw-timer",
                       paste("Time:", format_time(clock_secs()), "(paused)")))
    }
    invalidateLater(1000)    # update every second while the clock runs
    tags$span(class = "xw-timer", paste("Time:", format_time(clock_secs())))
  })
  
  # Learn the words: once the puzzle is solved, each answer's meaning in this
  # puzzle (its clue) and its Merriam-Webster details, in clue order.
  # Missing details are simply left out.
  output$learn_panel <- renderUI({
    if (!solved()) return(NULL)
    if (is.null(mw_details)) {
      return(tags$div(class = "xw-learn",
                      "Merriam-Webster details are not available on this computer."))
    }
    words     <- level_data()$words
    words$pos <- unname(pos_names[word_bank$pos[match(words$clue, word_bank$clue)]])
    entries <- lapply(1:nrow(words), function(i) {
      # Details for this word in this puzzle's part of speech (a row of NAs
      # if Merriam-Webster has none)
      d <- mw_details[mw_details$word == words$word[i] &
                        mw_details$wanted_pos == words$pos[i], ][1, ]
      # "see chief" points to another entry instead of giving an origin
      if (!is.na(d$etymology) && grepl("^see ", d$etymology)) d$etymology <- NA
      tags$div(
        class = "xw-learn-word",
        tags$p(tags$strong(toupper(words$word[i])),
               if (!is.na(d$part_of_speech)) tags$em(paste0(" (", d$part_of_speech, ")")),
               paste0("  - ", words$number[i], " ", sentence_case(words$dir[i]))),
        tags$p(tags$strong("In this puzzle: "), sentence_case(words$clue[i])),
        if (!is.na(d$meanings))  tags$p(tags$strong("Dictionary meanings: "),
                                        shorten(first_meanings(d$meanings), 200)),
        if (!is.na(d$example))   tags$p(tags$strong("Example: "), tags$em(d$example)),
        if (!is.na(d$etymology)) tags$p(tags$strong("Origin: "), short_origin(d$etymology)),
        if (!is.na(d$first_use)) tags$p(tags$strong("First known use: "), d$first_use)
      )
    })
    tags$div(
      class = "xw-card xw-learn",
      tags$h4("Learn the words in this puzzle"),
      entries,
      tags$p(class = "xw-credit",
             "Word details from Merriam-Webster's Collegiate Dictionary (dictionaryapi.com).")
    )
  })
  
  output$status <- renderUI({
    if (solved()) {
      message <- "Solved! Well done."
      if (!is.null(solved_secs())) {
        message <- paste0("Solved in ", format_time(solved_secs()), "! Well done.")
      }
      tags$p(class = "xw-solved", message)
    } else if (progress() != "") {
      tags$p(progress())
    }
    
  })
}

shinyApp(ui = ui, server = server)
