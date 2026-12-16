# =============================================================================
# Vocabulary Crossword, Part 3: Puzzle Builder
# -----------------------------------------------------------------------------
# Author:  Boemo Seboni
# Course:  DSS 665 - R Statistical Programming, Saint Joseph's University
# Date:    December 2026
#
# Description:
#   Turns the word bank into playable criss-cross puzzles. Each numbered
#   puzzle ("Puzzle #17") always has the same 8 clues; the Easy, Medium and
#   Hard versions use the same clues with different answers, so each level
#   gets its own grid. Uses base R only.
#
# Input:   data/word_bank.csv (created by 01_data_collection.R)
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

# Working directory: the project folder (the one that contains Code/ and data/)
setwd("C:/Users/boemo/OneDrive/Desktop/School Documents/DSS 665 - R Statistical Programming/Final Project")

bank_file <- file.path("data", "word_bank.csv")
if (!file.exists(bank_file)) {
  stop("Word bank not found. Run 01_data_collection.R first.")
}
word_bank <- read.csv(bank_file)

# Each clue's full list of answers (all tiers), used to prevent repeats
word_bank$answer_set <- strsplit(word_bank$all_answers, ", ")

# Key words of each clue: words of 4+ letters, minus filler words, cut to
# their first five letters so related forms match ("worry", "worried").
# Same method as Section 2b of 01_data_collection.R.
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

word_bank$clue_keys <- lapply(word_bank$clue, key_words)

# =============================================================================
# 5. Puzzle builder
# =============================================================================

# --- 5a. Choosing the clues for a puzzle --------------------------------------
# Design choice: 8 clues per puzzle
clues_per_puzzle <- 8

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

# Try it: Puzzle #1
p1 <- pick_clues(1)
p1[, c("clue", "easy", "medium", "hard")]

# The same puzzle number always gives the same clues
identical(pick_clues(1), p1)

# A different number gives different clues
pick_clues(2)[, c("clue", "easy", "medium", "hard")]

# Check the rule on 500 puzzles: no word appears twice within any puzzle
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
levels_game <- c("easy", "medium", "hard")

puzzle_zipf <- function(puzzle, level) {
  mean(puzzle[[paste0(level, "_zipf")]])
}

puzzle_zipf(p1, "easy")
puzzle_zipf(p1, "medium")
puzzle_zipf(p1, "hard")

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

# --- 5c. Building the crossword grid -------------------------------------------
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

# Try it: two Hard answers from Puzzle #1, placed by hand so they cross.
# "careen" goes across; "remiss" goes down through its R.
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

# Test on the grid from piece 1 (CAREEN across, REMISS down)
can_place(g, "creep", row = 15, col = 13, dir = "down")    # legal: crosses the C
can_place(g, "shake", row = 19, col = 15, dir = "across")  # legal: crosses an S
can_place(g, "sway",  row = 13, col = 14, dir = "down")    # breaks rule 4
can_place(g, "dire",  row = 15, col = 19, dir = "across")  # breaks rule 3
can_place(g, "careen", row = 15, col = 28, dir = "across") # breaks rule 1
can_place(g, "fear",     row = 15, col = 14, dir = "down")   # breaks rule 2: F would replace CAREEN's A
can_place(g, "scareens", row = 15, col = 12, dir = "across") # breaks rule 5: lies on top of CAREEN

# --- Piece 3 ---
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

# Run it on every other Hard answer of Puzzle #1, without choosing cases:
# how many legal spots does each word have on the CAREEN / REMISS grid?
others <- setdiff(p1$hard, c("careen", "remiss"))
sapply(others, function(w) nrow(find_spots(g, w)))

# All the spots for the first of those words
find_spots(g, others[1])

# --- Independent check of a finished grid --------------------------------------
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

# The checker must be able to fail: force SWAY into a spot that breaks rule 4
# (place_word() does not check the rules), which creates the letter pair "YE"
bad <- place_word(g, "sway", row = 13, col = 14, dir = "down")
show_grid(bad)
check_grid(g, c("careen", "remiss"))          # should be TRUE
check_grid(bad, c("careen", "remiss", "sway")) # should be FALSE

# --- Random stress test --------------------------------------------------------
# Grow 1,000 grids from random puzzles and levels, placing each answer at a
# RANDOMLY chosen legal spot, then check every grid with check_grid().
# No case is chosen by hand.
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

# --- Building a full puzzle ----------------------------------------------------
# Design choices:
#   - each attempt places the answers in a random order; each word goes to
#     the legal spot that keeps the grid most compact (shortest longer side,
#     then smallest area), with ties broken at random
#   - an attempt counts only if every answer is placed and the trimmed grid
#     fits within max_grid x max_grid
#   - n_attempts attempts per puzzle and level, and the smallest usable grid
#     is kept; if none of them is usable, attempts continue up to max_attempts
#   - in testing, random spots alone built only 52-68% of Hard puzzles even
#     with 100 attempts; compact spots built 98% with 30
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

# Try it: Puzzle #1 at every level, each checked with the independent checker
for (lv in levels_game) {
  pz <- build_puzzle(1, lv)
  cat("\nPuzzle #1,", lv, "level:", nrow(pz$grid), "x", ncol(pz$grid),
      "| usable attempts:", pz$usable, "of", n_attempts,
      "| valid:", check_grid(pz$grid, pz$placed$word), "\n")
  show_grid(pz$grid)
}
pz$placed

# --- Testing the builder: how many attempts are needed? ------------------------
# Build the same random sample of puzzles at every level with different
# attempt limits, recording whether each built, its size and the time taken.
# Each puzzle and level always starts from the same seed, so a larger limit
# repeats the smaller limit's attempts and then adds more.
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
round(tapply(builder_test$built, list(builder_test$attempts, builder_test$level),
             mean) * 100, 1)

# Every built grid should pass the independent check
table(builder_test$valid, useNA = "ifany")

# Median grid size (cells) and median seconds per puzzle, by attempt limit
aggregate(cbind(cells, seconds) ~ attempts, data = builder_test, FUN = median)

# Usable attempts per puzzle at the largest limit
summary(builder_test$usable[builder_test$attempts == max(attempt_options)])

# --- Clue numbers --------------------------------------------------------------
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

# Try it: the Hard grid of Puzzle #1 (pz from the test above)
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

# --- 5d. Building every puzzle ahead of time -----------------------------------
# Design choices:
#   - n_puzzles complete puzzles (all three levels) are built once and saved;
#     the Shiny app only loads them, so players never wait for a grid
#   - puzzle numbers are tried in order (1, 2, 3, ...); a number that cannot
#     be built at every level is skipped and recorded
# The saved file is reused on later runs. Delete data/puzzles.rds to rebuild
# it (needed whenever the word bank changes).
n_puzzles   <- 500
puzzle_file <- file.path("data", "puzzles.rds")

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