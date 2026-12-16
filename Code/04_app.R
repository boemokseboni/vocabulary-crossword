# =============================================================================
# Vocabulary Crossword, Part 4: The Game (Shiny app)
# -----------------------------------------------------------------------------
# Author:  Boemo Seboni
# Course:  DSS 665 - R Statistical Programming, Saint Joseph's University
# Date:    December 2026
#
# Description:
#   A Shiny app for playing the prebuilt puzzles. The player picks a level
#   (Easy, Medium or Hard) and gets a random puzzle at that level, fills in
#   the grid from the clues, and can check answers or ask for help. Once the
#   puzzle is solved, a panel shows Merriam-Webster details for every answer.
#
# Input:   data/puzzles.rds               (created by 03_puzzle_builder.R)
#          data/api_cache/mw_details.csv  (created by 01_data_collection.R)
#
# How to run: open this file in RStudio and press Ctrl+Shift+Enter
#   (runs the whole file and opens the app)
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

packages <- c("shiny")
for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Working directory: the project folder (the one that contains Code/ and data/)
setwd("C:/Users/boemo/OneDrive/Desktop/School Documents/DSS 665 - R Statistical Programming/Final Project")

# Prebuilt puzzles: each has a grid, numbered words and clues for every level
puzzle_file <- file.path("data", "puzzles.rds")
if (!file.exists(puzzle_file)) {
  stop("Puzzles not found. Run 03_puzzle_builder.R first.")
}
puzzles <- readRDS(puzzle_file)

# Merriam-Webster details for the "learn the words" panel. The file is not
# shared publicly (Merriam-Webster terms), so the app still runs without it.
mw_file <- file.path("data", "api_cache", "mw_details.csv")
if (file.exists(mw_file)) {
  mw_details <- read.csv(mw_file, fileEncoding = "UTF-8")
} else {
  mw_details <- NULL
}

# Word bank: gives each clue's part of speech, so the learn panel can show
# the Merriam-Webster entry that matches the puzzle's meaning
word_bank <- read.csv(file.path("data", "word_bank.csv"))
pos_names <- c(adj = "adjective", n = "noun", v = "verb")

levels_game <- c(Easy = "easy", Medium = "medium", Hard = "hard")


# -----------------------------------------------------------------------------
# 1. Helpers
# -----------------------------------------------------------------------------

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

# -----------------------------------------------------------------------------
# 2. User interface
# -----------------------------------------------------------------------------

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
         "Built in R and Shiny by Boemo Seboni | DSS 665 final project, Saint Joseph's University | ",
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

# -----------------------------------------------------------------------------
# 3. Server
# -----------------------------------------------------------------------------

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
      # Prefer the entry for the part of speech the word has in this puzzle;
      # d[1, ] gives a row of NAs if Merriam-Webster has no details
      d <- mw_details[mw_details$word == words$word[i], ]
      if ("wanted_pos" %in% names(d) && any(d$wanted_pos %in% words$pos[i])) {
        d <- d[d$wanted_pos %in% words$pos[i], ]
      }
      d <- d[1, ]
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