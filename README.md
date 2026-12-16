# Vocabulary Crossword

An interactive vocabulary-building crossword game built entirely in R. The project collects its own word bank from two web APIs, cleans and analyzes it, builds 500 crossword puzzles, and serves them in a Shiny app.

Easy, Medium and Hard puzzles share the same clues but use progressively rarer answers. For example, "a residence, dwelling or habitation" is answered by HOME on Easy, ABODE on Medium and DOMICILE on Hard. Every solved puzzle ends with a "learn the words" panel showing each answer's meaning, an example sentence, its origin and its first known use.

**[Play it in your browser](https://boemokseboni.github.io/crossword/)** (runs with Shinylive; the first load takes about 20 to 40 seconds).

Built by Boemo Seboni for DSS 665 (R Statistical Programming) at Saint Joseph's University. Portfolio: [boemokseboni.github.io](https://boemokseboni.github.io)

## What the project does

1. **Data collection** (`Code/01_data_collection.R`): pulls candidate words, WordNet synonyms, Wiktionary definitions and Google Books word frequencies from the Datamuse API, and dictionary details from the Merriam-Webster Collegiate Dictionary API (`httr`, `jsonlite`). Cleans them into a word bank of 374 clues, each with an Easy, Medium and Hard answer.
2. **Analysis** (`Code/02_analysis.R`): exploratory analysis, linear and logistic regression, ANOVA and k-means clustering of the word bank.
3. **Puzzle builder** (`Code/03_puzzle_builder.R`): chooses clues, places words on a criss-cross grid under five crossword rules, checks every grid independently, and prebuilds 500 puzzles.
4. **The game** (`Code/04_app.R`): a Shiny app with checking, a word bank, hints, a timer with pause, and the learn panel.

`Code/00_full_crossword.R` combines all four parts into one script that runs from start to finish. `app/` holds the browser version of the game (see `app/README.md`).

## How to run

1. Open `Code/00_full_crossword.R` in RStudio and change the `setwd()` path in Section 0 to this project folder.
2. Select all (Ctrl + A) and run (Ctrl + Enter). Missing packages are installed automatically. The saved API results in `data/api_cache/` mean no internet connection is needed, and the run ends by opening the game.

The four separate scripts can also be run in order (01 to 04), each with its own `setwd()` path.

**Merriam-Webster details are not included in this repository** (`data/api_cache/mw_details.csv`), in line with Merriam-Webster's API terms. Without them the game runs normally but the learn panel has no dictionary details. To add them, get a free key at [dictionaryapi.com](https://dictionaryapi.com), add `MW_API_KEY=your-key` to your `.Renviron` file, restart R and run the script: it looks up all 970 entries in one run (the free limit is 1,000 a day). The key is read with `Sys.getenv()` and never appears in the code.

## Repository structure

```
Code/      00 (full script) and 01-04 (the four parts)
data/      word_bank.csv (final dataset, 374 x 12), word_bank_review.csv (manual review),
           puzzles.rds (500 prebuilt puzzles), api_cache/ (saved Datamuse results)
output/    figures saved by the analysis
```

## Data sources and credits

- [Datamuse API](https://www.datamuse.com/api/)
- [WordNet](https://wordnet.princeton.edu/), Princeton University
- [Wiktionary](https://www.wiktionary.org/) definitions, used for the clues under the [CC BY-SA license](https://creativecommons.org/licenses/by-sa/4.0/)
- Word frequencies from Google Books Ngrams, via Datamuse
- [Merriam-Webster's Collegiate Dictionary API](https://dictionaryapi.com/)
