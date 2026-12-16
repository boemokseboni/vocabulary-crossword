# =============================================================================
# Vocabulary Crossword, Part 2: Exploratory Data Analysis
# -----------------------------------------------------------------------------
# Author:  Boemo Seboni
# Course:  DSS 665 - R Statistical Programming, Saint Joseph's University
# Date:    December 2026
#
# Description:
#   Explores the word bank built in 01_data_collection.R. Findings here
#   guide how puzzles are built and how difficulty is presented in the game.
#   Charts are saved to output/ for the project report.
#
# Input:   data/word_bank.csv (created by 01_data_collection.R)
# Output:  output/fig*.png
# =============================================================================


# -----------------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------------

# Packages used in this script
#   ggplot2    - charts (covered in class)
#   factoextra - clustering visuals: elbow plot and cluster plot (covered in class)
packages <- c("ggplot2", "factoextra")

for (pkg in packages) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

# Working directory: the project folder (the one that contains Code/ and data/)
setwd("C:/Users/boemo/OneDrive/Desktop/School Documents/DSS 665 - R Statistical Programming/Final Project")

output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE)
set.seed(2026)

# Load the word bank created in Part 1
bank_file <- file.path("data", "word_bank.csv")
if (!file.exists(bank_file)) {
  stop("Word bank not found. Run 01_data_collection.R first.")
}
word_bank <- read.csv(bank_file)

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
# lengths and clue length, which have not been examined yet.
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

# Scatterplot matrix of the variables not yet explored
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
# (each column gets mean 0 and standard deviation 1, as in the week 10 slides)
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

# Cluster plot (as in the week 10 slides): with six features, factoextra
# shows the clues on the two principal components that capture the most variation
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

# Graph first, as in the week 9 slides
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

# Rank-based alternative that does not assume normality (week 9 slides)
kruskal.test(zipf ~ pos, data = words_unique)

# Do parts of speech differ in length? (helps explain any gap between 4b and 4g)
tapply(words_unique$length, words_unique$pos, mean)