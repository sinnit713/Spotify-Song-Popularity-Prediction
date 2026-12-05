# What Makes a Hit? Analysing and Predicting Spotify Song Popularity
#
# Reproducible R analysis covering exploratory data analysis, statistical
# modelling, regularisation, classification and model evaluation.
#
# PROJECT STRUCTURE
#   data/       - Training and validation datasets
#   scripts/    - R analysis scripts
#   results/    - Generated figures and outputs
#
# HOW TO RUN
# 1. Open the project folder in RStudio.
# 2. Install the required packages listed below if they are not already installed.
# 3. Run this script from the project root directory.
#
# The analysis is organised into sections for easier navigation.


library(dplyr)     # data manipulation
library(ggplot2)   # plots
library(corrplot)  # correlation heatmaps
library(car)       # vif()
library(sandwich)  # vcovCL(): artist-clustered standard errors
library(lmtest)    # coeftest(), waldtest()
library(lme4)      # lmer(): random-intercept model for the artist share
library(splines)   # ns(): natural spline
library(glmnet)    # ridge and lasso
library(MASS)      # lda(), qda()
library(pROC)      # ROC curves and AUC

# Colours used in every figure
blue   <- "#2a78d6"
orange <- "#eb6834"
grey   <- "#8a8a85"
heat_colours <- colorRampPalette(c("#2a78d6", "#f0efec", "#e34948"))(200)

theme_set(theme_minimal(base_size = 10) +
            theme(panel.grid.minor = element_blank(),
                  plot.title = element_text(face = "bold"),
                  legend.position = "bottom"))

# p-values below 0.001 are shown as "<0.001" in tables
show_p <- function(p) ifelse(p < 0.001, "<0.001", sprintf("%.3f", p))

# --- Load and clean both files ----
# The raw files contain 22,701 training tracks and 5,655 validation tracks.
# Together, they contain 28,356 unique tracks.
train_raw <- read.csv("data/spotify_train.csv")
valid_raw <- read.csv("data/spotify_validation.csv")
stopifnot(length(unique(c(train_raw$track_id, valid_raw$track_id))) == 28356)

# No missing predictor values, and hit = 1 exactly when popularity is 70 or more
predictors <- c("danceability", "energy", "valence", "loudness", "acousticness",
                "instrumentalness", "speechiness", "liveness", "tempo", "duration_ms",
                "key", "mode", "playlist_genre", "playlist_subgenre", "release_year")
stopifnot(sum(is.na(train_raw[, predictors])) == 0,
          sum(is.na(valid_raw[, predictors])) == 0,
          all(train_raw$hit == (train_raw$track_popularity >= 70)),
          all(valid_raw$hit == (valid_raw$track_popularity >= 70)))

# The same cleaning is applied to both files
clean_data <- function(d) {
  # The brief describes tempo 0 as a failed measurement (here also danceability 0, 4 seconds)
  d <- d[d$tempo > 0, ]
  d$playlist_genre    <- relevel(factor(d$playlist_genre), ref = "pop")
  d$playlist_subgenre <- factor(d$playlist_subgenre)
  d$key               <- factor(d$key, levels = 0:11)    # key is a label, not an amount
  d$duration_min      <- d$duration_ms / 60000
  # Four tracks have no artist name; grouping them would invent a shared artist
  no_artist <- is.na(d$track_artist) | d$track_artist == ""
  d$artist_id <- ifelse(no_artist, d$track_id, d$track_artist)
  d
}
train <- clean_data(train_raw)
valid <- clean_data(valid_raw)
valid$playlist_subgenre <- factor(valid$playlist_subgenre,
                                  levels = levels(train$playlist_subgenre))
stopifnot(nrow(train) == 22700, nrow(valid) == 5655)    # only the failed track is removed

# --- Artist-level helpers: grouped folds and bootstrap ----
# Artist-grouped folds for cross-validation: one artist's tracks share a fold
make_folds <- function(artist, K = 10, seed = 2026) {
  set.seed(seed)
  artists <- unique(artist)
  artist_fold <- sample(rep(1:K, length.out = length(artists)))
  artist_fold[match(artist, artists)]
}

# Artist-level bootstrap for hit shares (Session 4):
# resample artists with replacement, keep each artist's tracks together,
# and recompute the hit share in every group of every grouping
boot_hit_ci <- function(group_list, B = 2000, seed = 2026) {
  set.seed(seed)
  # artists in file order, so the result does not depend on the computer's sort order
  rows_by_artist <- split(seq_len(nrow(train)),
                          factor(train$artist_id, levels = unique(train$artist_id)))
  boot <- lapply(group_list, function(g) matrix(NA, B, length(unique(g))))
  for (b in 1:B) {
    picked <- sample(length(rows_by_artist), replace = TRUE)
    rows <- unlist(rows_by_artist[picked], use.names = FALSE)
    for (j in seq_along(group_list)) {
      g <- group_list[[j]]
      # fixed factor levels keep the group order; an absent group would return NA
      boot[[j]][b, ] <- tapply(train$hit[rows], factor(g[rows], levels = sort(unique(g))), mean)
    }
  }
  # every group must have an estimate in every resample
  stopifnot(!anyNA(unlist(boot)))
  # 95% percentile interval for each group
  lapply(seq_along(group_list), function(j)
    data.frame(group = sort(unique(group_list[[j]])),
               lower = apply(boot[[j]], 2, quantile, 0.025),
               upper = apply(boot[[j]], 2, quantile, 0.975)))
}

# Helper used by the KEY NUMBERS blocks: prints the value next to the report's value
check <- function(what, value, report) {
  cat(sprintf("  %-52s %12s   report: %s\n", what,
              format(round(as.numeric(value), 4), big.mark = ",", scientific = FALSE), report))
}


# PART 1: EXPLORATORY DATA ANALYSIS ----

# --- Table 1: tracks, hits and popularity by genre ----
# Summarise tracks, hits and popularity by genre
by_genre <- train %>%
  group_by(Genre = playlist_genre) %>%
  summarise(Tracks     = n(),
            Hits       = sum(hit),
            Hit_share  = 100 * mean(hit),
            Mean_pop   = mean(track_popularity),
            SD_pop     = sd(track_popularity),
            Zero_share = 100 * mean(track_popularity == 0)) %>%
  arrange(desc(Mean_pop))

overall <- train %>%
  summarise(Genre = "All tracks", Tracks = n(), Hits = sum(hit),
            Hit_share = 100 * mean(hit), Mean_pop = mean(track_popularity),
            SD_pop = sd(track_popularity), Zero_share = 100 * mean(track_popularity == 0))

table1 <- rbind(as.data.frame(by_genre), as.data.frame(overall))
knitr::kable(table1, digits = 1, booktabs = TRUE,
             col.names = c("Genre", "Tracks", "Hits", "Hit share (%)", "Mean popularity",
                           "SD popularity", "Popularity = 0 (%)"),
             caption = "Tracks, hits (popularity of 70 or more) and popularity by playlist genre in the cleaned training file")

# --- Figure 1: popularity by genre; hits and zeros by release period ----
# Compare popularity across genres
ggplot(train, aes(x = reorder(playlist_genre, track_popularity, FUN = mean),
                  y = track_popularity)) +
  geom_boxplot(fill = "#cde2fb", colour = blue, outlier.size = 0.3, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 23, fill = "white") +
  coord_flip() +
  labs(title = "(a) Popularity by playlist genre", x = NULL, y = "Track popularity (0-100)")

# Hit share and zero share by release period
train$period <- cut(train$release_year,
                    breaks = c(1956, 1999, 2009, 2014, 2016, 2017, 2018, 2019, 2020),
                    labels = c("<2000", "2000-09", "2010-14", "2015-16",
                               "2017", "2018", "2019", "2020"))
by_period <- train %>%
  group_by(period) %>%
  summarise(n = n(), hit_share = mean(hit), zero_share = mean(track_popularity == 0))
by_period$label <- paste0(by_period$period, " (", format(by_period$n, big.mark = ",", trim = TRUE), ")")

period_long <- rbind(data.frame(label = by_period$label, measure = "Hit share",
                                share = by_period$hit_share),
                     data.frame(label = by_period$label, measure = "Popularity = 0",
                                share = by_period$zero_share))
period_long$label <- factor(period_long$label, levels = by_period$label)

ggplot(period_long, aes(x = label, y = share, fill = measure)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = c("Hit share" = blue, "Popularity = 0" = orange)) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "(b) Hits and zero scores by release period",
       x = "Album release period (number of tracks)", y = "Share of tracks", fill = NULL) +
  theme(axis.text.x = element_text(size = 7, angle = 40, hjust = 1))

# Share of zero-score tracks released before 2019 (a different denominator from Figure 1b)
zero_old_share <- mean(train$release_year[train$track_popularity == 0] < 2019)

# --- Data for Figure 2 (and Figure A1): hit shares with artist-bootstrap intervals ----
# Share of hits in groups of each numeric feature
features <- c("danceability", "energy", "valence", "loudness", "acousticness",
              "instrumentalness", "speechiness", "liveness", "tempo", "duration_min")
nice_names <- c("Danceability", "Energy", "Valence", "Loudness (dB)", "Acousticness",
                "Instrumentalness", "Speechiness", "Liveness", "Tempo (BPM)", "Duration (min)")

# Groups: deciles, except instrumentalness (36% exactly 0), which uses value bands
groups <- list()
for (f in features) {
  if (f == "instrumentalness") {
    groups[[f]] <- as.integer(cut(train[[f]], breaks = c(-Inf, 0, 0.001, 0.1, 0.5, Inf)))
  } else {
    groups[[f]] <- ntile(train[[f]], 10)
  }
}
groups[["subgenre"]] <- as.character(train$playlist_subgenre)   # for Figure A1

# Artist-level bootstrap intervals for every group (2,000 resamples)
boot_ci <- boot_hit_ci(groups)
names(boot_ci) <- names(groups)

profile <- data.frame()
for (f in features) {
  one <- data.frame(value = train[[f]], hit = train$hit, group = groups[[f]]) %>%
    group_by(group) %>%
    summarise(x = median(value), n = n(), p = mean(hit))
  one <- merge(one, boot_ci[[f]], by = "group")
  one$se_binomial <- sqrt(one$p * (1 - one$p) / one$n)   # assumes independent tracks
  one$feature <- f
  profile <- rbind(profile, one)
}
profile$feature <- factor(profile$feature, levels = features, labels = nice_names)

# How much wider are the bootstrap intervals than the binomial ones?
width_ratio <- median((profile$upper - profile$lower) / (2 * 1.96 * profile$se_binomial))

# --- Figure 2: hit share across each numeric feature ----
ggplot(profile, aes(x = x, y = p)) +
  geom_hline(yintercept = mean(train$hit), linetype = "dashed", colour = grey) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#cde2fb") +
  geom_line(colour = blue) +
  geom_point(colour = blue, size = 1) +
  facet_wrap(~ feature, scales = "free_x", ncol = 5) +
  scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
  labs(x = "Feature value (median of each group)", y = "Share of hits") +
  theme_minimal(base_size = 8)

# --- Figure A1 (appendix): hit share by subgenre ----
# Hit share by subgenre with artist-level bootstrap intervals
by_subgenre <- train %>%
  group_by(playlist_genre, playlist_subgenre) %>%
  summarise(n = n(), p = mean(hit), .groups = "drop")
by_subgenre <- merge(by_subgenre, boot_ci[["subgenre"]],
                     by.x = "playlist_subgenre", by.y = "group")

ggplot(by_subgenre, aes(x = reorder(playlist_subgenre, p), y = p)) +
  geom_col(fill = "#9ec5f4", width = 0.7) +
  geom_errorbar(aes(ymin = lower, ymax = upper), width = 0.3, colour = "grey20") +
  geom_hline(yintercept = mean(train$hit), linetype = "dashed", colour = grey) +
  facet_grid(playlist_genre ~ ., scales = "free_y", space = "free_y") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Share of hits") +
  theme_minimal(base_size = 11) +
  theme(strip.text.y = element_text(angle = 0, face = "bold"),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())

# --- Key and mode: chi-squared tests and Cramer's V ----
# Significance and effect size (Cramer's V) of associations with hit
cramers_v <- function(tab) {
  chi <- chisq.test(tab, correct = FALSE)
  c(V = unname(sqrt(chi$statistic / (sum(tab) * (min(dim(tab)) - 1)))),
    p = chi$p.value, min_expected = min(chi$expected))
}
assoc <- rbind(key      = cramers_v(table(train$key, train$hit)),
               mode     = cramers_v(table(train$mode, train$hit)),
               subgenre = cramers_v(table(train$playlist_subgenre, train$hit)))
# The smallest expected count (53) is far above 5, so the chi-squared approximation holds
stopifnot(min(assoc[, "min_expected"]) > 5)

# --- Between-artist share of variance (random-intercept model) ----
# Share of popularity variance between artists: random-intercept model, all tracks
ri_model <- lmer(track_popularity ~ 1 + (1 | artist_id), data = train)
vc <- as.data.frame(VarCorr(ri_model))
icc <- vc$vcov[1] / sum(vc$vcov)          # estimated share of variance between artists

# --- Table 2: data problems and treatment ----
# Data problems in the raw files and their treatment
skewness <- function(x) mean(((x - mean(x)) / sd(x))^3)
describe_problems <- function(d) {
  artist_n <- table(d$track_artist)
  c(format(c(sum(d$track_popularity == 0), sum(d$tempo == 0), sum(d$loudness < -20),
             sum(d$duration_ms < 60000), sum(d$instrumentalness == 0)),
           big.mark = ",", trim = TRUE),
    paste(sprintf("%.1f", sapply(d[, c("speechiness", "liveness", "acousticness")], skewness)),
          collapse = ", "),
    sum(d$track_artist == ""),
    format(sum(artist_n[artist_n >= 10]), big.mark = ","))
}
table2 <- data.frame(
  Issue = c("Popularity exactly 0", "Tempo 0 (failed analysis)", "Loudness below -20 dB",
            "Duration under 1 minute", "Instrumentalness exactly 0",
            "Skewness: speechiness, liveness, acousticness", "Blank artist name",
            "Tracks by artists with 10+ tracks"),
  Train = describe_problems(train_raw),
  Validation = describe_problems(valid_raw),
  Treatment = c("Excluded in Parts 2-3; non-hits in Parts 4-5",
                "Removed (danceability also 0; 4 seconds long)",
                "Kept: genuine quiet recordings",
                "Kept: short interludes",
                "Kept; value bands in Figure 2",
                "Kept; rank correlations and decile plots",
                "Each treated as a separate artist",
                "Artist-level resampling and clustered errors"))
knitr::kable(table2, booktabs = TRUE,
             caption = "Data problems in the raw files and their treatment. The training file holds 22,701 tracks; the brief's 22,702 is its line count including the header row (5,655 and 5,656 for validation).")

# --- Figure 3: correlations and genre profiles ----
numeric_vars <- c("danceability", "energy", "valence", "loudness", "acousticness",
                  "instrumentalness", "speechiness", "liveness", "tempo",
                  "duration_min", "release_year")
nice_vars <- c("Danceability", "Energy", "Valence", "Loudness", "Acousticness",
               "Instrumentalness", "Speechiness", "Liveness", "Tempo",
               "Duration", "Release year")

# Spearman (rank) correlation because several features are skewed
cor_matrix <- cor(train[, numeric_vars], method = "spearman")
dimnames(cor_matrix) <- list(nice_vars, nice_vars)
corrplot(cor_matrix, method = "color", type = "lower", diag = FALSE, col = heat_colours,
         addCoef.col = "black", number.cex = 0.7, number.digits = 2,
         tl.col = "black", tl.cex = 0.8, tl.srt = 45,
         title = "(a) Spearman correlations", mar = c(0, 0, 1.5, 0))

# Share of each variable's variance explained by genre and by subgenre (R-squared)
genre_r2 <- sapply(numeric_vars, function(v)
  c(genre    = summary(lm(train[[v]] ~ train$playlist_genre))$r.squared,
    subgenre = summary(lm(train[[v]] ~ train$playlist_subgenre))$r.squared))

# Genre profiles: mean of each standardised feature by genre
scaled <- as.data.frame(scale(train[, numeric_vars]))
genre_profile <- aggregate(scaled, by = list(genre = train$playlist_genre), FUN = mean)
genre_matrix <- as.matrix(genre_profile[, -1])
r2_labels <- paste0(nice_vars, " (", round(100 * genre_r2["genre", ]), "/",
                    round(100 * genre_r2["subgenre", ]), ")")
dimnames(genre_matrix) <- list(as.character(genre_profile$genre), r2_labels)
corrplot(genre_matrix, is.corr = FALSE, method = "color", col = heat_colours,
         col.lim = c(-1.2, 1.2), addCoef.col = "black", number.cex = 0.7,
         number.digits = 1, tl.col = "black", tl.cex = 0.8, tl.srt = 90, cl.pos = "b",
         title = "(b) Genre profiles (SD units)", mar = c(0, 0, 1.5, 0))

# --- KEY NUMBERS ----
# Key numbers quoted in Part 1 (compare the two columns)
cat("\n=========== PART 1: KEY NUMBERS ===========\n")
check("Training rows: raw", nrow(train_raw), "22,701")
check("Training rows: after cleaning", nrow(train), "22,700")
check("Validation rows", nrow(valid), "5,655")
check("Hits (training)", sum(train$hit), "2,104")
check("Hit share (%)", 100 * mean(train$hit), "9.3")
check("Mean popularity", mean(train$track_popularity), "39.3")
check("SD popularity", sd(train$track_popularity), "23.7")
check("Pop: mean popularity", by_genre$Mean_pop[by_genre$Genre == "pop"], "46.3")
check("Pop: hit share (%)", by_genre$Hit_share[by_genre$Genre == "pop"], "18.4")
check("EDM: mean popularity", by_genre$Mean_pop[by_genre$Genre == "edm"], "30.6")
check("EDM: hit share (%)", by_genre$Hit_share[by_genre$Genre == "edm"], "2.0")
check("Lowest subgenre hit share (%)", 100 * min(by_subgenre$p), "0.3")
check("Highest subgenre hit share (%)", 100 * max(by_subgenre$p), "33.6")
check("Smallest subgenre (tracks)", min(by_subgenre$n), "570")
check("Zero-score tracks released before 2019 (%)", 100 * zero_old_share, "98.9")
check("2000-2014 releases scoring zero (%)",
      100 * mean(train$track_popularity[train$release_year >= 2000 & train$release_year <= 2014] == 0), "19")
check("2019 releases scoring zero (%)",
      100 * mean(train$track_popularity[train$release_year == 2019] == 0), "0.4")
check("Hit share, instrumentalness exactly 0 (%)",
      100 * profile$p[profile$feature == "Instrumentalness" & profile$group == 1], "13.1")
check("Hit share, instrumentalness above 0.5 (%)",
      100 * profile$p[profile$feature == "Instrumentalness" & profile$group == 5], "1.3")
check("Cramer's V: key", assoc["key", "V"], "0.03")
check("Cramer's V: mode", assoc["mode", "V"], "0.02")
check("Cramer's V: subgenre", assoc["subgenre", "V"], "0.28")
check("Smallest expected count in chi-squared tests", min(assoc[, "min_expected"]), "53 (above 5)")
check("Artists in training file", length(unique(train$artist_id)), "8,557")
check("Between-artist share of variance (ICC)", icc, "0.28")
check("Bootstrap / binomial interval width (median)", width_ratio, "1.2")
check("Spearman: energy vs loudness", cor_matrix["Energy", "Loudness"], "0.66")
check("Spearman: duration vs release year", cor_matrix["Duration", "Release year"], "-0.45")
check("Genre R-squared for speechiness", genre_r2["genre", "speechiness"], "0.21")
check("Largest genre R-squared, audio features", max(genre_r2["genre", setdiff(colnames(genre_r2), "release_year")]), "0.21 (at most 21%)")
check("Subgenre R-squared for release year", genre_r2["subgenre", "release_year"], "0.40")


# PART 2: LINEAR REGRESSION ----

# --- Question 2a: simple and multiple regression, zeros, group tests, VIF ----
# Simple regression on one audio feature
lm_simple <- lm(track_popularity ~ danceability, data = train)

# Fit multiple regression on all tracks
lm_all <- lm(track_popularity ~ danceability + energy + loudness + acousticness + valence +
               speechiness + instrumentalness + liveness + tempo + duration_min + mode +
               release_year + playlist_genre, data = train)

# Average residual of the zero-popularity tracks
mean_resid_zero <- mean(resid(lm_all)[train$track_popularity == 0])

# Refit on tracks with popularity above 0
train_nz <- subset(train, track_popularity > 0)
lm_nz <- update(lm_all, data = train_nz)

# Contribution of genre and of the audio features: drop each group in turn
lm_no_genre <- update(lm_nz, . ~ . - playlist_genre)
lm_no_audio <- update(lm_nz, . ~ . - danceability - energy - loudness - acousticness -
                        valence - speechiness - instrumentalness - liveness - tempo - mode)
group_r2 <- c(full = summary(lm_nz)$r.squared, no_genre = summary(lm_no_genre)$r.squared,
              no_audio = summary(lm_no_audio)$r.squared)

# Artist-clustered joint (Wald) tests for each group
vcov_cl <- vcovCL(lm_nz, cluster = ~ artist_id)
f_genre <- waldtest(lm_no_genre, lm_nz, vcov = vcov_cl, test = "F")
f_audio <- waldtest(lm_no_audio, lm_nz, vcov = vcov_cl, test = "F")

# Simple-regression slopes of energy and loudness, to compare with the multiple regression
simple_slopes <- sapply(c("energy", "loudness"), function(v)
  unname(coef(lm(reformulate(v, "track_popularity"), data = train_nz))[2]))

# Check multicollinearity
vif_nz <- vif(lm_nz)

# Check influential points
max_cook <- max(cooks.distance(lm_nz))

# Residual spread across fitted values (constant variance?)
resid_sd <- tapply(resid(lm_nz), ntile(fitted(lm_nz), 10), sd)

# --- Question 2a: original vs square-root response (artist-grouped CV RMSE) ----
# Compare original and square-root response on the same (popularity) scale
# using artist-grouped 10-fold cross-validation
folds_nz <- make_folds(train_nz$artist_id)
cv_pred <- data.frame(original = NA, sqrt = NA)[rep(1, nrow(train_nz)), ]
for (k in 1:10) {
  fit_orig <- update(lm_nz, data = train_nz[folds_nz != k, ])
  fit_sqrt <- update(lm_nz, sqrt(track_popularity) ~ ., data = train_nz[folds_nz != k, ])
  test <- train_nz[folds_nz == k, ]
  cv_pred$original[folds_nz == k] <- predict(fit_orig, test)
  # back-transform: square the prediction and add the residual variance
  cv_pred$sqrt[folds_nz == k] <- predict(fit_sqrt, test)^2 + summary(fit_sqrt)$sigma^2
}
cv_rmse <- sapply(cv_pred, function(p) sqrt(mean((train_nz$track_popularity - p)^2)))

# --- Figure 4: regression diagnostics ----
# Regression diagnostics (id.n = 0 suppresses the labels on extreme points)
par(mfrow = c(2, 2), mar = c(4, 4, 2.5, 1), cex = 0.75)
point_col <- rgb(0, 0, 0, 0.15)
plot(lm_all, which = 1, caption = "", id.n = 0, col = point_col, main = "All tracks: residuals")
plot(lm_all, which = 2, caption = "", id.n = 0, col = point_col, main = "All tracks: Q-Q")
plot(lm_nz,  which = 1, caption = "", id.n = 0, col = point_col, main = "Popularity > 0: residuals")
plot(lm_nz,  which = 2, caption = "", id.n = 0, col = point_col, main = "Popularity > 0: Q-Q")

# --- Table 3: coefficients with artist-clustered standard errors ----
# Coefficients with ordinary and artist-clustered standard errors
coefs     <- summary(lm_nz)$coefficients
clustered <- coeftest(lm_nz, vcov = vcovCL(lm_nz, cluster = ~ artist_id))
table3 <- data.frame(Estimate = coefs[, 1], SE = coefs[, 2], p = coefs[, 4],
                     SE_clustered = clustered[, 2], p_clustered = clustered[, 4])
rownames(table3) <- c("Intercept", "Danceability", "Energy", "Loudness (dB)", "Acousticness",
                      "Valence", "Speechiness", "Instrumentalness", "Liveness",
                      "Tempo (BPM)", "Duration (min)", "Mode (major = 1)", "Release year",
                      "Genre: EDM", "Genre: latin", "Genre: r&b", "Genre: rap", "Genre: rock")
se_ratio <- max(table3$SE_clustered[-1] / table3$SE[-1])
table3$p <- show_p(table3$p)
table3$p_clustered <- show_p(table3$p_clustered)
knitr::kable(table3[-1, ], digits = 2, booktabs = TRUE,
             col.names = c("Estimate", "SE", "p", "SE (clustered)", "p (clustered)"),
             caption = paste0("Multiple regression of popularity for tracks with popularity above 0 (n = 20,607). Genre coefficients are differences from pop. Clustered standard errors allow for correlation between tracks by the same artist (Cameron and Miller, 2015). Largest VIF ", sprintf("%.1f", max(vif_nz[, 1])), "; largest Cook's distance ", sprintf("%.3f", max_cook), ", so no single track is influential."))

# --- Question 2b: squared release-year term and natural spline ----
# Compare models with and without a squared year term
lm_year2 <- update(lm_nz, . ~ . + I(release_year^2))
f_test <- anova(lm_nz, lm_year2)
f_test_clustered <- waldtest(lm_nz, lm_year2, test = "F",
                             vcov = vcovCL(lm_year2, cluster = ~ artist_id))
adj_r2 <- c(linear = summary(lm_nz)$adj.r.squared,
            squared = summary(lm_year2)$adj.r.squared)
b <- coef(lm_year2)
lowest_year <- -b["release_year"] / (2 * b["I(release_year^2)"])

# Supplementary check: natural spline with 4 degrees of freedom (Session 6)
lm_spline <- update(lm_nz, . ~ . - release_year + ns(release_year, df = 4))
adj_r2_spline <- summary(lm_spline)$adj.r.squared
n_before_1970 <- sum(train_nz$release_year < 1970)

# --- Figure 5: predicted popularity by release year ----
# Predicted popularity for a typical pop track
typical <- data.frame(danceability = median(train_nz$danceability),
                      energy = median(train_nz$energy), loudness = median(train_nz$loudness),
                      acousticness = median(train_nz$acousticness),
                      valence = median(train_nz$valence), speechiness = median(train_nz$speechiness),
                      instrumentalness = median(train_nz$instrumentalness),
                      liveness = median(train_nz$liveness), tempo = median(train_nz$tempo),
                      duration_min = median(train_nz$duration_min), mode = 1,
                      playlist_genre = factor("pop", levels = levels(train_nz$playlist_genre)))
year_grid <- data.frame(typical, release_year = 1960:2020, row.names = NULL)
year_grid$fit <- predict(lm_year2, newdata = year_grid)
year_grid$spline <- predict(lm_spline, newdata = year_grid)

# Artist-clustered 95% confidence band: se = sqrt(x' V x) for each row x of the design matrix
X <- model.matrix(delete.response(terms(lm_year2)), data = year_grid)
V <- vcovCL(lm_year2, cluster = ~ artist_id)
se_fit <- sqrt(rowSums((X %*% V) * X))
year_grid$lwr <- year_grid$fit - 1.96 * se_fit
year_grid$upr <- year_grid$fit + 1.96 * se_fit

ggplot(year_grid, aes(x = release_year)) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), fill = "#cde2fb") +
  geom_line(aes(y = fit, colour = "Squared term", linetype = "Squared term"), linewidth = 1) +
  geom_line(aes(y = spline, colour = "Natural spline", linetype = "Natural spline"),
            linewidth = 0.8) +
  scale_colour_manual(values = c("Squared term" = blue, "Natural spline" = orange)) +
  scale_linetype_manual(values = c("Squared term" = "solid", "Natural spline" = "dashed")) +
  labs(x = "Album release year", y = "Predicted popularity", colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 9) + theme(legend.position = "bottom")

# Values quoted in the text
pred_quote <- year_grid[year_grid$release_year %in% c(2001, 2010, 2019),
                        c("release_year", "fit", "spline")]

# --- KEY NUMBERS ----
# Key numbers quoted in Part 2
cat("\n=========== PART 2: KEY NUMBERS ===========\n")
check("Simple regression: danceability slope", coef(lm_simple)["danceability"], "7.9 (0.8 per 0.1)")
check("Simple regression: R-squared (%)", 100 * summary(lm_simple)$r.squared, "0.2")
check("Full model, all tracks: R-squared (%)", 100 * summary(lm_all)$r.squared, "8.8")
check("Mean residual of zero-score tracks", mean_resid_zero, "-36")
check("Zero-score tracks after cleaning", sum(train$track_popularity == 0), "2,093")
check("Positive-score tracks", nrow(train_nz), "20,607")
check("Positive-score model: R-squared (%)", 100 * summary(lm_nz)$r.squared, "7.6")
check("Positive-score model: adjusted R-squared (%)", 100 * summary(lm_nz)$adj.r.squared, "7.5")
check("Residual SD, lowest fitted decile", min(resid_sd), "17.6")
check("Residual SD, highest fitted decile", max(resid_sd), "22.0")
check("CV RMSE: original response", cv_rmse["original"], "20.35")
check("CV RMSE: square-root response", cv_rmse["sqrt"], "20.37")
check("Coefficient: energy", table3["Energy", "Estimate"], "-17.90")
check("Simple-regression slope: energy", simple_slopes["energy"], "steeper in Table 3")
check("Simple-regression slope: loudness", simple_slopes["loudness"], "steeper in Table 3")
check("Coefficient: loudness", table3["Loudness (dB)", "Estimate"], "1.10")
check("Coefficient: duration", table3["Duration (min)", "Estimate"], "-1.71")
check("Coefficient: EDM vs pop", table3["Genre: EDM", "Estimate"], "-11.1")
check("R-squared without genre (%)", 100 * group_r2["no_genre"], "4.6")
check("R-squared without audio features (%)", 100 * group_r2["no_audio"], "5.3")
check("Clustered joint test F: genre", f_genre$F[2], "75.5")
check("Clustered joint test F: audio features", f_audio$F[2], "29.7")
check("Largest VIF", max(vif_nz[, 1]), "below 3 (2.9)")
check("Largest Cook's distance", max_cook, "0.006")
check("Largest clustered / ordinary SE ratio", se_ratio, "up to 1.6")
check("Release year p (clustered)", table3["Release year", "p_clustered"], "0.25")
check("2b: F test, squared year", f_test$F[2], "223.6")
check("2b: clustered F test, squared year", f_test_clustered$F[2], "81.6")
check("2b: adjusted R-squared, linear year (%)", 100 * adj_r2["linear"], "7.5")
check("2b: adjusted R-squared, squared year (%)", 100 * adj_r2["squared"], "8.5")
check("2b: lowest predicted year", lowest_year, "2001")
check("2b: prediction for 2001", pred_quote$fit[pred_quote$release_year == 2001], "46.0")
check("2b: prediction for 2019", pred_quote$fit[pred_quote$release_year == 2019], "50.5")
check("2b: spline adjusted R-squared (%)", 100 * adj_r2_spline, "9.7")
check("2b: positive-score tracks before 1970", n_before_1970, "85")


# PART 3: LASSO AND RIDGE ----

# --- Question 3a: 122-term design matrix and standardisation ----
# Same zero treatment as Part 2: positive-popularity tracks only
train3 <- subset(train, track_popularity > 0)
valid3 <- subset(valid, track_popularity > 0)

# Large predictor set: audio features, all pairwise products and squares,
# key, mode, genre, subgenre, release year and its square, genre interactions
big_formula <- ~ (danceability + energy + valence + loudness + acousticness +
                  instrumentalness + speechiness + liveness + tempo + duration_min)^2 +
  I(danceability^2) + I(energy^2) + I(valence^2) + I(loudness^2) + I(acousticness^2) +
  I(instrumentalness^2) + I(speechiness^2) + I(liveness^2) + I(tempo^2) + I(duration_min^2) +
  mode + key + release_year + I((release_year - 2010)^2) +
  playlist_genre + playlist_subgenre + playlist_genre:(energy + loudness + acousticness)

x_train <- model.matrix(big_formula, data = train3)[, -1]
x_valid <- model.matrix(big_formula, data = valid3)[, -1]
stopifnot(identical(colnames(x_train), colnames(x_valid)))

# Standardise with the training means and SDs (applied to both files)
x_mean  <- colMeans(x_train)
x_sd    <- apply(x_train, 2, sd)
x_train <- scale(x_train, center = x_mean, scale = x_sd)
x_valid <- scale(x_valid, center = x_mean, scale = x_sd)
y_train <- train3$track_popularity
y_valid <- valid3$track_popularity

# Validation RMSE and R-squared
val_metrics <- function(pred) {
  c(RMSE = sqrt(mean((y_valid - pred)^2)),
    R2   = 1 - sum((y_valid - pred)^2) / sum((y_valid - mean(y_valid))^2))
}

# --- Question 3a: lasso, ridge and OLS; validation comparison; CV vs validation ----
# Artist-grouped folds: every artist must sit in exactly one fold
folds3 <- make_folds(train3$artist_id)
stopifnot(all(tapply(folds3, train3$artist_id, function(f) length(unique(f))) == 1))

# Fit lasso and ridge with 10-fold CV (MSE); predictors are already standardised
cv_lasso <- cv.glmnet(x_train, y_train, alpha = 1, foldid = folds3,
                      standardize = FALSE, keep = TRUE)
cv_ridge <- cv.glmnet(x_train, y_train, alpha = 0, foldid = folds3, standardize = FALSE)

# OLS with the same predictors; the 5 genre dummies are implied by subgenre, so they
# are dropped (genre interaction columns start with the audio feature, so they stay)
ols_cols <- !grepl("^playlist_genre", colnames(x_train))
stopifnot(sum(!ols_cols) == 5)
ols_fit  <- lm(y_train ~ x_train[, ols_cols])
stopifnot(!anyNA(coef(ols_fit)))                 # no aliased (redundant) columns left
ols_pred <- cbind(1, x_valid[, ols_cols]) %*% coef(ols_fit)

# Number of terms kept by the lasso
n_kept <- c(min = sum(coef(cv_lasso, s = "lambda.min")[-1] != 0),
            se1 = sum(coef(cv_lasso, s = "lambda.1se")[-1] != 0))

# Compare the three models on the validation file
results_full <- rbind(
  "OLS"                = val_metrics(ols_pred),
  "Lasso (lambda.min)" = val_metrics(predict(cv_lasso, newx = x_valid, s = "lambda.min")),
  "Lasso (lambda.1se)" = val_metrics(predict(cv_lasso, newx = x_valid, s = "lambda.1se")),
  "Ridge (lambda.min)" = val_metrics(predict(cv_ridge, newx = x_valid, s = "lambda.min")))

# Why does validation beat CV? Compare with fold-to-fold variation and with random folds
cv_rmse_grouped <- sqrt(min(cv_lasso$cvm))
pred_cv <- cv_lasso$fit.preval[, cv_lasso$index["min", 1]]
fold_rmse <- tapply((y_train - pred_cv)^2, folds3, function(e) sqrt(mean(e)))
set.seed(2026)
cv_lasso_random <- cv.glmnet(x_train, y_train, alpha = 1, nfolds = 10, standardize = FALSE)
cv_rmse_random <- sqrt(min(cv_lasso_random$cvm))

# --- Question 3a: 20 subsamples of 2,000 tracks ----
# Repeat on 20 random track-level subsamples of 2,000 tracks, with artist-grouped
# folds inside each subsample; all three methods use the same subsample
results_small <- data.frame()
for (r in 1:20) {
  set.seed(1000 + r)
  idx <- sample(nrow(x_train), 2000)
  x_s <- x_train[idx, ]
  y_s <- y_train[idx]
  folds_s <- make_folds(train3$artist_id[idx], seed = 1000 + r)

  ols_s <- lm(y_s ~ x_s[, ols_cols])
  b <- coef(ols_s)
  stopifnot(!anyNA(b))      # every column is estimable in every subsample
  lasso_s <- cv.glmnet(x_s, y_s, alpha = 1, foldid = folds_s, standardize = FALSE)
  ridge_s <- cv.glmnet(x_s, y_s, alpha = 0, foldid = folds_s, standardize = FALSE)

  results_small <- rbind(results_small, data.frame(
    rep = r,
    model = c("OLS", "Lasso (lambda.min)", "Ridge (lambda.min)"),
    rbind(val_metrics(cbind(1, x_valid[, ols_cols]) %*% b),
          val_metrics(predict(lasso_s, newx = x_valid, s = "lambda.min")),
          val_metrics(predict(ridge_s, newx = x_valid, s = "lambda.min")))))
}
small_summary <- results_small %>%            # mean and range over the 20 repeats
  group_by(model) %>%
  summarise(R2_min = min(R2), R2_max = max(R2), RMSE = mean(RMSE), R2 = mean(R2))
# Does shrinkage beat OLS within each repeat (same subsample for all three)?
shrinkage_wins <- results_small %>%
  group_by(rep) %>%
  summarise(lasso = RMSE[model == "Lasso (lambda.min)"] < RMSE[model == "OLS"],
            ridge = RMSE[model == "Ridge (lambda.min)"] < RMSE[model == "OLS"])
stopifnot(all(shrinkage_wins$lasso), all(shrinkage_wins$ridge))

# --- Table 4: validation performance ----
# Put full-data and subsample results side by side
small <- as.data.frame(small_summary)
rownames(small) <- small$model
table4 <- data.frame(Model      = rownames(results_full),
                     RMSE_full  = results_full[, "RMSE"],
                     R2_full    = 100 * results_full[, "R2"],
                     RMSE_small = small[rownames(results_full), "RMSE"],
                     R2_small   = 100 * small[rownames(results_full), "R2"])
options(knitr.kable.NA = "Not fitted")
knitr::kable(table4, digits = 2, booktabs = TRUE, row.names = FALSE, escape = FALSE,
             col.names = c("Model", "RMSE", "$R^2$ (\\%)", "RMSE", "$R^2$ (\\%)"),
             caption = "Validation performance on tracks by unseen artists (popularity above 0, n = 5,129). Left pair: models fitted on all 20,607 training tracks. Right pair: means over 20 random subsamples of 2,000 tracks; lambda.1se was not fitted in the subsamples.")

# --- Figure 6: lasso CV curve and coefficient paths ----
# Cross-validation curve and coefficient path plot for the lasso
par(mfrow = c(1, 2), mar = c(4, 4, 3, 1), cex = 0.7)
plot(cv_lasso)
plot(cv_lasso$glmnet.fit, xvar = "lambda")
abline(v = log(c(cv_lasso$lambda.min, cv_lasso$lambda.1se)), lty = 2)

# --- Table A1 (appendix): terms kept at lambda.min ----
# Terms kept by the lasso at lambda.min, shown in three column pairs
coef_min <- as.matrix(coef(cv_lasso, s = "lambda.min"))
kept_min <- data.frame(Term = rownames(coef_min), Coef = coef_min[, 1])
kept_min <- kept_min[kept_min$Coef != 0 & kept_min$Term != "(Intercept)", ]
kept_min$Term <- gsub("playlist_subgenre", "sub: ", kept_min$Term)
kept_min$Term <- gsub("playlist_genre", "genre: ", kept_min$Term)
kept_min$Term <- gsub("release_year - 2010", "year - 2010", kept_min$Term)
kept_min <- kept_min[order(-abs(kept_min$Coef)), ]
n_rows <- ceiling(nrow(kept_min) / 3)
kept_min[(nrow(kept_min) + 1):(3 * n_rows), ] <- NA
three_cols <- cbind(kept_min[1:n_rows, ], kept_min[(n_rows + 1):(2 * n_rows), ],
                    kept_min[(2 * n_rows + 1):(3 * n_rows), ])
options(knitr.kable.NA = "")
print(knitr::kable(three_cols, digits = 2, booktabs = TRUE, row.names = FALSE,
                   col.names = rep(c("Term", "Coef."), 3),
                   caption = paste("The", sum(!is.na(kept_min$Coef)), "terms kept by the lasso at lambda.min, ordered by absolute standardised coefficient")))

# --- Table A2 (appendix): terms kept at lambda.1se ----
# Terms kept by the lasso at lambda.1se (standardised coefficients)
coef_1se <- as.matrix(coef(cv_lasso, s = "lambda.1se"))
kept_1se <- data.frame(Term = rownames(coef_1se), Coefficient = coef_1se[, 1])
kept_1se <- kept_1se[kept_1se$Coefficient != 0 & kept_1se$Term != "(Intercept)", ]
kept_1se$Term <- gsub("playlist_subgenre|playlist_genre", "", kept_1se$Term)
kept_1se <- kept_1se[order(kept_1se$Coefficient), ]
knitr::kable(kept_1se, digits = 2, booktabs = TRUE, row.names = FALSE,
             caption = "The 29 terms kept by the lasso at lambda.1se (coefficients per one-SD change; subgenre and genre terms are differences from the baseline categories)")

# --- Question 3b: lasso leaving out one variable group at a time ----
# Refit the lasso leaving out one variable group at a time
# (every term that involves a variable in the group is removed)
group_patterns <- c("Genre and subgenre" = "playlist_genre|playlist_subgenre",
                    "Mood and energy"    = "danceability|energy|valence|loudness",
                    "Sound texture"      = "acousticness|instrumentalness|speechiness|liveness",
                    "Musical structure"  = "tempo|duration_min|key|mode",
                    "Release year"       = "release_year")
full_r2 <- results_full["Lasso (lambda.min)", "R2"]
drop_results <- data.frame()
for (g in names(group_patterns)) {
  drop <- grepl(group_patterns[g], colnames(x_train))
  cv_g <- cv.glmnet(x_train[, !drop], y_train, alpha = 1, foldid = folds3, standardize = FALSE)
  r2_g <- val_metrics(predict(cv_g, newx = x_valid[, !drop], s = "lambda.min"))["R2"]
  drop_results <- rbind(drop_results,
                        data.frame(group = g, terms_removed = sum(drop), R2 = r2_g))
}
drop_results$change <- 100 * (drop_results$R2 - full_r2)   # percentage points

# --- Figure 7: change in validation R-squared by group ----
ggplot(drop_results, aes(x = reorder(group, change), y = change)) +
  geom_col(fill = blue, width = 0.6) +
  geom_text(aes(label = paste0(sprintf("%.1f", change), " (", terms_removed, " terms)")),
            hjust = 1.08, size = 3) +
  coord_flip() +
  expand_limits(y = -12.5) +
  labs(x = NULL, y = "Change in validation R-squared (percentage points)") +
  theme_minimal(base_size = 9)

# --- KEY NUMBERS ----
# Key numbers quoted in Part 3
cat("\n=========== PART 3: KEY NUMBERS ===========\n")
check("Training tracks (popularity > 0)", nrow(train3), "20,607")
check("Validation tracks (popularity > 0)", nrow(valid3), "5,129")
check("Predictors in design matrix", ncol(x_train), "122")
check("OLS columns (genre dummies removed)", sum(ols_cols), "117")
check("Lasso terms kept at lambda.min", n_kept["min"], "103")
check("Lasso terms kept at lambda.1se", n_kept["se1"], "29")
check("Validation RMSE: OLS", results_full["OLS", "RMSE"], "19.20")
check("Validation RMSE: lasso (lambda.min)", results_full["Lasso (lambda.min)", "RMSE"], "19.19")
check("Validation RMSE: lasso (lambda.1se)", results_full["Lasso (lambda.1se)", "RMSE"], "19.40")
check("Validation RMSE: ridge (lambda.min)", results_full["Ridge (lambda.min)", "RMSE"], "19.20")
check("Validation R-squared: lasso (%)", 100 * results_full["Lasso (lambda.min)", "R2"], "16.5")
check("CV RMSE, artist-grouped folds", cv_rmse_grouped, "19.57")
check("CV RMSE, random folds", cv_rmse_random, "19.53")
check("Fold RMSE: lowest", min(fold_rmse), "18.4")
check("Fold RMSE: highest", max(fold_rmse), "20.2")
check("Subsamples: mean R-squared, OLS (%)", 100 * small$R2[small$model == "OLS"], "11.4")
check("Subsamples: R-squared range OLS, low (%)", 100 * small$R2_min[small$model == "OLS"], "8.1")
check("Subsamples: R-squared range OLS, high (%)", 100 * small$R2_max[small$model == "OLS"], "13.8")
check("Subsamples: mean R-squared, lasso (%)", 100 * small$R2[small$model == "Lasso (lambda.min)"], "13.9")
check("Subsamples: R-squared range lasso, low (%)", 100 * small$R2_min[small$model == "Lasso (lambda.min)"], "12.0")
check("Subsamples: R-squared range lasso, high (%)", 100 * small$R2_max[small$model == "Lasso (lambda.min)"], "14.9")
check("Subsamples where lasso beats OLS", sum(shrinkage_wins$lasso), "20")
check("Subsamples where ridge beats OLS", sum(shrinkage_wins$ridge), "20")
for (g in drop_results$group)
  check(paste("3b: change in R-squared without", g), drop_results$change[drop_results$group == g],
        c("Genre and subgenre" = "-9.3", "Mood and energy" = "-1.2", "Sound texture" = "-0.6",
          "Musical structure" = "0.0", "Release year" = "-0.7")[g])


# PART 4: CLASSIFICATION ----

# --- Question 4a: data, centring, formulas, QDA fold check ----
# All tracks are used: a zero-popularity track is simply a non-hit
train4 <- train
valid4 <- valid

# Centre numeric predictors at their training means (slopes unchanged; the
# intercept becomes the log-odds of a hit for an average track)
numeric4 <- c("danceability", "energy", "valence", "loudness", "acousticness",
              "instrumentalness", "speechiness", "liveness", "tempo",
              "duration_min", "release_year")
for (v in numeric4) {
  centre <- mean(train[[v]])
  train4[[v]] <- train[[v]] - centre
  valid4[[v]] <- valid[[v]] - centre
}

# Response: numeric 0/1 for logistic regression, a factor for LDA and QDA
train4$class <- factor(train4$hit, levels = c(0, 1))
valid4$class <- factor(valid4$hit, levels = c(0, 1))

# Predictors guided by Part 3: audio features, mode, year and its square, subgenre
f_hit <- hit ~ danceability + energy + valence + loudness + acousticness +
  instrumentalness + speechiness + liveness + tempo + duration_min + mode +
  release_year + I(release_year^2) + playlist_subgenre
f_lda <- update(f_hit, class ~ .)
# QDA uses genre instead of subgenre (see text)
f_qda <- update(f_lda, . ~ . - playlist_subgenre + playlist_genre)

folds4 <- make_folds(train4$artist_id)

# QDA with subgenre: does it fit within every artist-grouped training fold?
qda_sub_fails <- sapply(1:10, function(k)
  inherits(try(qda(f_lda, data = train4[folds4 != k, ]), silent = TRUE), "try-error"))
# subgenres with no hits in the training part of each failing fold
empty_subgenres <- lapply(which(qda_sub_fails), function(k) {
  hits_k <- table(train4$playlist_subgenre[folds4 != k & train4$hit == 1])
  names(hits_k)[hits_k == 0]
})
# On the full file QDA with subgenre fits, but its probabilities are extreme
qda_sub_full <- qda(f_lda, data = train4)
qda_sub_mean_p <- mean(predict(qda_sub_full, valid4)$posterior[, "1"])

# --- Question 4a: logistic, LDA, QDA; CV thresholds; validation metrics ----
# Fit the three classifiers on the full training file
logit_fit <- glm(f_hit, data = train4, family = binomial)
lda_fit   <- lda(f_lda, data = train4)
qda_fit   <- qda(f_qda, data = train4)

# Predicted probabilities of a hit for the validation tracks
prob_valid <- data.frame(
  Logistic = predict(logit_fit, valid4, type = "response"),
  LDA      = predict(lda_fit, valid4)$posterior[, "1"],
  QDA      = predict(qda_fit, valid4)$posterior[, "1"])

# Out-of-fold probabilities from artist-grouped 10-fold CV (used to pick thresholds)
prob_cv <- data.frame(Logistic = NA, LDA = NA, QDA = NA)[rep(1, nrow(train4)), ]
for (k in 1:10) {
  tr <- train4[folds4 != k, ]
  te <- train4[folds4 == k, ]
  prob_cv$Logistic[folds4 == k] <- predict(glm(f_hit, data = tr, family = binomial), te, type = "response")
  prob_cv$LDA[folds4 == k]      <- predict(lda(f_lda, data = tr), te)$posterior[, "1"]
  prob_cv$QDA[folds4 == k]      <- predict(qda(f_qda, data = tr), te)$posterior[, "1"]
}

# Average precision: mean precision at the rank of each hit (summarises the PR curve)
pr_auc <- function(y, p) {
  y <- y[order(-p)]
  precision <- cumsum(y) / seq_along(y)
  sum(precision[y == 1]) / sum(y)
}

# Threshold for a label that wants at least half of all hits: the highest cut-off
# whose cross-validated recall is at least 50% (training folds only, no validation data)
pick_threshold <- function(p, y, target_recall = 0.5) {
  cuts <- sort(unique(p), decreasing = TRUE)
  recall <- sapply(cuts, function(t) mean(p[y == 1] >= t))
  cuts[which(recall >= target_recall)[1]]
}

y_valid4 <- valid4$hit
table5 <- data.frame()
confusion <- list()
for (m in names(prob_valid)) {
  threshold <- pick_threshold(prob_cv[[m]], train4$hit)
  predicted <- as.integer(prob_valid[[m]] >= threshold)
  confusion[[m]] <- table(Predicted = predicted, Actual = y_valid4)
  tp <- sum(predicted == 1 & y_valid4 == 1)
  precision <- tp / sum(predicted == 1)
  recall    <- tp / sum(y_valid4 == 1)
  table5 <- rbind(table5, data.frame(
    Model     = m,
    CV_AUC    = as.numeric(auc(train4$hit, prob_cv[[m]], quiet = TRUE)),
    ROC_AUC   = as.numeric(auc(y_valid4, prob_valid[[m]], quiet = TRUE)),
    Avg_prec  = pr_auc(y_valid4, prob_valid[[m]]),
    Mean_prob = mean(prob_valid[[m]]),
    Threshold = threshold,
    Precision = precision,
    Recall    = recall,
    F1        = 2 * precision * recall / (precision + recall),
    Top250    = mean(y_valid4[order(-prob_valid[[m]])][1:250])))
}

# Accuracy is uninformative with 9% hits: compare with predicting "not a hit" for every track
accuracy_no_hits  <- mean(y_valid4 == 0)
logistic_flagged  <- prob_valid$Logistic >= table5$Threshold[table5$Model == "Logistic"]
accuracy_logistic <- mean(as.integer(logistic_flagged) == y_valid4)

# --- Table 5: classifier comparison ----
# Display with models as columns
table5_show <- data.frame(
  Measure = c("CV ROC AUC (training file)", "ROC AUC", "Average precision",
              "Mean predicted probability", "Threshold", "Precision at threshold",
              "Recall at threshold", "F1 at threshold", "Precision in top 250"),
  t(table5[, -1]), row.names = NULL)
knitr::kable(table5_show, digits = 3, booktabs = TRUE, row.names = FALSE,
             col.names = c("", table5$Model),
             caption = "Hit classifiers on the validation file (5,655 tracks, 531 hits; base rate 0.094). CV ROC AUC uses artist-grouped folds in the training file. Average precision is a step-wise estimate of the area under the precision-recall curve; random ranking would score 0.094. Each threshold is the highest giving at least 50\\% recall in artist-grouped cross-validation on the training file, so the validation file played no part in choosing it.")

# --- Figure 8: ROC and precision-recall curves ----
# ROC and precision-recall curves
curves <- data.frame()
for (m in names(prob_valid)) {
  r <- roc(y_valid4, prob_valid[[m]], quiet = TRUE)
  o <- order(-prob_valid[[m]])
  curves <- rbind(curves,
    data.frame(model = m, type = "ROC", x = 1 - r$specificities, y = r$sensitivities),
    data.frame(model = m, type = "Precision-recall",
               x = cumsum(y_valid4[o]) / sum(y_valid4),
               y = cumsum(y_valid4[o]) / seq_along(o)))
}
curves$type <- factor(curves$type, levels = c("ROC", "Precision-recall"))
baseline <- data.frame(type = factor(c("ROC", "Precision-recall"), levels = levels(curves$type)),
                       intercept = c(0, mean(y_valid4)), slope = c(1, 0))

ggplot(curves, aes(x, y, colour = model)) +
  geom_abline(data = baseline, aes(intercept = intercept, slope = slope), colour = grey) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~ type) +
  scale_colour_manual(values = c(Logistic = blue, LDA = orange, QDA = "#1baf7a")) +
  labs(x = "False positive rate (ROC) / recall (PR)",
       y = "True positive rate (ROC) / precision (PR)", colour = NULL) +
  theme_minimal(base_size = 9)

# --- Table 6: logistic odds ratios ----
# Logistic regression: odds ratios per meaningful change, artist-clustered 95% CIs
b_logit  <- coef(logit_fit)
se_logit <- sqrt(diag(vcovCL(logit_fit, cluster = ~ artist_id)))
change <- c(danceability = 0.1, energy = 0.1, valence = 0.1, loudness = 1,
            acousticness = 0.1, instrumentalness = 0.1, speechiness = 0.1,
            liveness = 0.1, tempo = 10, duration_min = 1, mode = 1)
table6 <- data.frame(Change = c("+0.1", "+0.1", "+0.1", "+1 dB", "+0.1", "+0.1", "+0.1",
                                "+0.1", "+10 BPM", "+1 minute", "major vs minor"),
                     OR    = exp(b_logit[names(change)] * change),
                     Lower = exp((b_logit[names(change)] - 1.96 * se_logit[names(change)]) * change),
                     Upper = exp((b_logit[names(change)] + 1.96 * se_logit[names(change)]) * change))
rownames(table6) <- c("Danceability", "Energy", "Valence", "Loudness", "Acousticness",
                      "Instrumentalness", "Speechiness", "Liveness", "Tempo", "Duration", "Mode")
subgenre_or <- sort(exp(b_logit[grep("subgenre", names(b_logit))]))   # baseline: album rock
knitr::kable(table6, digits = 2, booktabs = TRUE,
             col.names = c("Change", "Odds ratio", "95% CI lower", "95% CI upper"),
             caption = "Logistic regression: change in the odds of a hit, holding the other predictors (including subgenre and release year) constant. Confidence intervals are artist-clustered.")

# --- Table 7: confusion matrix ----
# Confusion matrix for the logistic model at its threshold
cm <- confusion$Logistic
stopifnot(all(dim(cm) == c(2, 2)))      # all four cells present
table7 <- data.frame(Actual = c("Hit", "Not a hit"),
                     Predicted_hit = c(cm["1", "1"], cm["1", "0"]),
                     Predicted_not = c(cm["0", "1"], cm["0", "0"]))
knitr::kable(table7, booktabs = TRUE, row.names = FALSE,
             col.names = c("Actual", "Predicted hit", "Predicted not a hit"),
             caption = paste0("Confusion matrix for logistic regression on the validation file at threshold ",
                              round(table5$Threshold[table5$Model == "Logistic"], 2)))

# --- Table A3 (appendix): spread of predictors within each class ----
# Spread of the numeric predictors among hits and other tracks
spread <- sapply(numeric4, function(v)
  c(Hits = sd(train[[v]][train$hit == 1]), Others = sd(train[[v]][train$hit == 0])))
tableA3 <- data.frame(t(spread))
tableA3$Ratio <- tableA3$Hits / tableA3$Others
cor_hits   <- cor(train[train$hit == 1, numeric4])
cor_others <- cor(train[train$hit == 0, numeric4])
max_cor_gap <- max(abs(cor_hits - cor_others))
knitr::kable(tableA3, digits = 3, booktabs = TRUE,
             col.names = c("SD among hits", "SD among other tracks", "Ratio"),
             caption = paste0("Spread of the numeric predictors within each class (training file). Correlations between predictors differ between the classes by at most ", sprintf("%.2f", max_cor_gap), "."))

# --- Question 4b: case-weighted logistic regression and intercept correction ----
# Case weights that make hits and non-hits count equally: n / (2 x class size)
n_all  <- nrow(train4)
n_hit  <- sum(train4$hit == 1)
n_non  <- n_all - n_hit
train4$w <- ifelse(train4$hit == 1, n_all / (2 * n_hit), n_all / (2 * n_non))

# Weighted logistic regression (quasibinomial accepts non-integer weights)
logit_w <- glm(f_hit, data = train4, family = quasibinomial, weights = w)

# Compare coefficients
coef_compare <- data.frame(Unweighted = coef(logit_fit), Weighted = coef(logit_w))
coef_compare$Change <- coef_compare$Weighted - coef_compare$Unweighted
coef_compare$Change_SE <- coef_compare$Change / sqrt(diag(vcov(logit_fit)))[rownames(coef_compare)]
intercept_shift <- coef_compare["(Intercept)", "Change"]
max_slope_shift <- max(abs(coef_compare$Change_SE[-1]))     # in standard errors

# Average predicted probability on the validation file
eta_w <- predict(logit_w, valid4, type = "link")
correction <- log(n_non / n_hit)
mean_prob <- c(unweighted = mean(prob_valid$Logistic),
               weighted   = mean(plogis(eta_w)),
               corrected  = mean(plogis(eta_w - correction)),
               actual     = mean(y_valid4))
auc_weighted <- as.numeric(auc(y_valid4, plogis(eta_w), quiet = TRUE))

# Decisions at a fixed 0.5 cut-off: weighting moves the decision, not the ranking
at_half <- function(p) {
  flagged <- p >= 0.5
  c(Flagged   = sum(flagged),
    Recall    = sum(flagged & y_valid4 == 1) / sum(y_valid4 == 1),
    Precision = sum(flagged & y_valid4 == 1) / sum(flagged))
}

# --- Table 8: calibration and ranking before and after weighting ----
# Calibration, ranking and decisions before and after weighting
table8 <- data.frame(
  Model = c("Unweighted", "Weighted", "Weighted, intercept corrected", "Actual hit share"),
  Mean_prob = mean_prob[c("unweighted", "weighted", "corrected", "actual")],
  ROC_AUC = c(table5$ROC_AUC[table5$Model == "Logistic"], auc_weighted, auc_weighted, NA),
  rbind(at_half(prob_valid$Logistic), at_half(plogis(eta_w)),
        at_half(plogis(eta_w - correction)), NA))
options(knitr.kable.NA = "")
knitr::kable(table8, digits = c(0, 3, 3, 0, 3, 3), booktabs = TRUE, row.names = FALSE,
             col.names = c("Logistic regression", "Mean predicted probability", "ROC AUC",
                           "Flagged at 0.5", "Recall at 0.5", "Precision at 0.5"),
             caption = "Effect of balancing case weights on the validation file. The correction subtracts log(20,596 / 2,104) = 2.28 from the weighted intercept. The last three columns use a fixed cut-off of 0.5.")

# --- Table A4 (appendix): coefficients with and without weights ----
knitr::kable(coef_compare[1:14, ], digits = 3, booktabs = TRUE,
             col.names = c("Unweighted", "Weighted", "Change", "Change / SE"),
             caption = paste0("Logistic regression coefficients without and with balancing case weights (numeric predictors centred; subgenre coefficients not shown). Change / SE divides the change by the unweighted standard error; across all slopes, including subgenre, its largest absolute value is ", sprintf("%.2f", max_slope_shift), "."))

# --- KEY NUMBERS ----
# Key numbers quoted in Part 4
cat("\n=========== PART 4: KEY NUMBERS ===========\n")
check("QDA with subgenre: failed folds", sum(qda_sub_fails), "1")
cat("  Subgenre with no hits in the failing fold:", unlist(empty_subgenres), "  (report: new jack swing)\n")
check("QDA with subgenre: mean predicted probability", qda_sub_mean_p, "0.45")
check("ROC AUC: logistic", table5$ROC_AUC[table5$Model == "Logistic"], "0.805")
check("ROC AUC: LDA", table5$ROC_AUC[table5$Model == "LDA"], "0.796")
check("ROC AUC: QDA", table5$ROC_AUC[table5$Model == "QDA"], "0.765")
check("Average precision: logistic", table5$Avg_prec[table5$Model == "Logistic"], "0.32")
check("Average precision: LDA", table5$Avg_prec[table5$Model == "LDA"], "0.33")
check("Average precision: QDA", table5$Avg_prec[table5$Model == "QDA"], "0.20")
check("QDA mean predicted probability", table5$Mean_prob[table5$Model == "QDA"], "0.30")
check("Threshold (logistic)", table5$Threshold[table5$Model == "Logistic"], "0.18")
check("Precision (logistic)", table5$Precision[table5$Model == "Logistic"], "0.28")
check("Recall (logistic)", table5$Recall[table5$Model == "Logistic"], "0.55")
check("F1 (logistic)", table5$F1[table5$Model == "Logistic"], "0.37")
check("Tracks flagged", sum(confusion$Logistic["1", ]), "1,057")
check("Accuracy: predict no hits (%)", 100 * accuracy_no_hits, "90.6")
check("Accuracy: logistic at threshold (%)", 100 * accuracy_logistic, "82.2")
check("Hits caught", confusion$Logistic["1", "1"], "292")
check("Precision among top 250", table5$Top250[table5$Model == "Logistic"], "0.43")
check("OR energy (+0.1)", table6["Energy", "OR"], "0.75 (25% lower odds)")
check("OR instrumentalness (+0.1)", table6["Instrumentalness", "OR"], "0.79 (21% lower odds)")
check("OR loudness (+1 dB)", table6["Loudness", "OR"], "1.23 (23% higher odds)")
check("OR post-teen pop vs album rock", subgenre_or["playlist_subgenrepost-teen pop"], "3.8")
check("SD ratio hits/others: instrumentalness", tableA3["instrumentalness", "Ratio"], "0.38")
check("SD ratio hits/others: duration", tableA3["duration_min", "Ratio"], "0.80")
check("4b: weight for hits", unique(train4$w[train4$hit == 1]), "5.39")
check("4b: weight for other tracks", unique(train4$w[train4$hit == 0]), "0.55")
check("4b: intercept shift", intercept_shift, "2.20")
check("4b: theoretical correction log(n0/n1)", correction, "2.28")
check("4b: largest slope change, in standard errors", max_slope_shift, "below 1.6")
check("4b: mean probability, unweighted (%)", 100 * mean_prob["unweighted"], "9.8")
check("4b: mean probability, weighted (%)", 100 * mean_prob["weighted"], "40.2")
check("4b: mean probability, corrected (%)", 100 * mean_prob["corrected"], "9.8")
check("4b: actual validation hit share (%)", 100 * mean_prob["actual"], "9.4")
check("4b: ROC AUC after weighting", auc_weighted, "0.804")
check("4b: recall at 0.5, unweighted (%)", 100 * table8$Recall[1], "3")
check("4b: recall at 0.5, weighted (%)", 100 * table8$Recall[2], "80")
check("4b: precision at 0.5, unweighted (%)", 100 * table8$Precision[1], "57")
check("4b: precision at 0.5, weighted (%)", 100 * table8$Precision[2], "19")


# =============================================================================
# PART 5: THEORY, INTERACTIONS AND INSIGHTS ----
# =============================================================================

# --- Question 5a, idea 1: distance from the genre average ----
# Idea 1: is there a best level of distinctiveness?
# Distance of each track from its genre's average sound (nine standardised audio features)
audio9 <- c("danceability", "energy", "valence", "loudness", "acousticness",
            "instrumentalness", "speechiness", "liveness", "tempo")
z <- scale(train[, audio9])                        # training means and SDs
genre_mean <- aggregate(as.data.frame(z), by = list(genre = train$playlist_genre), FUN = mean)
own_genre_mean <- as.matrix(genre_mean[match(train$playlist_genre, genre_mean$genre), -1])
train4$distance <- sqrt(rowSums((z - own_genre_mean)^2))

# Add the distance and its square to the Part 4 logistic regression
logit_dist <- update(logit_fit, . ~ . + distance + I(distance^2))
lr_dist <- anova(logit_fit, logit_dist, test = "Chisq")
wald_dist <- waldtest(logit_fit, logit_dist, test = "Chisq",
                      vcov = vcovCL(logit_dist, cluster = ~ artist_id))

# Turning point of the fitted quadratic in distance
b_dist <- coef(logit_dist)
dist_turning <- -b_dist["distance"] / (2 * b_dist["I(distance^2)"])

# Raw hit share in each tenth of distance
dist_decile <- train4 %>%
  mutate(decile = ntile(distance, 10)) %>%
  group_by(decile) %>%
  summarise(distance = median(distance), hit_share = mean(hit))

# --- Question 5a, idea 2: energy x genre interaction ----
# Idea 2: does the effect of energy depend on genre?
logit_energy <- update(logit_fit, . ~ . + energy:playlist_genre)
lr_energy <- anova(logit_fit, logit_energy, test = "Chisq")
wald_energy <- waldtest(logit_fit, logit_energy, test = "Chisq",
                        vcov = vcovCL(logit_energy, cluster = ~ artist_id))

# Odds ratio for +0.1 energy in each genre
energy_or <- function(model) {
  b <- coef(model)
  genres <- levels(train4$playlist_genre)
  slope <- sapply(genres, function(g)
    b["energy"] + ifelse(g == "pop", 0, b[paste0("energy:playlist_genre", g)]))
  setNames(exp(0.1 * slope), genres)
}
energy_or_all <- energy_or(logit_energy)

# Typical values for the plots: numeric predictors at their medians, major key,
# most common subgenre (overall for Figure 9a, within each genre for Figure 9b)
most_common <- function(x) names(which.max(table(droplevels(x))))
typical5 <- train4[1, ]
for (v in numeric4) typical5[[v]] <- median(train4[[v]])
typical5$mode <- 1
typical5$playlist_subgenre <- factor(most_common(train4$playlist_subgenre),
                                     levels = levels(train4$playlist_subgenre))
typical5$playlist_genre <- train4$playlist_genre[match(typical5$playlist_subgenre,
                                                       train4$playlist_subgenre)]
typical_subgenre <- sapply(levels(train4$playlist_genre), function(g)
  most_common(train4$playlist_subgenre[train4$playlist_genre == g]))

# --- Table 9: tests of the two ideas ----
table9 <- data.frame(
  Idea = c("Best level of distinctiveness", "Effect of energy depends on genre"),
  Terms_added = c("distance + distance squared", "energy x genre (5 terms)"),
  LR_chi2 = c(lr_dist$Deviance[2], lr_energy$Deviance[2]),
  df = c(lr_dist$Df[2], lr_energy$Df[2]),
  p_LR = c(lr_dist$`Pr(>Chi)`[2], lr_energy$`Pr(>Chi)`[2]),
  p_clustered = c(wald_dist$`Pr(>Chisq)`[2], wald_energy$`Pr(>Chisq)`[2]))
table9$p_LR <- show_p(table9$p_LR)
table9$p_clustered <- show_p(table9$p_clustered)
knitr::kable(table9, digits = 1, booktabs = TRUE, row.names = FALSE,
             col.names = c("Idea", "Terms added", "LR chi-squared", "df", "p (LR test)",
                           "p (artist-clustered Wald)"),
             caption = "Testing two ideas from the theoretical background by adding terms to the Part 4 logistic regression (training file, 22,700 tracks)")

# --- Figure 9: fitted probability curves ----
# (a) Distance, with an artist-clustered 95% band computed on the log-odds scale
dist_grid <- typical5[rep(1, 50), ]
dist_grid$distance <- seq(min(train4$distance), quantile(train4$distance, 0.99),
                          length.out = 50)
X_dist <- model.matrix(delete.response(terms(logit_dist)), data = dist_grid)
stopifnot(identical(colnames(X_dist), names(coef(logit_dist))))
eta_dist <- drop(X_dist %*% coef(logit_dist))
se_dist  <- sqrt(rowSums((X_dist %*% vcovCL(logit_dist, cluster = ~ artist_id)) * X_dist))
dist_grid$prob  <- plogis(eta_dist)
dist_grid$lower <- plogis(eta_dist - 1.96 * se_dist)
dist_grid$upper <- plogis(eta_dist + 1.96 * se_dist)

ggplot(dist_grid, aes(x = distance)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#cde2fb") +
  geom_line(aes(y = prob), colour = blue, linewidth = 0.8) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "(a) Distinctiveness", x = "Distance from genre average (SD units)",
       y = "Probability of a hit")

# (b) Energy in each genre
energy_grid <- seq(0.3, 1, by = 0.05)
energy_fit <- data.frame()
for (g in levels(train4$playlist_genre)) {
  new <- typical5[rep(1, length(energy_grid)), ]
  new$playlist_genre    <- factor(g, levels = levels(train4$playlist_genre))
  new$playlist_subgenre <- factor(typical_subgenre[g], levels = levels(train4$playlist_subgenre))
  new$energy <- energy_grid - mean(train$energy)          # energy is centred in the model
  energy_fit <- rbind(energy_fit, data.frame(genre = g, energy = energy_grid,
                                             prob = predict(logit_energy, new, type = "response")))
}
ggplot(energy_fit, aes(energy, prob, colour = genre)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(pop = "#2a78d6", edm = "#eb6834", latin = "#1baf7a",
                                 "r&b" = "#eda100", rap = "#e87ba4", rock = "#008300")) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "(b) Energy by genre", x = "Energy", y = "Probability of a hit", colour = NULL)

# --- Question 5b: energy finding before and from 2017 (Table 10) ----
# Does the energy finding hold before 2017 and from 2017?
period_check <- data.frame()
period_or <- list()
for (p in c("Before 2017", "2017 onwards")) {
  keep <- if (p == "Before 2017") train$release_year < 2017 else train$release_year >= 2017
  d <- train4[keep, ]
  d$playlist_subgenre <- droplevels(d$playlist_subgenre)
  base_p   <- glm(f_hit, data = d, family = binomial)
  energy_p <- update(base_p, . ~ . + energy:playlist_genre)
  lr <- anova(base_p, energy_p, test = "Chisq")
  wald <- waldtest(base_p, energy_p, test = "Chisq",
                   vcov = vcovCL(energy_p, cluster = ~ artist_id))
  period_or[[p]] <- energy_or(energy_p)
  period_check <- rbind(period_check, data.frame(
    Period = p, Tracks = nrow(d), Hits = sum(d$hit),
    OR_energy = exp(0.1 * coef(base_p)["energy"]),          # model without the interaction
    p_LR = lr$`Pr(>Chi)`[2], p_clustered = wald$`Pr(>Chisq)`[2]))
}
table10 <- cbind(period_check, do.call(rbind, period_or))
table10$p_LR <- show_p(table10$p_LR)
table10$p_clustered <- show_p(table10$p_clustered)
knitr::kable(table10, digits = 2, booktabs = TRUE, row.names = FALSE,
             col.names = c("Period", "Tracks", "Hits", "OR (+0.1 energy)", "p (LR)",
                           "p (clustered)", "pop", "edm", "latin", "r&b", "rap", "rock"),
             caption = "The energy finding by release period. OR = odds ratio for 0.1 more energy, from the model without the interaction (column 4) and within each genre from the model with it (last six columns). The p-values test the interaction.")

# --- KEY NUMBERS ----
# Key numbers quoted in Part 5
cat("\n=========== PART 5: KEY NUMBERS ===========\n")
check("Idea 1: LR chi-squared", lr_dist$Deviance[2], "8.4")
check("Idea 1: LR p-value", lr_dist$`Pr(>Chi)`[2], "0.015")
check("Idea 1: clustered p-value", wald_dist$`Pr(>Chisq)`[2], "0.09")
check("Idea 1: squared-distance coefficient (sign)", coef(logit_dist)["I(distance^2)"], "positive")
check("Idea 1: hit share, most typical tenth (%)", 100 * dist_decile$hit_share[1], "11.1")
check("Idea 1: hit share, most distinctive tenth (%)", 100 * dist_decile$hit_share[10], "6.4")
check("Idea 1: turning point of the fitted curve", dist_turning, "near 2.5 (a trough)")
check("Idea 1: share of tracks beyond distance 4 (%)", 100 * mean(train4$distance > 4), "10")
check("Idea 2: LR chi-squared", lr_energy$Deviance[2], "25.0")
check("Idea 2: LR p-value", lr_energy$`Pr(>Chi)`[2], "< 0.001")
check("Idea 2: clustered p-value", wald_energy$`Pr(>Chisq)`[2], "0.02")
check("Idea 2: OR (+0.1 energy) in pop", energy_or_all["pop"], "0.70 (about 30% lower)")
check("Idea 2: OR (+0.1 energy) in r&b", energy_or_all["r&b"], "0.69 (about 30% lower)")
check("Idea 2: OR (+0.1 energy) in rock", energy_or_all["rock"], "0.84 (16% lower)")
check("5b: OR energy before 2017", table10$OR_energy[1], "0.78")
check("5b: OR energy from 2017", table10$OR_energy[2], "0.74")
check("5b: interaction p before 2017", period_check$p_LR[1], "< 0.001")
check("5b: interaction p from 2017", period_check$p_LR[2], "0.11")
check("5b: clustered interaction p before 2017", period_check$p_clustered[1], "< 0.001")
check("5b: clustered interaction p from 2017", period_check$p_clustered[2], "0.26")
check("5b: OR rock from 2017", table10$rock[2], "0.59 (steepest)")
check("Advice: top-250 hit rate / base rate", table5$Top250[1] / mean(y_valid4), "4.6")
check("Advice: non-hits flagged per hit",
      confusion$Logistic["1", "0"] / confusion$Logistic["1", "1"], "2.6")
check("Conclusion: validation R-squared (%)", 100 * results_full["Lasso (lambda.min)", "R2"], "about 16")


sessionInfo()
