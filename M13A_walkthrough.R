# =====================================================================
# M13A: Hypothesis Testing -- textbook walkthrough
# https://spencergreenhalgh.com/ict_lis_661_textbook_2025_fall/_book/m13-hypothesis-testing
#
# Open Rclasstemplate_ALWAYS_OPEN_ME.Rproj first.
# Run line by line (Ctrl+Enter) or all at once (Ctrl+Shift+S).
# Plots show in the Plots pane and are also saved to m13a_plots/.
# Nothing is removed from the environment. Where this chapter reuses a
# name from M12A, a copy is kept first (lines marked "# keep:").
# =====================================================================

status <- function(msg, state = "WORKING") {
  cat("\n####################################################\n")
  cat("#### STATUS:", state, "--", msg, "\n")
  cat("####################################################\n\n")
  flush.console()
}

dir.create("m13a_plots", showWarnings = FALSE)
show <- function(p, name) {
  print(p)
  ggplot2::ggsave(file.path("m13a_plots", paste0(name, ".png")), p,
                  width = 8, height = 5, dpi = 100, bg = "white")
  invisible(p)
}

# ---------------------------------------------------------------------
# Needed packages
# ---------------------------------------------------------------------
status("Loading packages")
library(tidyverse)
library(moderndive)
library(infer)
library(nycflights23)
library(ggplot2movies)

set.seed(76)   # so the permutations and bootstraps are the same each run

# keep: M12A objects this chapter reuses the names of
if (exists("bootstrap_means")) bootstrap_means_m12a <- bootstrap_means
if (exists("percentile_ci"))   percentile_ci_m12a   <- percentile_ci

# =====================================================================
# 39.1 Tying confidence intervals to hypothesis testing
# 39.1.1 The one-sample hypothesis test for the population mean
# H0: mu = 3.6 grams   vs.   HA: mu != 3.6 grams
# =====================================================================
status("39.1.1 Theory-based one-sample t-test (mu = 3.6)")
almonds_sample_100

almonds_sample_100 |>
  summarize(sample_mean = mean(weight),
            sample_sd = sd(weight))

almonds_sample_100 |>
  summarize(x_bar = mean(weight),
            s = sd(weight),
            n = length(weight),
            t = (x_bar - 3.6) / (s / sqrt(n)))

2 * pt(q = -2.26, df = 100 - 1)

status("39.1.1 Simulation-based one-sample test (null-shifted bootstrap)")
null_dist <- almonds_sample_100 |>
  specify(response = weight) |>
  hypothesize(null = "point", mu = 3.6) |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "mean")

x_bar_almonds <- almonds_sample_100 |>
  summarize(sample_mean = mean(weight)) |>
  select(sample_mean)
null_dist |>
  get_p_value(obs_stat = x_bar_almonds, direction = "two-sided")

# =====================================================================
# 39.1.2 Hypothesis tests and confidence intervals
# =====================================================================
status("39.1.2 The matching 95% confidence intervals")
almonds_sample_100 |>
  summarize(lower_bound = mean(weight) - 1.98 * sd(weight) / sqrt(length(weight)),
            upper_bound = mean(weight) + 1.98 * sd(weight) / sqrt(length(weight)))

bootstrap_means <- almonds_sample_100 |>
  specify(response = weight) |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "mean")

bootstrap_means |>
  get_confidence_interval(level = 0.95, type = "percentile")

# =====================================================================
# 39.2 Music popularity activity
# 39.2.1 Is metal music more popular than deep house music?
# =====================================================================
status("39.2.1 Metal vs. deep house: the data")
spotify_metal_deephouse <- spotify_by_genre |>
  filter(track_genre %in% c("metal", "deep-house")) |>
  select(track_genre, artists, track_name, popularity, popular_or_not)

spotify_metal_deephouse |>
  group_by(track_genre, popular_or_not) |>
  sample_n(size = 3)

show(
  ggplot(spotify_metal_deephouse, aes(x = track_genre, fill = popular_or_not)) +
    geom_bar() +
    labs(x = "Genre of track"),
  "39-02_genre_by_popularity"
)

spotify_metal_deephouse |>
  group_by(track_genre, popular_or_not) |>
  tally() # Same as summarize(n = n())

# =====================================================================
# 39.2.2 Shuffling once
# =====================================================================
status("39.2.2 One shuffle of the popularity labels")
spotify_52_original |>
  select(-track_id) |>
  head(10)

spotify_52_shuffled |>
  select(-track_id) |>
  head(10)

show(
  ggplot(spotify_52_shuffled, aes(x = track_genre, fill = popular_or_not)) +
    geom_bar() +
    labs(x = "Genre of track"),
  "39-05_shuffled_genre_by_popularity"
)

spotify_52_shuffled |>
  group_by(track_genre, popular_or_not) |>
  tally()

# =====================================================================
# 39.4 Conducting hypothesis tests
# 39.4.1 infer package workflow
# H0: p_metal - p_deephouse = 0   vs.   HA: p_metal - p_deephouse > 0
# =====================================================================
status("39.4.1 infer: specify, hypothesize, generate, calculate")
spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular")

spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  hypothesize(null = "independence")

spotify_generate <- spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute")
nrow(spotify_generate)

null_distribution <- spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "diff in props", order = c("metal", "deep-house"))
null_distribution

obs_diff_prop <- spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  calculate(stat = "diff in props", order = c("metal", "deep-house"))
obs_diff_prop

spotify_metal_deephouse |>
  observe(formula = popular_or_not ~ track_genre,
          success = "popular",
          stat = "diff in props",
          order = c("metal", "deep-house"))

status("39.4.1 Visualize and get the p-value")
show(visualize(null_distribution, bins = 25), "39-08_null_distribution")

show(
  visualize(null_distribution, bins = 25) +
    shade_p_value(obs_stat = obs_diff_prop, direction = "right"),
  "39-09_null_distribution_p_value"
)

null_distribution |>
  get_p_value(obs_stat = obs_diff_prop, direction = "right")

# =====================================================================
# 39.4.2 Comparison with confidence intervals
# =====================================================================
status("39.4.2 The same question as a 90% confidence interval")
null_distribution_first <- null_distribution   # keep: first permutation run

null_distribution <- spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "diff in props", order = c("metal", "deep-house"))

bootstrap_distribution <- spotify_metal_deephouse |>
  specify(formula = popular_or_not ~ track_genre, success = "popular") |>
  # Change 1 - Remove hypothesize():
  # hypothesize(null = "independence") |>
  # Change 2 - Switch type from "permute" to "bootstrap":
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("metal", "deep-house"))

percentile_ci <- bootstrap_distribution |>
  get_confidence_interval(level = 0.90, type = "percentile")
percentile_ci

show(
  visualize(bootstrap_distribution) +
    shade_confidence_interval(endpoints = percentile_ci),
  "39-10_bootstrap_90_ci"
)

# =====================================================================
# 39.6 Case study: are action or romance movies rated higher?
# 39.6.1 IMDb ratings data
# =====================================================================
status("39.6.1 IMDb ratings: action vs. romance")
movies

movies_sample

show(
  ggplot(data = movies_sample, aes(x = genre, y = rating)) +
    geom_boxplot() +
    labs(y = "IMDb rating"),
  "39-14_rating_by_genre"
)

movies_sample |>
  group_by(genre) |>
  summarize(n = n(), mean_rating = mean(rating), std_dev = sd(rating))

# =====================================================================
# 39.6.3 Conducting the hypothesis test
# H0: mu_action - mu_romance = 0   vs.   HA: mu_action - mu_romance != 0
# =====================================================================
status("39.6.3 Permutation test for the difference in mean ratings")
movies_sample |>
  specify(formula = rating ~ genre)

movies_sample |>
  specify(formula = rating ~ genre) |>
  hypothesize(null = "independence")

# The book opens these permutations in RStudio's viewer with View().
# They are saved first so the result stays in the environment.
movies_generate <- movies_sample |>
  specify(formula = rating ~ genre) |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute")
if (interactive()) View(movies_generate)

null_distribution_movies <- movies_sample |>
  specify(formula = rating ~ genre) |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "diff in means", order = c("Action", "Romance"))
null_distribution_movies

obs_diff_means <- movies_sample |>
  specify(formula = rating ~ genre) |>
  calculate(stat = "diff in means", order = c("Action", "Romance"))
obs_diff_means

show(
  visualize(null_distribution_movies, bins = 10) +
    shade_p_value(obs_stat = obs_diff_means, direction = "both"),
  "39-15_movies_null_two_sided_p_value"
)

null_distribution_movies |>
  get_p_value(obs_stat = obs_diff_means, direction = "both")

# =====================================================================
# 39.7 Summary and final remarks
# 39.7.1 Theory-based approach for two-sample hypothesis tests
# =====================================================================
status("39.7.1 Theory-based Welch t-test")
movies_sample |>
  group_by(genre) |>
  summarize(n = n(), mean_rating = mean(rating), std_dev = sd(rating))

movies_sample |>
  t_test(formula = rating ~ genre,
         order = c("Action", "Romance"),
         alternative = "two-sided")

# =====================================================================
# 39.7.2 When inference is not needed
# =====================================================================
status("39.7.2 Hawaiian vs. Alaska Airlines air time")
flights_sample <- flights |>
  filter(carrier %in% c("HA", "AS"))

show(
  ggplot(data = flights_sample, mapping = aes(x = carrier, y = air_time)) +
    geom_boxplot() +
    labs(x = "Carrier", y = "Air Time"),
  "39-16_air_time_by_carrier"
)

flights_sample |>
  group_by(carrier, dest) |>
  summarize(n = n(), mean_time = mean(air_time, na.rm = TRUE), .groups = "keep")

status(paste("M13A walkthrough complete.", length(list.files("m13a_plots")),
             "plots saved in m13a_plots/."), state = "DONE")
