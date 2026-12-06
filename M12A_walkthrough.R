# =====================================================================
# M12A: Confidence Intervals -- textbook walkthrough
# https://spencergreenhalgh.com/ict_lis_661_textbook_2025_fall/_book/confidence-intervals
#
# Open Rclasstemplate_ALWAYS_OPEN_ME.Rproj first.
# Run line by line (Ctrl+Enter) or all at once (Ctrl+Shift+S).
# Plots show in the Plots pane and are also saved to m12a_plots/.
# Nothing is removed from the environment. Where the book reuses a name,
# a copy is kept first (lines marked "# keep:") so every result survives.
# =====================================================================

status <- function(msg, state = "WORKING") {
  cat("\n####################################################\n")
  cat("#### STATUS:", state, "--", msg, "\n")
  cat("####################################################\n\n")
  flush.console()
}

dir.create("m12a_plots", showWarnings = FALSE)
show <- function(p, name) {
  print(p)
  ggplot2::ggsave(file.path("m12a_plots", paste0(name, ".png")), p,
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

set.seed(76)   # so the bootstrap samples below are the same each run

# =====================================================================
# 36.1 Tying the sampling distribution to estimation
# =====================================================================
status("36.1 One sample of 100 almonds and its sample mean")
almonds_sample_100

almonds_sample_100 |>
  summarize(sample_mean = mean(weight))

# =====================================================================
# 36.1.1 Revisiting the almond activity for estimation
# =====================================================================
status("36.1.1 Population parameters vs. sample statistics")
almonds_bowl |>
  summarize(population_mean = mean(weight),
            population_sd = pop_sd(weight))

mu <- mean(almonds_bowl$weight)
mu

sigma <- pop_sd(almonds_bowl$weight)
sigma

almonds_sample_100 |>
  summarize(mean_weight = mean(weight),
            sd_weight = sd(weight),
            sample_size = n())

# =====================================================================
# 36.1.3 The confidence interval (known sigma, 95%)
# =====================================================================
status("36.1.3 95% confidence interval using sigma")
almonds_sample_100 |>
  summarize(
    sample_mean = mean(weight),
    lower_bound = mean(weight) - 1.96 * sigma / sqrt(length(weight)),
    upper_bound = mean(weight) + 1.96 * sigma / sqrt(length(weight))
  )

# =====================================================================
# 36.1.4 The t distribution (sigma unknown, use the sample sd)
# =====================================================================
status("36.1.4 95% confidence interval using the t distribution")
almonds_sample_100 |>
  summarize(sample_mean = mean(weight), sample_sd = sd(weight))

almonds_sample_100 |>
  summarize(sample_mean = mean(weight), sample_sd = sd(weight),
            lower_bound = mean(weight) - 1.98 * sd(weight) / sqrt(length(weight)),
            upper_bound = mean(weight) + 1.98 * sd(weight) / sqrt(length(weight)))

# =====================================================================
# 36.1.5 Interpreting confidence intervals: other confidence levels
# =====================================================================
status("36.1.5 Critical values for 95%, 90% and 80% levels")
qnorm(0.025)
qnorm(0.975)
qnorm(0.95)

almonds_sample_100 |>
  summarize(sample_mean = mean(weight),
            lower_bound = mean(weight) - qnorm(0.95) * sigma / sqrt(length(weight)),
            upper_bound = mean(weight) + qnorm(0.95) * sigma / sqrt(length(weight)))

qnorm(0.9)

# =====================================================================
# 36.2 Estimation with the bootstrap
# 36.2.1 Bootstrap samples: revisiting the almond activity
# =====================================================================
status("36.2.1 One bootstrap resample")
almonds_sample_100

almonds_sample_100 <- almonds_sample_100 |>
  ungroup() |>
  select(-replicate)
almonds_sample_100

boot_sample <- almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1)
boot_sample

boot_sample |>
  summarize(mean_weight = mean(weight))

show(
  ggplot(boot_sample, aes(x = weight)) +
    geom_histogram(binwidth = 0.1, color = "white") +
    labs(title = "Resample of 100 weights"),
  "36-12a_resample_100_weights"
)

show(
  ggplot(almonds_sample_100, aes(x = weight)) +
    geom_histogram(binwidth = 0.1, color = "white") +
    labs(title = "Original sample of 100 weights"),
  "36-12b_original_sample_100_weights"
)

status("36.2.1 Thirty-five bootstrap resamples")
bootstrap_samples_35 <- almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 35)
bootstrap_samples_35

boot_means <- bootstrap_samples_35 |>
  summarize(mean_weight = mean(weight))
boot_means
boot_means_35 <- boot_means   # keep: 35-resample version

show(
  ggplot(boot_means, aes(x = mean_weight)) +
    geom_histogram(binwidth = 0.01, color = "white") +
    labs(x = "sample mean weight in grams"),
  "36-13_boot_means_35"
)

status("36.2.1 One thousand bootstrap resamples")
# Retrieve 1000 bootstrap samples
bootstrap_samples <- almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000)

# Compute sample means from the bootstrap samples
boot_means <- bootstrap_samples |>
  summarize(mean_weight = mean(weight))

boot_means <- almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000) |>
  summarize(mean_weight = mean(weight))
boot_means

show(
  ggplot(boot_means, aes(x = mean_weight)) +
    geom_histogram(binwidth = 0.01, color = "white") +
    labs(x = "sample mean weight in grams"),
  "36-14_boot_means_1000"
)

boot_means |>
  summarize(mean_of_means = mean(mean_weight),
            sd_of_means = sd(mean_weight))

# =====================================================================
# 36.2.2 Confidence intervals and the bootstrap: original workflow
# =====================================================================
status("36.2.2 Original bootstrap workflow")
almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000)

almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000) |>
  summarize(mean_weight = mean(weight))

# =====================================================================
# 36.2.3 The infer package workflow
# =====================================================================
status("36.2.3 infer: specify, generate, calculate")
almonds_sample_100 |>
  summarize(stat = mean(weight))

almonds_sample_100 |>
  specify(response = weight) |>
  calculate(stat = "mean")

almonds_sample_100 |>
  specify(response = weight)

almonds_sample_100 |>
  specify(formula = weight ~ NULL)

almonds_sample_100 |>
  specify(response = weight) |>
  generate(reps = 1000, type = "bootstrap")

# The book shows these two side by side; here they run one after the other.
# infer workflow:
almonds_sample_100 |>
  specify(response = weight) |>
  generate(reps = 1000)
# Original workflow:
almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000)

bootstrap_means <- almonds_sample_100 |>
  specify(response = weight) |>
  generate(reps = 1000) |>
  calculate(stat = "mean")
bootstrap_means

# infer's calculate() vs. the original summarize():
almonds_sample_100 |>
  specify(response = weight) |>
  generate(reps = 1000) |>
  calculate(stat = "mean")
almonds_sample_100 |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000) |>
  summarize(stat = mean(weight))

show(visualize(bootstrap_means), "36-19a_visualize_bootstrap_means")

show(
  ggplot(bootstrap_means, aes(x = stat)) +
    geom_histogram(),
  "36-19b_ggplot_bootstrap_means"
)

# =====================================================================
# 36.2.4 Confidence intervals using bootstrap samples with infer
# =====================================================================
status("36.2.4 Percentile method")
bootstrap_means

percentile_ci <- bootstrap_means |>
  get_confidence_interval(level = 0.95, type = "percentile")
percentile_ci

show(
  visualize(bootstrap_means) +
    shade_confidence_interval(endpoints = percentile_ci),
  "36-21a_percentile_ci"
)

show(
  visualize(bootstrap_means) +
    shade_ci(endpoints = percentile_ci, color = "hotpink", fill = "khaki"),
  "36-21b_percentile_ci_custom_colors"
)

status("36.2.4 Standard error method")
SE_boot <- bootstrap_means |>
  summarize(SE = sd(stat)) |>
  pull(SE)
SE_boot

almonds_sample_100 |>
  summarize(lower_bound = mean(weight) - 1.96 * SE_boot,
            upper_bound = mean(weight) + 1.96 * SE_boot)

x_bar <- almonds_sample_100 |>
  specify(response = weight) |>
  calculate(stat = "mean")
x_bar

standard_error_ci <- bootstrap_means |>
  get_confidence_interval(type = "se", point_estimate = x_bar, level = 0.95)
standard_error_ci

show(
  visualize(bootstrap_means) +
    shade_confidence_interval(endpoints = standard_error_ci),
  "36-22_standard_error_ci"
)

# =====================================================================
# 36.3 Case study: is yawning contagious?
# 36.3.1 Mythbusters study data
# =====================================================================
status("36.3.1 Mythbusters yawning data")
mythbusters_yawn

mythbusters_yawn |>
  group_by(group, yawn) |>
  summarize(count = n(), .groups = "keep")

# =====================================================================
# 36.3.3 Constructing the confidence interval
# =====================================================================
status("36.3.3 Bootstrap distribution of the difference in proportions")
# The book shows this errors without a success level; try() lets the
# script continue past the error.
try(
  mythbusters_yawn |>
    specify(formula = yawn ~ group)
)

mythbusters_yawn |>
  specify(formula = yawn ~ group, success = "yes")

first_six_rows <- head(mythbusters_yawn)
first_six_rows

first_six_rows |>
  sample_n(size = 6, replace = TRUE)

mythbusters_yawn |>
  specify(formula = yawn ~ group, success = "yes") |>
  generate(reps = 1000, type = "bootstrap")

# No order given: infer warns and subtracts "control" - "seed"
mythbusters_yawn |>
  specify(formula = yawn ~ group, success = "yes") |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props")

bootstrap_distribution_yawning <- mythbusters_yawn |>
  specify(formula = yawn ~ group, success = "yes") |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("seed", "control"))
bootstrap_distribution_yawning

show(visualize(bootstrap_distribution_yawning) +
       geom_vline(xintercept = 0),
     "36-23_yawning_bootstrap_distribution")

bootstrap_distribution_yawning |>
  get_confidence_interval(type = "percentile", level = 0.95)

obs_diff_in_props <- mythbusters_yawn |>
  specify(formula = yawn ~ group, success = "yes") |>
  # generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("seed", "control"))
obs_diff_in_props

myth_ci_se <- bootstrap_distribution_yawning |>
  get_confidence_interval(type = "se", point_estimate = obs_diff_in_props,
                          level = 0.95)
myth_ci_se

show(visualize(bootstrap_distribution_yawning) +
       shade_confidence_interval(endpoints = myth_ci_se) +
       geom_vline(xintercept = 0, linetype = "dashed"),
     "36-24_yawning_se_ci")

status(paste("M12A walkthrough complete.", length(list.files("m12a_plots")),
             "plots saved in m12a_plots/."), state = "DONE")
