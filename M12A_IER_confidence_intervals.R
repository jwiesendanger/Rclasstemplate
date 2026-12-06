# =====================================================================
# M12A: Confidence Intervals -- applied to OUR IER sample data
# Data: activity_data/ier_deidentified.csv.gz (de-identified IER export)
#
# Mirrors the textbook steps. The full export (384,024 individual sends)
# is the population, so we can check every interval against the truth:
#   36.1  almond sample of 100 -> one random sample of 100 sends;
#         estimate the mean send hour (time of day, 13 = 1 PM)
#   36.2  bootstrap + infer CIs on that same sample of 100 sends
#   36.3  Mythbusters yawning  -> 50 random sends, UK vs. external
#         recipients; CI for the difference in open rates
#   Extra: the same open-rate comparison with 500 sends, to show the
#         interval narrowing as the sample grows
#
# Every object ends in _ier so nothing from M12A_walkthrough.R is
# overwritten. sends_ier is rebuilt exactly as in M11A_IER_sampling.R.
#
# Open Rclasstemplate_ALWAYS_OPEN_ME.Rproj first.
# Plots show in the Plots pane and are saved to m12a_ier_plots/.
# =====================================================================

status <- function(msg, state = "WORKING") {
  cat("\n####################################################\n")
  cat("#### STATUS:", state, "--", msg, "\n")
  cat("####################################################\n\n")
  flush.console()
}

dir.create("m12a_ier_plots", showWarnings = FALSE)
show <- function(p, name) {
  print(p)
  ggplot2::ggsave(file.path("m12a_ier_plots", paste0(name, ".png")), p,
                  width = 8, height = 5, dpi = 100, bg = "white")
  invisible(p)
}

status("Loading packages and IER data")
library(tidyverse)
library(moderndive)
library(infer)
library(here)
set.seed(76)

# The population: one row per individual send (same build as M11A IER)
sends_ier <- read_csv(here("activity_data", "ier_deidentified.csv.gz"),
                      show_col_types = FALSE) |>
  transmute(send_ID          = row_number(),
            email_name       = `Individual Email Result: Email Name`,
            opened           = Opened,
            recipient_domain = recipient_domain,
            sent_at          = as.POSIXct(`Date Sent`,
                                          format = "%m/%d/%Y, %I:%M %p", tz = "UTC"),
            send_hour        = as.numeric(format(sent_at, "%H")) +
              as.numeric(format(sent_at, "%M")) / 60,
            audience         = if_else(recipient_domain %in% c("uky.edu", "email.uky.edu"),
                                       "UK", "External"))

# =====================================================================
# 36.1 Tying the sampling distribution to estimation
# Our "almonds_sample_100": one random sample of 100 sends
# =====================================================================
status("36.1 One sample of 100 sends and its sample mean send hour")
sends_sample_100_ier <- sends_ier |>
  select(send_ID, send_hour, opened, audience) |>
  rep_slice_sample(n = 100)
sends_sample_100_ier

sends_sample_100_ier |>
  summarize(sample_mean = mean(send_hour))

# =====================================================================
# 36.1.1 Population parameters vs. sample statistics
# =====================================================================
status("36.1.1 Population parameters vs. sample statistics")
sends_ier |>
  summarize(population_mean = mean(send_hour),
            population_sd = pop_sd(send_hour))

mu_ier <- mean(sends_ier$send_hour)
mu_ier

sigma_pop_ier <- pop_sd(sends_ier$send_hour)
sigma_pop_ier

sends_sample_100_ier |>
  summarize(mean_hour = mean(send_hour),
            sd_hour = sd(send_hour),
            sample_size = n())

# =====================================================================
# 36.1.3 The confidence interval (known sigma, 95%)
# =====================================================================
status("36.1.3 95% confidence interval using sigma")
sends_sample_100_ier |>
  summarize(
    sample_mean = mean(send_hour),
    lower_bound = mean(send_hour) - 1.96 * sigma_pop_ier / sqrt(length(send_hour)),
    upper_bound = mean(send_hour) + 1.96 * sigma_pop_ier / sqrt(length(send_hour)),
    captures_mu = lower_bound <= mu_ier & mu_ier <= upper_bound
  )

# =====================================================================
# 36.1.4 The t distribution (sigma unknown, use the sample sd)
# =====================================================================
status("36.1.4 95% confidence interval using the t distribution")
sends_sample_100_ier |>
  summarize(sample_mean = mean(send_hour), sample_sd = sd(send_hour))

sends_sample_100_ier |>
  summarize(sample_mean = mean(send_hour), sample_sd = sd(send_hour),
            lower_bound = mean(send_hour) - 1.98 * sd(send_hour) / sqrt(length(send_hour)),
            upper_bound = mean(send_hour) + 1.98 * sd(send_hour) / sqrt(length(send_hour)),
            captures_mu = lower_bound <= mu_ier & mu_ier <= upper_bound)

# =====================================================================
# 36.1.5 Other confidence levels: 90% and 80%
# =====================================================================
status("36.1.5 90% and 80% confidence intervals")
qnorm(0.95)
qnorm(0.9)

sends_sample_100_ier |>
  summarize(sample_mean = mean(send_hour),
            lower_90 = mean(send_hour) - qnorm(0.95) * sigma_pop_ier / sqrt(length(send_hour)),
            upper_90 = mean(send_hour) + qnorm(0.95) * sigma_pop_ier / sqrt(length(send_hour)),
            lower_80 = mean(send_hour) - qnorm(0.90) * sigma_pop_ier / sqrt(length(send_hour)),
            upper_80 = mean(send_hour) + qnorm(0.90) * sigma_pop_ier / sqrt(length(send_hour)))

# =====================================================================
# 36.2 Estimation with the bootstrap
# 36.2.1 Bootstrap samples
# =====================================================================
status("36.2.1 One bootstrap resample of the 100 sends")
sends_sample_100_ier <- sends_sample_100_ier |>
  ungroup() |>
  select(-replicate)
sends_sample_100_ier

boot_sample_ier <- sends_sample_100_ier |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1)
boot_sample_ier

boot_sample_ier |>
  summarize(mean_hour = mean(send_hour))

show(
  ggplot(boot_sample_ier, aes(x = send_hour)) +
    geom_histogram(binwidth = 1, boundary = 0, color = "white") +
    labs(x = "Hour of day the send went out", title = "Resample of 100 sends"),
  "1a_resample_100_sends"
)

show(
  ggplot(sends_sample_100_ier, aes(x = send_hour)) +
    geom_histogram(binwidth = 1, boundary = 0, color = "white") +
    labs(x = "Hour of day the send went out", title = "Original sample of 100 sends"),
  "1b_original_sample_100_sends"
)

status("36.2.1 Thirty-five bootstrap resamples")
bootstrap_samples_35_ier <- sends_sample_100_ier |>
  rep_sample_n(size = 100, replace = TRUE, reps = 35)
bootstrap_samples_35_ier

boot_means_35_ier <- bootstrap_samples_35_ier |>
  summarize(mean_hour = mean(send_hour))
boot_means_35_ier

show(
  ggplot(boot_means_35_ier, aes(x = mean_hour)) +
    geom_histogram(binwidth = 0.1, color = "white") +
    labs(x = "Bootstrap sample mean send hour"),
  "2_boot_means_35"
)

status("36.2.1 One thousand bootstrap resamples")
boot_means_ier <- sends_sample_100_ier |>
  rep_sample_n(size = 100, replace = TRUE, reps = 1000) |>
  summarize(mean_hour = mean(send_hour))
boot_means_ier

show(
  ggplot(boot_means_ier, aes(x = mean_hour)) +
    geom_histogram(binwidth = 0.1, color = "white") +
    labs(x = "Bootstrap sample mean send hour"),
  "3_boot_means_1000"
)

boot_means_ier |>
  summarize(mean_of_means = mean(mean_hour),
            sd_of_means = sd(mean_hour))

# =====================================================================
# 36.2.3 The infer package workflow
# =====================================================================
status("36.2.3 infer: specify, generate, calculate")
sends_sample_100_ier |>
  specify(response = send_hour) |>
  calculate(stat = "mean")

sends_sample_100_ier |>
  specify(response = send_hour) |>
  generate(reps = 1000, type = "bootstrap")

bootstrap_means_ier <- sends_sample_100_ier |>
  specify(response = send_hour) |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "mean")
bootstrap_means_ier

show(visualize(bootstrap_means_ier), "4_visualize_bootstrap_means")

# =====================================================================
# 36.2.4 Confidence intervals using bootstrap samples with infer
# =====================================================================
status("36.2.4 Percentile method")
percentile_ci_ier <- bootstrap_means_ier |>
  get_confidence_interval(level = 0.95, type = "percentile")
percentile_ci_ier

show(
  visualize(bootstrap_means_ier) +
    shade_confidence_interval(endpoints = percentile_ci_ier) +
    geom_vline(xintercept = mu_ier, linetype = "dashed") +
    labs(caption = "Dashed line = true mean send hour of all 384,024 sends"),
  "5a_percentile_ci_send_hour"
)

status("36.2.4 Standard error method")
SE_boot_ier <- bootstrap_means_ier |>
  summarize(SE = sd(stat)) |>
  pull(SE)
SE_boot_ier

x_bar_ier <- sends_sample_100_ier |>
  specify(response = send_hour) |>
  calculate(stat = "mean")
x_bar_ier

standard_error_ci_ier <- bootstrap_means_ier |>
  get_confidence_interval(type = "se", point_estimate = x_bar_ier, level = 0.95)
standard_error_ci_ier

show(
  visualize(bootstrap_means_ier) +
    shade_confidence_interval(endpoints = standard_error_ci_ier) +
    geom_vline(xintercept = mu_ier, linetype = "dashed") +
    labs(caption = "Dashed line = true mean send hour of all 384,024 sends"),
  "5b_standard_error_ci_send_hour"
)

# Did each interval capture the true mean?
tibble(method   = c("percentile", "standard error"),
       lower_ci = c(percentile_ci_ier$lower_ci, standard_error_ci_ier$lower_ci),
       upper_ci = c(percentile_ci_ier$upper_ci, standard_error_ci_ier$upper_ci),
       mu       = mu_ier) |>
  mutate(captures_mu = lower_ci <= mu & mu <= upper_ci)

# =====================================================================
# 36.3 Case study: do UK recipients open more than external ones?
# Our "Mythbusters": 50 random sends, two groups, a yes/no outcome
# =====================================================================
status("36.3.1 A study of 50 sends: UK vs. external recipients")
sends_ier |>
  group_by(audience) |>
  summarize(sends = n(), open_rate = mean(opened == 1))   # the truth

study_50_ier <- sends_ier |>
  slice_sample(n = 50) |>
  transmute(send_ID,
            audience = factor(audience, levels = c("External", "UK")),
            opened   = factor(if_else(opened == 1, "yes", "no"), levels = c("no", "yes")))
study_50_ier

study_50_ier |>
  group_by(audience, opened) |>
  summarize(count = n(), .groups = "keep")

# =====================================================================
# 36.3.3 Constructing the confidence interval
# =====================================================================
status("36.3.3 Bootstrap CI for the difference in open rates (UK - External)")
study_50_ier |>
  specify(formula = opened ~ audience, success = "yes")

bootstrap_distribution_open_ier <- study_50_ier |>
  specify(formula = opened ~ audience, success = "yes") |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("UK", "External"))
bootstrap_distribution_open_ier

bootstrap_distribution_open_ier |>
  get_confidence_interval(type = "percentile", level = 0.95)

obs_diff_open_ier <- study_50_ier |>
  specify(formula = opened ~ audience, success = "yes") |>
  calculate(stat = "diff in props", order = c("UK", "External"))
obs_diff_open_ier

open_ci_se_ier <- bootstrap_distribution_open_ier |>
  get_confidence_interval(type = "se", point_estimate = obs_diff_open_ier,
                          level = 0.95)
open_ci_se_ier

true_diff_ier <- mean(sends_ier$opened[sends_ier$audience == "UK"] == 1) -
  mean(sends_ier$opened[sends_ier$audience == "External"] == 1)
true_diff_ier

show(visualize(bootstrap_distribution_open_ier) +
       shade_confidence_interval(endpoints = open_ci_se_ier) +
       geom_vline(xintercept = 0) +
       geom_vline(xintercept = true_diff_ier, linetype = "dashed") +
       labs(x = "Difference in open rate (UK minus External)",
            caption = "Solid line = no difference; dashed line = true difference in all sends"),
     "6_open_rate_diff_ci_n50")

# =====================================================================
# Extra: the same comparison with 500 sends
# =====================================================================
status("Extra: the same CI with 500 sends")
study_500_ier <- sends_ier |>
  slice_sample(n = 500) |>
  transmute(send_ID,
            audience = factor(audience, levels = c("External", "UK")),
            opened   = factor(if_else(opened == 1, "yes", "no"), levels = c("no", "yes")))

bootstrap_distribution_open_500_ier <- study_500_ier |>
  specify(formula = opened ~ audience, success = "yes") |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("UK", "External"))

obs_diff_open_500_ier <- study_500_ier |>
  specify(formula = opened ~ audience, success = "yes") |>
  calculate(stat = "diff in props", order = c("UK", "External"))
obs_diff_open_500_ier

open_ci_se_500_ier <- bootstrap_distribution_open_500_ier |>
  get_confidence_interval(type = "se", point_estimate = obs_diff_open_500_ier,
                          level = 0.95)
open_ci_se_500_ier

show(visualize(bootstrap_distribution_open_500_ier) +
       shade_confidence_interval(endpoints = open_ci_se_500_ier) +
       geom_vline(xintercept = 0) +
       geom_vline(xintercept = true_diff_ier, linetype = "dashed") +
       labs(x = "Difference in open rate (UK minus External)",
            caption = "Solid line = no difference; dashed line = true difference in all sends"),
     "7_open_rate_diff_ci_n500")

# Side by side: 50 vs. 500 sends
tibble(sample_size = c(50, 500),
       observed    = c(obs_diff_open_ier$stat, obs_diff_open_500_ier$stat),
       lower_ci    = c(open_ci_se_ier$lower_ci, open_ci_se_500_ier$lower_ci),
       upper_ci    = c(open_ci_se_ier$upper_ci, open_ci_se_500_ier$upper_ci),
       true_diff   = true_diff_ier) |>
  mutate(width        = upper_ci - lower_ci,
         includes_0   = lower_ci <= 0 & 0 <= upper_ci,
         captures_true = lower_ci <= true_diff & true_diff <= upper_ci)

status(paste("M12A steps ran on the IER data.", length(list.files("m12a_ier_plots")),
             "plots saved in m12a_ier_plots/."), state = "COMPLETE")
