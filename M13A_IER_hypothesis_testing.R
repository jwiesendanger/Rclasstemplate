# =====================================================================
# M13A: Hypothesis Testing -- applied to OUR IER sample data
# Data: activity_data/ier_deidentified.csv.gz (de-identified IER export)
#
# Mirrors the textbook steps. The full export (384,024 individual sends)
# is the population, so after each test we can check the decision
# against the truth (Type I / Type II errors, as in M13U):
#   39.1  almonds, mu = 3.6       -> 100 sends: is the mean send hour 13 (1 PM)?
#   39.2  Spotify metal vs. deep  -> do UK recipients click more than
#   39.4  house (one-sided,          external recipients? (1,000 sends each,
#         alpha = 0.1)               plus a 52-send shuffle-once demo)
#   39.6  movies, action vs.      -> do UK-recipient sends go out at a
#         romance (two-sided,        different hour? (32 external + 36 UK)
#         alpha = 0.001)
#   39.7  Welch t-test, and       -> open rate by provider across ALL sends:
#         "when inference is         no test needed when you have the
#         not needed"                whole population
#
# Every object ends in _ier, and none reuses a name from the M11A or
# M12A IER scripts. sends_ier is rebuilt exactly as in those scripts.
#
# Open Rclasstemplate_ALWAYS_OPEN_ME.Rproj first.
# Plots show in the Plots pane and are saved to m13a_ier_plots/.
# =====================================================================

status <- function(msg, state = "WORKING") {
  cat("\n####################################################\n")
  cat("#### STATUS:", state, "--", msg, "\n")
  cat("####################################################\n\n")
  flush.console()
}

dir.create("m13a_ier_plots", showWarnings = FALSE)
show <- function(p, name) {
  print(p)
  ggplot2::ggsave(file.path("m13a_ier_plots", paste0(name, ".png")), p,
                  width = 8, height = 5, dpi = 100, bg = "white")
  invisible(p)
}

status("Loading packages and IER data")
library(tidyverse)
library(moderndive)
library(infer)
library(here)
set.seed(76)

# The population: one row per individual send (same build as M11A/M12A IER)
sends_ier <- read_csv(here("activity_data", "ier_deidentified.csv.gz"),
                      show_col_types = FALSE) |>
  transmute(send_ID          = row_number(),
            email_name       = `Individual Email Result: Email Name`,
            opened           = Opened,
            clicked          = Clicked,
            recipient_domain = recipient_domain,
            sent_at          = as.POSIXct(`Date Sent`,
                                          format = "%m/%d/%Y, %I:%M %p", tz = "UTC"),
            send_hour        = as.numeric(format(sent_at, "%H")) +
              as.numeric(format(sent_at, "%M")) / 60,
            audience         = if_else(recipient_domain %in% c("uky.edu", "email.uky.edu"),
                                       "UK", "External"))

# =====================================================================
# 39.1 Tying confidence intervals to hypothesis testing
# 39.1.1 One-sample test for the population mean
# H0: mu = 13 (1 PM)   vs.   HA: mu != 13        alpha = 0.05
# =====================================================================
status("39.1.1 One sample of 100 sends: is the mean send hour 13 (1 PM)?")
hour_sample_ier <- sends_ier |>
  slice_sample(n = 100) |>
  select(send_ID, sent_at, send_hour)
hour_sample_ier

hour_sample_ier |>
  summarize(sample_mean = mean(send_hour),
            sample_sd = sd(send_hour))

t_hour_ier <- hour_sample_ier |>
  summarize(x_bar = mean(send_hour),
            s = sd(send_hour),
            n = length(send_hour),
            t = (x_bar - 13) / (s / sqrt(n)))
t_hour_ier

# Two-sided p-value from the t distribution
p_hour_t_ier <- 2 * pt(q = -abs(t_hour_ier$t), df = 100 - 1)
p_hour_t_ier

status("39.1.1 Simulation-based one-sample test (null-shifted bootstrap)")
null_dist_hour_ier <- hour_sample_ier |>
  specify(response = send_hour) |>
  hypothesize(null = "point", mu = 13) |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "mean")

x_bar_hour_ier <- hour_sample_ier |>
  summarize(sample_mean = mean(send_hour)) |>
  select(sample_mean)

p_hour_sim_ier <- null_dist_hour_ier |>
  get_p_value(obs_stat = x_bar_hour_ier, direction = "two-sided")
p_hour_sim_ier

show(
  visualize(null_dist_hour_ier) +
    shade_p_value(obs_stat = x_bar_hour_ier, direction = "two-sided") +
    labs(x = "Mean send hour if H0 (mu = 13) were true"),
  "1_send_hour_null_mu13"
)

# =====================================================================
# 39.1.2 Hypothesis tests and confidence intervals
# =====================================================================
status("39.1.2 The matching 95% confidence intervals")
hour_sample_ier |>
  summarize(lower_bound = mean(send_hour) - 1.98 * sd(send_hour) / sqrt(length(send_hour)),
            upper_bound = mean(send_hour) + 1.98 * sd(send_hour) / sqrt(length(send_hour)),
            includes_13 = lower_bound <= 13 & 13 <= upper_bound)

boot_hour_ier <- hour_sample_ier |>
  specify(response = send_hour) |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "mean")

ci_hour_ier <- boot_hour_ier |>
  get_confidence_interval(level = 0.95, type = "percentile")
ci_hour_ier

# =====================================================================
# 39.2 Our "music popularity" activity: clicks by audience
# 39.2.1 Do UK recipients click more than external recipients?
# =====================================================================
status("39.2.1 1,000 UK and 1,000 external sends: who clicks?")
click_study_ier <- bind_rows(
  sends_ier |> filter(audience == "UK")       |> slice_sample(n = 1000),
  sends_ier |> filter(audience == "External") |> slice_sample(n = 1000)
) |>
  transmute(send_ID, audience, recipient_domain, email_name,
            click_or_not = factor(if_else(clicked == 1, "clicked", "no click"),
                                  levels = c("no click", "clicked")))

click_study_ier |>
  group_by(audience, click_or_not) |>
  slice_sample(n = 3)

show(
  ggplot(click_study_ier, aes(x = audience, fill = click_or_not)) +
    geom_bar() +
    labs(x = "Recipient audience", fill = NULL),
  "2_clicks_by_audience"
)

click_study_ier |>
  group_by(audience, click_or_not) |>
  tally()

# =====================================================================
# 39.2.2 Shuffling once (52 sends, like the book's 52 songs)
# =====================================================================
status("39.2.2 One shuffle of the click labels")
click_52_original_ier <- bind_rows(
  click_study_ier |> filter(audience == "UK")       |> slice_sample(n = 26),
  click_study_ier |> filter(audience == "External") |> slice_sample(n = 26)
)
click_52_shuffled_ier <- click_52_original_ier |>
  mutate(click_or_not = sample(click_or_not))

click_52_original_ier |> select(audience, click_or_not) |> head(10)
click_52_shuffled_ier |> select(audience, click_or_not) |> head(10)

show(
  ggplot(click_52_shuffled_ier, aes(x = audience, fill = click_or_not)) +
    geom_bar() +
    labs(x = "Recipient audience", fill = NULL,
         title = "52 sends after shuffling the click labels"),
  "3_clicks_by_audience_shuffled"
)

click_52_original_ier |> group_by(audience, click_or_not) |> tally()
click_52_shuffled_ier |> group_by(audience, click_or_not) |> tally()

# =====================================================================
# 39.4.1 infer workflow
# H0: p_UK - p_External = 0   vs.   HA: p_UK - p_External > 0   alpha = 0.1
# =====================================================================
status("39.4.1 infer: specify, hypothesize, generate, calculate")
click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked")

click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked") |>
  hypothesize(null = "independence")

click_generate_ier <- click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked") |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute")
nrow(click_generate_ier)

null_distribution_click_ier <- click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked") |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "diff in props", order = c("UK", "External"))
null_distribution_click_ier

obs_diff_click_ier <- click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked") |>
  calculate(stat = "diff in props", order = c("UK", "External"))
obs_diff_click_ier

click_study_ier |>
  observe(formula = click_or_not ~ audience,
          success = "clicked",
          stat = "diff in props",
          order = c("UK", "External"))

status("39.4.1 Visualize and get the p-value")
show(
  visualize(null_distribution_click_ier, bins = 25) +
    shade_p_value(obs_stat = obs_diff_click_ier, direction = "right") +
    labs(x = "Difference in click rate (UK minus External) if H0 were true"),
  "4_click_null_p_value"
)

p_click_ier <- null_distribution_click_ier |>
  get_p_value(obs_stat = obs_diff_click_ier, direction = "right")
p_click_ier

# =====================================================================
# 39.4.2 Comparison with confidence intervals (90%, to match alpha = 0.1)
# =====================================================================
status("39.4.2 The same question as a 90% confidence interval")
bootstrap_distribution_click_ier <- click_study_ier |>
  specify(formula = click_or_not ~ audience, success = "clicked") |>
  generate(reps = 1000, type = "bootstrap") |>
  calculate(stat = "diff in props", order = c("UK", "External"))

percentile_ci_click_ier <- bootstrap_distribution_click_ier |>
  get_confidence_interval(level = 0.90, type = "percentile")
percentile_ci_click_ier

show(
  visualize(bootstrap_distribution_click_ier) +
    shade_confidence_interval(endpoints = percentile_ci_click_ier) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    labs(x = "Difference in click rate (UK minus External)"),
  "5_click_bootstrap_90_ci"
)

# =====================================================================
# 39.6 Our "movies" case study: send hour by audience
# H0: mu_UK - mu_External = 0   vs.   HA: != 0      alpha = 0.001
# =====================================================================
status("39.6.1 68 sends: do UK-recipient sends go out at a different hour?")
hour_study_ier <- bind_rows(
  sends_ier |> filter(audience == "External") |> slice_sample(n = 32),
  sends_ier |> filter(audience == "UK")       |> slice_sample(n = 36)
) |>
  select(send_ID, email_name, audience, send_hour)
hour_study_ier

show(
  ggplot(data = hour_study_ier, aes(x = audience, y = send_hour)) +
    geom_boxplot() +
    labs(x = "Recipient audience", y = "Send hour (13 = 1 PM)"),
  "6_send_hour_by_audience"
)

hour_study_ier |>
  group_by(audience) |>
  summarize(n = n(), mean_hour = mean(send_hour), std_dev = sd(send_hour))

status("39.6.3 Permutation test for the difference in mean send hour")
hour_study_ier |>
  specify(formula = send_hour ~ audience)

hour_study_ier |>
  specify(formula = send_hour ~ audience) |>
  hypothesize(null = "independence")

null_distribution_hour_ier <- hour_study_ier |>
  specify(formula = send_hour ~ audience) |>
  hypothesize(null = "independence") |>
  generate(reps = 1000, type = "permute") |>
  calculate(stat = "diff in means", order = c("UK", "External"))
null_distribution_hour_ier

obs_diff_hour_ier <- hour_study_ier |>
  specify(formula = send_hour ~ audience) |>
  calculate(stat = "diff in means", order = c("UK", "External"))
obs_diff_hour_ier

show(
  visualize(null_distribution_hour_ier, bins = 10) +
    shade_p_value(obs_stat = obs_diff_hour_ier, direction = "both") +
    labs(x = "Difference in mean send hour (UK minus External) if H0 were true"),
  "7_send_hour_null_two_sided"
)

p_hour_diff_ier <- null_distribution_hour_ier |>
  get_p_value(obs_stat = obs_diff_hour_ier, direction = "both")
p_hour_diff_ier

# =====================================================================
# 39.7.1 Theory-based approach: Welch two-sample t-test
# =====================================================================
status("39.7.1 Theory-based Welch t-test")
welch_hour_ier <- hour_study_ier |>
  t_test(formula = send_hour ~ audience,
         order = c("UK", "External"),
         alternative = "two-sided")
welch_hour_ier

# =====================================================================
# 39.7.2 When inference is not needed: we have every send
# =====================================================================
status("39.7.2 Open rate by provider across all 384,024 sends")
provider_ier <- sends_ier |>
  mutate(provider = case_when(
    audience == "UK"                                         ~ "UK (uky.edu)",
    recipient_domain == "gmail.com"                          ~ "Gmail",
    recipient_domain %in% c("icloud.com", "me.com", "mac.com") ~ "Apple iCloud",
    TRUE                                                     ~ "Other"
  )) |>
  group_by(provider) |>
  summarize(sends = n(), open_rate = mean(opened == 1), click_rate = mean(clicked == 1))
provider_ier

show(
  ggplot(provider_ier, aes(x = reorder(provider, open_rate), y = open_rate)) +
    geom_col() +
    coord_flip() +
    labs(x = NULL, y = "Open rate (all sends, no sampling)",
         title = "The whole population: no test needed to see these gaps"),
  "8_open_rate_by_provider_population"
)

# =====================================================================
# Checking each decision against the truth (we have the population)
# =====================================================================
status("Were our decisions right? Type I / Type II check")
true_mu_hour_ier <- mean(sends_ier$send_hour)
true_click_diff_ier <- mean(sends_ier$clicked[sends_ier$audience == "UK"] == 1) -
  mean(sends_ier$clicked[sends_ier$audience == "External"] == 1)
true_hour_diff_ier <- mean(sends_ier$send_hour[sends_ier$audience == "UK"]) -
  mean(sends_ier$send_hour[sends_ier$audience == "External"])

decisions_ier <- tibble(
  test       = c("Mean send hour = 13?",
                 "UK clicks more than External?",
                 "UK vs. External send hour differ?"),
  alpha      = c(0.05, 0.10, 0.001),
  p_value    = c(p_hour_sim_ier$p_value, p_click_ier$p_value, p_hour_diff_ier$p_value),
  true_value = c(true_mu_hour_ier, true_click_diff_ier, true_hour_diff_ier),
  h0_true    = c(abs(true_mu_hour_ier - 13) < 1e-9, true_click_diff_ier <= 0,
                 abs(true_hour_diff_ier) < 1e-9)
) |>
  mutate(decision = if_else(p_value < alpha, "Reject H0", "Fail to reject H0"),
         outcome  = case_when(
           decision == "Reject H0" & h0_true          ~ "Type I error (false positive)",
           decision == "Fail to reject H0" & !h0_true ~ "Type II error (missed a real difference)",
           TRUE                                       ~ "Correct decision"))
decisions_ier

status(paste("M13A steps ran on the IER data.", length(list.files("m13a_ier_plots")),
             "plots saved in m13a_ier_plots/."), state = "COMPLETE")
