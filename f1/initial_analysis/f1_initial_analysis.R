# ==================================================================
# ABDA project - F1 2024 lap times
# Exploratory data analysis of the preprocessed dataset (F1_2024_clean.csv)
# ==================================================================
#
# WHAT THIS SCRIPT DOES
#   0.  Load the data, exclude INTERMEDIATE/WET laps, basic checks
#   1.  Derived variables (relative lap times, stint id, local baseline)
#   2.  Stints and strategies
#   3.  Descriptive plots
#   4.  Mean and variability of lap time by lap number
#   5.  Is early-race slowness an anomaly or just fuel load / traffic?
#   6.  Rules for flagging anomalous slow laps (and their bias)
#   7.  Choice of the analysis dataset (which laps to keep)
#   8.  Tyre degradation
#   9.  Teams and drivers
#   10. Quick frequentist models (to anchor the Bayesian priors)
#   11. Variance decomposition (ICC) and residual structure
#   12. Is the tyre-age effect non-linear? (warm-up, accelerating wear)
#
# IMPORTANT ASSUMPTIONS
#   - The preprocessing already removed out-laps, pit-stop laps, SC/VSC laps,
#     laps with yellow/red flags and restart laps. Missing laps are NOT analysed.
#   - INTERMEDIATE and WET laps are excluded here (too few and too slow).
#   - Nothing else is removed by default in sections 0-6; the optional trimming of
#     remaining slow laps happens only in section 7.
#
# install.packages(c("tidyverse", "lme4", "zoo", "patchwork"))
# ==================================================================

library(tidyverse)   # dplyr, ggplot2, tidyr, readr, stringr, forcats, tibble
library(lme4)        # linear mixed models (frequentist, used only as a quick anchor)
library(zoo)         # rolling median / rolling mean
library(patchwork)   # combine ggplots with + and /
library(splines)     # natural splines ns() used in section 12

theme_set(theme_bw())

# ------------------------------------------------------------------
# CONFIGURATION (edit here)
# ------------------------------------------------------------------
data_path <- "f1/F1_2024_clean.csv"        # output of the preprocessing script
fig_dir   <- "f1/initial_analysis/figs/"   # where plots are saved
out_dir   <- "f1/initial_analysis/"        # where csv tables are saved

# Circuits to drop completely (e.g. c("Montreal") if you decide that the few dry laps
# left in a wet race are not representative). Empty = keep all.
exclude_circuits <- character(0)

dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# small helper so that all plots are saved in the same folder
save_fig <- function(name, plot, width, height, dpi = 130) {
  ggsave(file.path(fig_dir, name), plot, width = width, height = height, dpi = dpi)
}

# colours for the compounds (INTERMEDIATE / WET are not used)
cc <- c(SOFT = "#e8002d", MEDIUM = "#f2c200", HARD = "#444444")

# ------------------------------------------------------------------
# 0. Load data and exclude INTERMEDIATE / WET
# ------------------------------------------------------------------
f1_all <- read_csv(data_path, show_col_types = FALSE)

cat("Laps with INTERMEDIATE/WET removed:",
    sum(f1_all$compound %in% c("INTERMEDIATE", "WET")), "of", nrow(f1_all), "\n")

f1 <- f1_all |>
  filter(compound %in% c("SOFT", "MEDIUM", "HARD"),
         !circuit_short_name %in% exclude_circuits) |>
  arrange(session_key, driver_number, lap_number)

# Laps left per race. Wet races shrink a lot: Interlagos disappears, Montreal keeps only
# ~260 laps and Silverstone ~680 (probably drying / dry conditions only).
f1 |> count(circuit_short_name, sort = TRUE) |> print(n = Inf)

# basic structure and sanity checks
glimpse(f1)
summary(f1)
colSums(is.na(f1))                                                   # missing values
sum(duplicated(f1[c("session_key", "driver_number", "lap_number")])) # duplicated laps
sapply(f1, n_distinct)

# Chronological order of the GPs, used to order the x axis of most plots
gp_order <- f1 |>
  group_by(circuit_short_name) |>
  summarise(d = min(date_start)) |>
  arrange(d) |>
  pull(circuit_short_name)

# Summary per circuit
f1 |>
  group_by(circuit_short_name) |>
  summarise(date = first(date_start), n = n(), max_lap = max(lap_number),
            median = median(lap_duration), min = min(lap_duration),
            max = max(lap_duration)) |>
  arrange(date) |>
  print(n = Inf)

# Laps per driver and team. The panel is unbalanced: substitute drivers (BEA, DOO, LAW,
# COL) have few laps, and BEA appears in two teams (Ferrari and Haas).
f1 |>
  group_by(driver, constructor) |>
  summarise(n = n(), races = n_distinct(session_key), .groups = "drop") |>
  arrange(constructor, desc(n)) |>
  print(n = Inf)

f1 |> distinct(constructor, driver) |> group_by(constructor) |>
  summarise(drivers = paste(driver, collapse = ", "))

# Compounds: HARD dominates, SOFT is rare (only a few races use it a lot)
table(f1$compound)
f1 |> group_by(compound) |>
  summarise(mean_age = mean(tyre_age), median_age = median(tyre_age), max_age = max(tyre_age))
table(f1$compound, f1$circuit_short_name)

# Lap 1 is still present in some races (standing start, very slow): see section 7
f1 |> filter(lap_number == 1) |> count(circuit_short_name)

# ------------------------------------------------------------------
# 1. Derived variables
# ------------------------------------------------------------------
# rel       : lap time / median lap time of the race (all drivers together).
#             Puts all circuits on the same scale (1.00 = typical pace of the race).
# rel_local : lap time / rolling median of the SAME driver in the SAME stint
#             (centered window of `window_local` laps). It removes car pace, fuel
#             burn-off and tyre degradation, so it measures only how much a lap is
#             slower than the driver's own neighbouring laps.
#             Stints with very few laps get rel_local close to 1 (the baseline is
#             the lap itself), so very short stints cannot be flagged.
window_local <- 7

f1 <- f1 |>
  mutate(log_lap  = log(lap_duration),
         stint_id = paste(session_key, driver, stint_number, sep = "_")) |>
  group_by(session_key) |>
  mutate(race_med = median(lap_duration),
         rel      = lap_duration / race_med) |>
  ungroup() |>
  # the rolling median requires laps ordered within each stint
  arrange(stint_id, lap_number) |>
  group_by(stint_id) |>
  mutate(baseline_local = rollapply(lap_duration, width = window_local,
                                    FUN = median, partial = TRUE, align = "center"),
         rel_local = lap_duration / baseline_local) |>
  ungroup()

# ------------------------------------------------------------------
# 2. Stints and strategies
# ------------------------------------------------------------------
# One row per stint (= one set of tyres of one driver in one race)
stints <- f1 |>
  group_by(stint_id, session_key, driver, stint_number, circuit_short_name) |>
  summarise(compound = first(compound), n_compound = n_distinct(compound),
            n = n(), age0 = min(tyre_age), age1 = max(tyre_age),
            .groups = "drop")

nrow(stints)
sum(stints$n_compound > 1)   # 0 -> the compound never changes inside a stint
mean(stints$age0 > 0)        # share of stints whose first valid lap is not on age 0
summary(stints$age0)         # age of the tyres at the first valid lap of the stint
summary(stints$n)            # valid laps per stint
table(stints$stint_number)

# Sequence of compounds per driver and race (H = hard, M = medium, S = soft)
strategies <- f1 |>
  distinct(session_key, driver, stint_number, compound) |>
  arrange(session_key, driver, stint_number) |>
  group_by(session_key, driver) |>
  summarise(strategy = paste(str_sub(compound, 1, 1), collapse = "-"),
            n_stints = n(), .groups = "drop")
strategies |> count(strategy, sort = TRUE) |> head(12)
table(strategies$n_stints)

# Very old tyres (> 50 laps): mostly Monaco and Imola, where tyres can last a whole race
f1 |> filter(tyre_age > 50) |>
  select(circuit_short_name, driver, lap_number, tyre_age, compound, stint_number) |>
  head(10)

# ------------------------------------------------------------------
# 3. Descriptive plots (all laps of the dataset)
# ------------------------------------------------------------------
# Distribution of the response: multimodal because every circuit has its own lap time.
# On the scale "lap time / race median" the distribution is unimodal and right-skewed.
p1 <- ggplot(f1, aes(lap_duration)) + geom_histogram(bins = 80) + ggtitle("lap_duration (s)")
p2 <- ggplot(f1, aes(log_lap)) + geom_histogram(bins = 80) + ggtitle("log(lap_duration)")
p3 <- ggplot(f1, aes(pmin(pmax(rel, 0.9), 1.25))) + geom_histogram(bins = 120) +
  labs(x = "rel", title = "Lap time / race median (clipped)")
save_fig("01_lap_time_distribution.png", p1 + p2 + p3, 15, 4)

# Lap times by circuit (different scales -> a circuit effect is needed in the model)
p <- ggplot(f1, aes(factor(circuit_short_name, gp_order), lap_duration)) +
  geom_boxplot(outlier.size = 0.3) +
  labs(x = NULL, title = "Lap times by circuit") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
save_fig("02_boxplot_circuits.png", p, 14, 5)

# Compound mix by race (strategies differ a lot between circuits)
p <- f1 |>
  count(circuit_short_name, compound) |>
  group_by(circuit_short_name) |> mutate(share = n / sum(n)) |> ungroup() |>
  ggplot(aes(factor(circuit_short_name, gp_order), share,
             fill = factor(compound, names(cc)))) +
  geom_col() + scale_fill_manual(values = cc, name = "compound") +
  labs(x = NULL, y = "share of laps", title = "Share of laps by compound in each race") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
save_fig("03_compounds_by_race.png", p, 14, 4.5)

# Tyre age and stint length by compound (SOFT stints are short, HARD stints long)
lev <- c("SOFT", "MEDIUM", "HARD")
p1 <- ggplot(f1, aes(factor(compound, lev), tyre_age, fill = compound)) +
  geom_boxplot() + scale_fill_manual(values = cc, guide = "none") +
  labs(x = NULL, title = "Tyre age by compound")
p2 <- ggplot(stints, aes(factor(compound, lev), n, fill = compound)) +
  geom_boxplot() + scale_fill_manual(values = cc, guide = "none") +
  labs(x = NULL, y = "laps per stint", title = "Laps per stint")
save_fig("04_tyre_age_stint.png", p1 + p2, 13, 4)

# Which driver took part in which race (unbalanced panel)
p <- f1 |>
  count(driver, circuit_short_name) |>
  ggplot(aes(factor(circuit_short_name, gp_order), driver, fill = n)) +
  geom_tile() + scale_fill_viridis_c(name = "laps") +
  labs(x = NULL, title = "Laps per driver x GP (blank = did not take part / no dry laps)") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
save_fig("05_driver_race_coverage.png", p, 14, 7)

# ------------------------------------------------------------------
# 4. Mean and variability of lap time by lap number
# ------------------------------------------------------------------
# For each lap number (pooling the races): mean, median, SD, variance and MAD (robust SD)
# of the relative lap time, and the same for the "local" relative time.
lap_stats <- f1 |>
  group_by(lap_number) |>
  summarise(n = n(),
            mean_rel = mean(rel), median_rel = median(rel),
            sd_rel = sd(rel), var_rel = var(rel), mad_rel = mad(rel),
            mean_rel_local = mean(rel_local), sd_rel_local = sd(rel_local),
            .groups = "drop")
print(lap_stats |> filter(lap_number <= 15), n = Inf)
write_csv(lap_stats, file.path(out_dir, "lap_number_stats.csv"))

min_n <- 30                            # do not plot lap numbers with fewer observations
ls_plot <- filter(lap_stats, n >= min_n)

# 4a. Mean (black), median (red dashed) and +-1 SD (grey band) by lap number.
#     The downward trend is the fuel burn-off; the spikes are race-specific events.
p_mean <- ggplot(ls_plot, aes(lap_number, mean_rel)) +
  geom_ribbon(aes(ymin = mean_rel - sd_rel, ymax = mean_rel + sd_rel), alpha = 0.2) +
  geom_line() + geom_line(aes(y = median_rel), colour = "red", linetype = 2) +
  coord_cartesian(ylim = c(0.95, 1.1)) +
  labs(x = "lap number", y = "lap time / race median",
       title = "Mean (black), median (red) and +-1 SD by lap number")

# 4b. SD by lap number: relative to the race median vs relative to the driver's own
#     rolling median. The second is lower because car pace and trends are removed.
#     Spikes (e.g. laps 57 and 65) are laps on which many drivers were slow at once.
p_sd <- ls_plot |>
  select(lap_number, `vs race median` = sd_rel, `vs own rolling median` = sd_rel_local) |>
  pivot_longer(-lap_number) |>
  ggplot(aes(lap_number, value, colour = name)) +
  geom_line() + geom_point(size = 0.8) +
  coord_cartesian(ylim = c(0, 0.08)) +
  labs(x = "lap number", y = "SD", colour = NULL,
       title = "Spread of lap times by lap number")
save_fig("06_mean_sd_by_lap_number.png", p_mean / p_sd, 10, 8)

# 4c. First 30 laps, one panel per race: shows which races drive the early slow laps
p <- f1 |>
  filter(lap_number <= 30) |>
  group_by(circuit_short_name, lap_number) |>
  summarise(mean_rel = mean(rel), .groups = "drop") |>
  ggplot(aes(lap_number, mean_rel)) + geom_line() +
  coord_cartesian(ylim = c(0.97, 1.12)) +
  facet_wrap(~factor(circuit_short_name, gp_order), ncol = 6) +
  labs(x = "lap number", y = "mean lap time / race median",
       title = "Mean relative lap time in the first 30 laps, by race")
save_fig("07_early_laps_by_race.png", p, 15, 8, dpi = 110)

# 4d. Which (lap, race) combinations contribute most slow laps? (rel > 1.07)
f1 |> filter(rel > 1.07) |> count(lap_number, circuit_short_name) |>
  arrange(desc(n)) |> head(15)

# ------------------------------------------------------------------
# 5. Is early-race slowness an anomaly or simply fuel load / traffic?
# ------------------------------------------------------------------
# Compare the typical (median) relative lap time and its spread in different phases.
# If the median is higher but the SD is not (laps 2-5), those laps are legitimately
# slower (heavy car, cold tyres, traffic after the start): they should stay in the data
# and lap_number should be a covariate. Lap 1 is different: very slow and very variable.
f1 |>
  mutate(phase = case_when(lap_number == 1  ~ "lap 1",
                           lap_number <= 5  ~ "laps 2-5",
                           lap_number <= 10 ~ "laps 6-10",
                           TRUE             ~ "laps 11+")) |>
  group_by(phase) |>
  summarise(n = n(), median_rel = median(rel), mean_rel = mean(rel), sd_rel = sd(rel),
            median_rel_local = median(rel_local), sd_rel_local = sd(rel_local))

# ------------------------------------------------------------------
# 6. Rules for flagging anomalous slow laps
# ------------------------------------------------------------------
# Rule A (race median): rel > race_threshold.
#   Problem: a structurally slower car (or a driver of a slow team) gets many more laps
#   flagged, so it biases comparisons between teams and drivers.
# Rule B (local): rel_local > local_threshold, i.e. slow compared with the driver's own
#   neighbouring laps in the same stint. Car pace, fuel and degradation do not matter.
race_threshold  <- 1.07
local_threshold <- 1.03

f1 <- f1 |>
  mutate(flag_race  = rel > race_threshold,
         flag_local = rel_local > local_threshold)

# Quantiles of both relative measures (to choose the thresholds)
quantile(f1$rel, c(.5, .9, .95, .99, .999))
quantile(f1$rel_local, c(.5, .9, .95, .99, .999))

# Overall share of laps flagged and overlap between the two rules
c(flagged_race_rule = mean(f1$flag_race), flagged_local_rule = mean(f1$flag_local))
c(flagged_by_both   = mean(f1$flag_race & f1$flag_local),
  only_race_rule    = mean(f1$flag_race & !f1$flag_local),
  only_local_rule   = mean(!f1$flag_race & f1$flag_local))

# Bias check: do slow teams/drivers lose more laps under rule A?
# (they do: the share is ~3x larger for the slowest teams; rule B reduces but does not
#  remove the difference, probably because slow cars are more often in traffic)
bias_team <- f1 |>
  group_by(constructor) |>
  summarise(median_rel = median(rel),
            flagged_race_rule  = mean(flag_race),
            flagged_local_rule = mean(flag_local), .groups = "drop") |>
  arrange(desc(median_rel))
print(bias_team)

bias_driver <- f1 |>
  group_by(driver) |>
  summarise(n = n(), median_rel = median(rel),
            flagged_race_rule  = mean(flag_race),
            flagged_local_rule = mean(flag_local), .groups = "drop") |>
  arrange(desc(median_rel))
print(bias_driver, n = Inf)

p <- bias_team |>
  pivot_longer(c(flagged_race_rule, flagged_local_rule), names_to = "rule", values_to = "share") |>
  ggplot(aes(fct_reorder(constructor, median_rel, .desc = TRUE), share, fill = rule)) +
  geom_col(position = "dodge") +
  labs(x = "teams, from slowest to fastest median pace", y = "share of laps flagged",
       title = "Share of laps flagged as slow, by team and rule") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
save_fig("08_flagging_bias_by_team.png", p, 10, 5)

# Flag rate by lap number under both rules (lap 1 is flagged almost always)
p <- f1 |>
  filter(lap_number <= 40) |>
  group_by(lap_number) |>
  summarise(`race median rule` = mean(flag_race), `local rule` = mean(flag_local)) |>
  pivot_longer(-lap_number) |>
  ggplot(aes(lap_number, value, colour = name)) + geom_line() + geom_point(size = 0.8) +
  labs(x = "lap number", y = "share of laps flagged", colour = NULL,
       title = "Flag rate by lap number")
save_fig("09_flag_rate_by_lap.png", p, 8, 4)

# The 20 slowest laps relative to the driver's own baseline
f1 |> arrange(desc(rel_local)) |>
  select(circuit_short_name, driver, constructor, lap_number, lap_duration,
         compound, tyre_age, rel, rel_local) |>
  head(20)

# "Event laps": (race, lap) combinations on which at least half of the drivers are
# flagged by the local rule. These are laps where the whole field was slow (late yellow
# flags / SC / VSC not caught by the preprocessing, e.g. last laps with a crash). They
# explain the SD spikes in plot 06 and are good candidates to remove in all analyses.
event_laps <- f1 |>
  group_by(circuit_short_name, lap_number) |>
  summarise(n_drivers = n(), share_flagged = mean(flag_local), .groups = "drop") |>
  filter(n_drivers >= 5, share_flagged >= 0.5) |>
  arrange(desc(share_flagged))
print(event_laps, n = Inf)

p <- ggplot(f1, aes(factor(circuit_short_name, gp_order), rel_local)) +
  geom_boxplot(outlier.size = 0.3) +
  geom_hline(yintercept = local_threshold, linetype = 2, colour = "red") +
  coord_cartesian(ylim = c(0.95, 1.25)) +
  labs(x = NULL, title = "Lap time relative to own rolling median (red line: threshold)") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
save_fig("10_slow_laps_local_by_race.png", p, 14, 5)

# ------------------------------------------------------------------
# 7. Analysis dataset for degradation, team/driver effects and models
# ------------------------------------------------------------------
# trim_rule : "none"        keep all laps of the (already preprocessed) dataset
#             "race_median" drop laps with rel > race_threshold (rule A, biased)
#             "local"        drop laps with rel_local > local_threshold (rule B)
# min_lap   : first lap kept. 1 = no extra removal; 2 = also drop the standing-start lap,
#             which is still present in 12 races (very slow: not representative).
# Run the following sections with different choices and compare the results
# (e.g. the slopes in `degradation_slopes.csv`) as a sensitivity analysis.
trim_rule <- "local"
min_lap   <- 2

dat <- switch(trim_rule,
              none        = f1,
              race_median = filter(f1, !flag_race),
              local       = filter(f1, !flag_local))
dat <- filter(dat, lap_number >= min_lap)
cat("Laps used in the analyses:", nrow(dat), "of", nrow(f1), "\n")

# Recompute the race-relative times on the retained laps:
#   rel_dat : lap time / median of the retained laps of the race
#   rel_b   : lap time / 10th percentile of the race (a proxy of the "best" pace),
#             used only to put degradation curves of different circuits on one scale
dat <- dat |>
  group_by(session_key) |>
  mutate(rel_dat = lap_duration / median(lap_duration),
         rel_b   = lap_duration / quantile(lap_duration, 0.1)) |>
  ungroup()

# ------------------------------------------------------------------
# 8. Tyre degradation
# ------------------------------------------------------------------
# Overall relative lap time vs tyre age. The curves are flat/decreasing because fuel
# burn-off (lap_number) compensates for degradation and is confounded with tyre age.
p <- ggplot(dat, aes(tyre_age, rel_b, colour = compound)) +
  geom_point(alpha = 0.08, size = 0.6) +
  geom_smooth(method = "loess", se = FALSE) +
  scale_colour_manual(values = cc) + coord_cartesian(ylim = c(0.98, 1.12)) +
  labs(title = "Degradation: relative lap time vs tyre age (loess)")
save_fig("11_degradation_overall.png", p, 8, 5)

# The same for each circuit (free y scale), with a linear fit per compound
p <- ggplot(dat, aes(tyre_age, lap_duration, colour = compound)) +
  geom_point(alpha = 0.12, size = 0.4) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 0.6) +
  scale_colour_manual(values = cc) +
  facet_wrap(~factor(circuit_short_name, gp_order), scales = "free_y", ncol = 6)
save_fig("12_degradation_by_circuit.png", p, 15, 9, dpi = 110)

# Collinearity between lap_number (fuel) and tyre_age. The diagonal band in the plot is
# the first stint (tyre age = lap number - constant): in those laps fuel and wear cannot be
# separated; later stints break the collinearity and make the model identifiable.
cor(dat$lap_number, dat$tyre_age)
dat |> group_by(compound) |> summarise(r = cor(lap_number, tyre_age))
p <- ggplot(dat, aes(lap_number, tyre_age)) + geom_point(alpha = 0.1, size = 0.4) +
  labs(title = "lap_number vs tyre_age (fuel / tyre collinearity)")
save_fig("13_collinearity_lap_age.png", p, 6, 5)

# Race pace during the race (one line per GP): fuel burn-off and track evolution make
# laps faster by ~2-3% from start to end; the outlying lines are races with events.
p <- dat |>
  group_by(circuit_short_name) |> mutate(frac = lap_number / max(lap_number)) |>
  group_by(circuit_short_name, lap_number, frac) |>
  summarise(m = median(rel_dat), .groups = "drop") |>
  group_by(circuit_short_name) |>
  mutate(m = rollmean(m, 3, fill = NA, align = "center")) |>
  ggplot(aes(frac, m, group = circuit_short_name)) +
  geom_line(alpha = 0.4) + coord_cartesian(ylim = c(0.97, 1.07)) +
  labs(x = "fraction of race", y = "median relative lap time",
       title = "Pace during the race (rolling median per lap, one line per GP)")
save_fig("14_pace_during_race.png", p, 8, 5)

dat |> select(lap_duration, lap_number, tyre_age, stint_number) |> cor() |> round(2)

# ------------------------------------------------------------------
# 9. Teams and drivers
# ------------------------------------------------------------------
# Relative lap time by team and driver (sorted by median). The ordering reflects car
# performance far more than driver skill; the two are hard to separate (see section 11).
p1 <- ggplot(dat, aes(fct_reorder(constructor, rel_dat, median), rel_dat)) +
  geom_boxplot(outlier.size = 0.3) + coord_cartesian(ylim = c(0.95, 1.07)) +
  labs(x = NULL, title = "Relative lap time by team") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
p2 <- ggplot(dat, aes(fct_reorder(driver, rel_dat, median), rel_dat)) +
  geom_boxplot(outlier.size = 0.3) + coord_cartesian(ylim = c(0.95, 1.07)) +
  labs(x = NULL, title = "Relative lap time by driver") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1))
save_fig("15_teams_drivers.png", p1 + p2, 14, 5)

# ------------------------------------------------------------------
# 10. Quick frequentist models (to anchor the priors)
# ------------------------------------------------------------------
# Response: log lap time. Reference compound: HARD.
# Coefficients are approximately relative (percentage) changes per unit.
m <- dat |> mutate(compound = factor(compound, c("HARD", "MEDIUM", "SOFT")))

# mod1: common tyre-age slope for all compounds; mod2: slope depends on the compound.
# lap_number captures the fuel burn-off; (1 | session_key) is the race (circuit) effect.
mod1 <- lmer(log_lap ~ tyre_age + lap_number + compound + (1 | session_key), data = m)
mod2 <- lmer(log_lap ~ tyre_age * compound + lap_number + (1 | session_key), data = m)
summary(mod1); summary(mod2)

# Degradation and fuel slopes (seconds per lap) separately for each circuit x compound.
# Driver fixed effects absorb pace differences between drivers.
#   r_lap_age : correlation between lap_number and tyre_age in that circuit x compound
#   sd_offset : SD of (lap_number - tyre_age) = SD of the lap at which the tyres were
#               fitted. If everybody pits at about the same lap, sd_offset is small,
#               tyre_age and lap_number are almost the same variable, fuel and degradation
#               cannot be separated and the slopes are unreliable (even with wrong signs).
#   identifiable : rough flag for reliable estimates
slopes <- m |>
  group_by(circuit_short_name, compound) |>
  filter(n() >= 40, n_distinct(tyre_age) > 8) |>
  group_modify(~ {
    b <- lm(lap_duration ~ factor(driver) + tyre_age + lap_number, data = .x)
    tibble(n = nrow(.x), max_age = max(.x$tyre_age),
           r_lap_age = cor(.x$lap_number, .x$tyre_age),
           sd_offset = sd(.x$lap_number - .x$tyre_age),
           deg_s_per_lap  = unname(coef(b)["tyre_age"]),
           fuel_s_per_lap = unname(coef(b)["lap_number"]))
  }) |>
  ungroup() |>
  mutate(identifiable = abs(r_lap_age) < 0.9 & sd_offset > 3)

slopes |> arrange(desc(r_lap_age)) |> print(n = 15)
table(slopes$identifiable)

slopes |> group_by(compound) |>
  summarise(across(c(deg_s_per_lap, fuel_s_per_lap),
                   list(mean = mean, sd = sd, min = min, median = median, max = max)))
write_csv(slopes, file.path(out_dir, "degradation_slopes.csv"))

# Open circles = non identifiable estimates (Jeddah and others)
p <- ggplot(slopes, aes(factor(circuit_short_name, gp_order), deg_s_per_lap,
                        colour = compound, shape = identifiable)) +
  geom_point(size = 2.5) + geom_hline(yintercept = 0) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1)) +
  scale_colour_manual(values = cc) +
  labs(x = NULL, y = "s/lap",
       title = "Degradation slope by circuit and compound (controlling for lap_number)") +
  theme(axis.text.x = element_text(angle = 60, hjust = 1))
save_fig("16_degradation_slopes.png", p, 12, 4.5)

# ------------------------------------------------------------------
# 11. Variance decomposition (ICC) and residual structure
# ------------------------------------------------------------------
# ICC = share of the variance of the (log) relative lap time that lies between teams /
# between drivers. Team and driver are almost the same information (a driver belongs to
# one team), so their effects are hard to separate: use a nested structure in the model.
# (Relative to the race median, the race effect is ~0 by construction.)
dat <- dat |> mutate(lr = log(rel_dat))

icc <- function(formula) {
  vc <- as.data.frame(VarCorr(lmer(formula, data = dat)))
  vc$vcov[1] / sum(vc$vcov)
}
c(team   = icc(lr ~ 1 + (1 | constructor)),
  driver = icc(lr ~ 1 + (1 | driver)))

# Lag-1 autocorrelation of the residuals within a stint (adjacent laps in the dataset;
# some laps were removed in the preprocessing, so adjacent laps are not always consecutive
# on track). A high value means that laps are not independent: the final model needs a
# correlated error structure (AR(1)) or a smooth stint-level term.
m <- m |> arrange(stint_id, lap_number)
m$res <- resid(mod2)
ac <- m |>
  group_by(stint_id) |>
  filter(n() > 6) |>
  summarise(ac1 = cor(res[-1], res[-n()]), .groups = "drop")
mean(ac$ac1, na.rm = TRUE)

# Heteroscedasticity: residual SD by tyre-age band and by lap-number band
# (larger for very old tyres and for the last laps -> consider a variance model)
m |>
  mutate(band = cut(tyre_age, c(-1, 5, 10, 15, 20, 30, 80))) |>
  group_by(band) |> summarise(sd_res = sd(res))
m |>
  mutate(band = cut(lap_number, c(0, 5, 10, 20, 30, 50, 80))) |>
  group_by(band) |> summarise(sd_res = sd(res))

# Team x compound coverage (how unbalanced is SOFT?)
m |> count(constructor, compound) |> pivot_wider(names_from = compound, values_from = n)

# ------------------------------------------------------------------
# 12. Is the effect of tyre age non-linear? (cold tyres / warm-up, accelerating wear)
# ------------------------------------------------------------------
# Driver x race fixed effects remove car and driver pace; lap_number is the linear fuel
# term; tyre age enters as bins (reference: 9-12 laps old). The values are the percentage
# difference in lap time compared with tyres aged 9-12 laps.
# Note: out-laps and pit laps are not in the dataset, so the very first (coldest) laps of
# every stint are already missing: warm-up could only show up in laps 0-4.
dat <- dat |>
  mutate(dr_id = paste(session_key, driver, sep = "_"),
         age_bin = cut(tyre_age, c(-1, 1, 2, 3, 4, 6, 8, 12, 16, 20, 30, 80),
                       labels = c("0-1", "2", "3", "4", "5-6", "7-8", "9-12",
                                  "13-16", "17-20", "21-30", "31+")),
         age_bin = relevel(age_bin, ref = "9-12"))

# fits the fixed-effects model and extracts the bin coefficients (in %)
age_curve <- function(d, label) {
  fe <- lm(log_lap ~ factor(dr_id) + lap_number + age_bin, data = d)
  cf <- coef(fe)
  tibble(term = names(cf), est = unname(cf)) |>
    filter(str_starts(term, "age_bin")) |>
    mutate(bin = str_remove(term, "age_bin"), pct = 100 * est, sample = label) |>
    select(bin, pct, sample) |>
    bind_rows(tibble(bin = "9-12", pct = 0, sample = label))   # the reference bin
}

# Stints 2+ are useful because there lap_number is large while tyres are young, so tyre
# age is less confounded with fuel load and race-start conditions.
age_eff <- bind_rows(age_curve(dat, "all stints"),
                     age_curve(filter(dat, stint_number >= 2), "stints 2+ only")) |>
  mutate(bin = factor(bin, levels = c("0-1", "2", "3", "4", "5-6", "7-8", "9-12",
                                      "13-16", "17-20", "21-30", "31+")))
print(age_eff |> pivot_wider(names_from = sample, values_from = pct))

p <- ggplot(age_eff, aes(bin, pct, colour = sample, group = sample)) +
  geom_hline(yintercept = 0, linetype = 2) + geom_line() + geom_point() +
  labs(x = "tyre age (laps)", y = "% lap time vs tyres aged 9-12",
       title = "Non-linear effect of tyre age (driver x race fixed effects, fuel linear)")
save_fig("17_tyre_age_nonlinear_bins.png", p, 9, 4.5)

# Smooth version: natural splines in tyre age (separate for each compound) and in lap
# number. REML = FALSE so that AIC / likelihood-ratio tests are valid for models with
# different fixed effects.
mod_lin <- lmer(log_lap ~ tyre_age * compound + lap_number + (1 | session_key),
                data = m, REML = FALSE)
mod_ns  <- lmer(log_lap ~ compound * ns(tyre_age, df = 4) + ns(lap_number, df = 4) +
                  (1 | session_key), data = m, REML = FALSE)
AIC(mod_lin, mod_ns)
anova(mod_lin, mod_ns)

# Predicted tyre-age effect per compound at a fixed lap number (30), relative to age 10
grid <- expand_grid(compound = factor(c("SOFT", "MEDIUM", "HARD"), levels(m$compound)),
                    tyre_age = 1:35, lap_number = 30)
grid$fit <- predict(mod_ns, newdata = grid, re.form = NA)   # re.form = NA: no random effects
grid <- grid |> group_by(compound) |>
  mutate(pct = 100 * (fit - fit[tyre_age == 10])) |> ungroup()
p <- ggplot(grid, aes(tyre_age, pct, colour = compound)) + geom_line(linewidth = 1) +
  scale_colour_manual(values = cc) + geom_hline(yintercept = 0, linetype = 2) +
  labs(y = "% lap time vs age 10", title = "Spline fit: tyre age effect at fixed lap number (30)")
save_fig("18_tyre_age_spline.png", p, 8, 4.5)

# Effect of lap number at fixed tyre age (HARD, age 10): fuel burn-off plus any early-race
# effect (cold tyres, full tanks, traffic after the start), relative to lap 30.
grid2 <- tibble(compound = factor("HARD", levels(m$compound)), tyre_age = 10, lap_number = 2:70)
grid2$fit <- predict(mod_ns, newdata = grid2, re.form = NA)
p <- ggplot(grid2, aes(lap_number, 100 * (fit - fit[lap_number == 30]))) + geom_line() +
  labs(x = "lap number", y = "% lap time vs lap 30",
       title = "Lap-number effect at fixed tyre age (fuel burn-off + early-race effects)")
save_fig("19_lap_number_effect.png", p, 8, 4.5)

# Ideas for the Bayesian models (brms):
#   - smooth effects: s(tyre_age, by = compound) + s(lap_number)
#   - non-linear early-race term, e.g. a * exp(-lap_number / tau)
#   - hierarchical structure: circuit, team/driver (nested), stint
#   - heavy-tailed likelihood (Student-t) and/or an AR(1) error term inside the stint