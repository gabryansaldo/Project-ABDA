# ==================================================================
# ABDA project - OPTION "CIGAR"
# Rough initial analysis to discuss with the teaching staff
# ------------------------------------------------------------------
# NOT the final project. Only what we need before starting:
#   1. research questions
#   2. first look at the data (structure, quality, variables)
#   3. exploratory plots that motivate the model choice
#   4. quick classical regressions (orders of magnitude only)
#   5. proposed Bayesian models + priors, with a simple prior
#      predictive simulation done by hand in R
#
# Run it from the project root (same convention as f1/preprocessing).
# Packages (install once): install.packages(c("Ecdat", "dplyr", "tidyr", "ggplot2"))
# ==================================================================

library(dplyr)
library(tidyr)
library(ggplot2)

fig_dir <- "cigars/figures_initial"
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)

save_plot <- function(p, name, w = 8, h = 5) {
  print(p)
  ggsave(file.path(fig_dir, name), p, width = w, height = h, dpi = 150)
}


# ------------------------------------------------------------------
# 1. RESEARCH QUESTIONS (draft)
# ------------------------------------------------------------------
# Data: Cigar (package Ecdat), US state panel 1963-1992,
#       46 states x 30 years = 1380 observations.
#       Original source: Baltagi & Levin (1986, 1992).
#
# RQ1  How strongly does cigarette consumption react to its real
#      price?  -> price elasticity of demand.
# RQ2  Does this elasticity differ between states?  -> hierarchical
#      model with state-specific elasticities (partial pooling).
# RQ3  Cross-border shopping: do sales go up when cigarettes are
#      cheaper in neighbouring states (variable pimin)?
# RQ4  Habit: does last year's consumption predict this year's?
#      (dynamic model, short-run vs long-run price effect)
#
# Why not a replication: previous analyses are classical panel
# econometrics with ONE common elasticity; we would use Bayesian
# hierarchical models with state-varying elasticities.


# ------------------------------------------------------------------
# 2. LOAD DATA AND CHECK STRUCTURE
# ------------------------------------------------------------------
data(Cigar, package = "Ecdat")

# Variables (Ecdat documentation):
#   state : state code (numeric)        year  : 63 ... 92
#   price : price per pack (cents)      pop   : population (thousands)
#   pop16 : population above 16         cpi   : consumer price index (1983 = 100)
#   ndi   : per capita disposable income
#   sales : cigarette sales in packs per capita
#   pimin : minimum price per pack in adjoining states (cents)

str(Cigar)
summary(Cigar)

# Balanced panel? (every state observed every year)
cat("States:", n_distinct(Cigar$state), " Years:", n_distinct(Cigar$year),
    " Rows:", nrow(Cigar), "\n")
table(table(Cigar$state))

# Missing values and duplicates
colSums(is.na(Cigar))
Cigar %>% count(state, year) %>% filter(n > 1)   # should be empty


# ------------------------------------------------------------------
# 3. NEW VARIABLES
# ------------------------------------------------------------------
# - prices and income divided by cpi -> REAL values (no inflation)
# - log scale: in a log-log model the slope of log(price) is the
#   price elasticity
# - lagged log sales (previous year, same state) for the dynamic model
cig <- Cigar %>%
  arrange(state, year) %>%
  mutate(
    state_f     = factor(state),
    year_full   = 1900 + year,
    real_price  = price / cpi * 100,
    real_pimin  = pimin / cpi * 100,
    real_income = ndi   / cpi * 100,
    price_ratio = price / pimin,          # > 1: neighbours are cheaper
    log_sales   = log(sales),
    log_price   = log(real_price),
    log_pimin   = log(real_pimin),
    log_income  = log(real_income),
    year_c      = (year_full - 1977.5) / 10   # trend per decade
  ) %>%
  group_by(state) %>%
  mutate(log_sales_lag = lag(log_sales)) %>%
  ungroup()

summary(select(cig, real_price, real_pimin, real_income, price_ratio))


# ------------------------------------------------------------------
# 4. EXPLORATORY PLOTS
# ------------------------------------------------------------------

# 4.1 Sales over time (grey = states, red = average)
p1 <- ggplot(cig, aes(year_full, sales)) +
  geom_line(aes(group = state), alpha = 0.3) +
  stat_summary(fun = mean, geom = "line", colour = "red", linewidth = 1.2) +
  labs(title = "Cigarette sales per capita by state, 1963-1992",
       x = "Year", y = "Packs per capita")
save_plot(p1, "01_sales_over_time.png")

# 4.2 Nominal vs real price
p2 <- cig %>%
  select(year_full, state, Nominal = price, Real = real_price) %>%
  pivot_longer(c(Nominal, Real), names_to = "type") %>%
  ggplot(aes(year_full, value)) +
  geom_line(aes(group = state), alpha = 0.3) +
  stat_summary(fun = mean, geom = "line", colour = "red", linewidth = 1.2) +
  facet_wrap(~type, scales = "free_y") +
  labs(title = "Price per pack: nominal vs real (1983 cents)",
       x = "Year", y = "Cents per pack")
save_plot(p2, "02_price_nominal_vs_real.png", w = 10)

# 4.3 Outcome distribution: raw vs log
p3 <- cig %>%
  select(sales, log_sales) %>%
  pivot_longer(everything()) %>%
  ggplot(aes(value)) +
  geom_histogram(bins = 40) +
  facet_wrap(~name, scales = "free") +
  labs(title = "Distribution of sales: raw vs log scale", x = NULL)
save_plot(p3, "03_sales_distribution.png", w = 10)

# 4.4 Average level per state: very different -> state effects needed
p4 <- cig %>%
  group_by(state_f) %>%
  summarise(mean_sales = mean(sales)) %>%
  ggplot(aes(reorder(state_f, mean_sales), mean_sales)) +
  geom_col() +
  coord_flip() +
  labs(title = "Average sales per capita by state",
       x = "State code", y = "Packs per capita")
save_plot(p4, "04_sales_by_state.png", h = 8)

# 4.5 Key relation: log sales vs log real price (all points pooled)
p5 <- ggplot(cig, aes(log_price, log_sales, colour = year_full)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, colour = "black") +
  scale_colour_viridis_c() +
  labs(title = "Log sales vs log real price",
       x = "log real price", y = "log sales", colour = "Year")
save_plot(p5, "05_logsales_vs_logprice.png")

# 4.6 Same relation inside each state: do the slopes differ?
p6 <- ggplot(cig, aes(log_price, log_sales)) +
  geom_point(alpha = 0.4, size = 0.8) +
  geom_smooth(method = "lm", se = FALSE, colour = "red") +
  facet_wrap(~state_f) +
  labs(title = "Log sales vs log real price within each state",
       x = "log real price", y = "log sales")
save_plot(p6, "06_within_state_slopes.png", w = 12, h = 10)

# 4.7 Cross-border incentive
p7 <- ggplot(cig, aes(price_ratio, log_sales)) +
  geom_point(alpha = 0.4) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_smooth(method = "loess", colour = "red") +
  labs(title = "Own price / cheapest neighbour price vs log sales",
       x = "price / pimin", y = "log sales")
save_plot(p7, "07_price_ratio_vs_sales.png")


# ------------------------------------------------------------------
# 5. COLLINEARITY AND SOURCES OF VARIATION
# ------------------------------------------------------------------
# Nominal variables all grow with inflation -> correlation near 1.
cor(Cigar[, c("price", "pimin", "ndi", "cpi")])
# After deflating and taking logs:
cor(cig[, c("log_price", "log_pimin", "log_income", "year_c")])

# Variance between states vs within states (over time)
var_decomp <- function(x, g) {
  between <- var(ave(x, g))
  within  <- var(x - ave(x, g))
  c(between = between, within = within, share_within = within / (between + within))
}
rbind(
  log_sales = var_decomp(cig$log_sales, cig$state),
  log_price = var_decomp(cig$log_price, cig$state),
  log_pimin = var_decomp(cig$log_pimin, cig$state)
)


# ------------------------------------------------------------------
# 6. QUICK CLASSICAL REGRESSIONS (only to see orders of magnitude)
# ------------------------------------------------------------------
# (a) complete pooling: all states identical
m_pooled <- lm(log_sales ~ log_price + log_pimin + log_income + year_c, data = cig)
# (b) one intercept per state
m_state  <- lm(log_sales ~ log_price + log_pimin + log_income + year_c + state_f, data = cig)
# (c) dynamic: + last year's sales
m_dyn    <- lm(log_sales ~ log_price + log_pimin + log_income + year_c +
                 log_sales_lag + state_f, data = cig)

vars <- c("log_price", "log_pimin", "log_income", "year_c")
round(cbind(pooled = coef(m_pooled)[vars],
            state_intercepts = coef(m_state)[vars],
            dynamic = coef(m_dyn)[vars]), 3)
coef(m_dyn)["log_sales_lag"]
# long-run elasticity in the dynamic model = short-run / (1 - lag coef)
coef(m_dyn)["log_price"] / (1 - coef(m_dyn)["log_sales_lag"])

# (d) no pooling: separate regression in every state (30 points each)
per_state <- cig %>%
  group_by(state_f) %>%
  group_modify(~ {
    fit <- lm(log_sales ~ log_price + year_c, data = .x)
    tibble(elasticity = coef(fit)[["log_price"]],
           se = summary(fit)$coefficients["log_price", "Std. Error"])
  }) %>%
  ungroup()
summary(per_state$elasticity)

p8 <- ggplot(per_state, aes(reorder(state_f, elasticity), elasticity)) +
  geom_pointrange(aes(ymin = elasticity - 2 * se, ymax = elasticity + 2 * se)) +
  geom_hline(yintercept = coef(m_state)[["log_price"]], colour = "red", linetype = "dashed") +
  coord_flip() +
  labs(title = "Price elasticity estimated separately in each state",
       subtitle = "Bars: +/- 2 SE. Red: common estimate. Noisy -> partial pooling",
       x = "State code", y = "Price elasticity")
save_plot(p8, "08_no_pooling_elasticities.png", h = 8)


# ------------------------------------------------------------------
# 7. PROPOSED BAYESIAN MODELS (brms, everything from R)
# ------------------------------------------------------------------
# Outcome: log sales, normal likelihood (= lognormal for sales).
# Predictors centred (x - mean) so the intercept = average log sales.
#   M1 pooled       : one elasticity for all states
#   M2 hierarchical : state-specific intercept and price elasticity
#                     (partial pooling towards the US average)
#   M3 dynamic      : M2 + last year's log sales (habit);
#                     long-run elasticity = b_price / (1 - b_lag)
# All models fitted on the same rows (1964-1992: 1963 has no lag),
# otherwise LOO values are not comparable.
library(brms)

cig_m <- cig %>%
  filter(!is.na(log_sales_lag)) %>%
  mutate(c_price  = log_price  - mean(log_price),
         c_pimin  = log_pimin  - mean(log_pimin),
         c_income = log_income - mean(log_income),
         c_lag    = log_sales_lag - mean(log_sales_lag))

f_m1 <- bf(log_sales ~ c_price + c_pimin + c_income + year_c)
f_m2 <- bf(log_sales ~ c_price + c_pimin + c_income + year_c + (1 + c_price | state_f))
f_m3 <- bf(log_sales ~ c_price + c_pimin + c_income + year_c + c_lag + (1 + c_price | state_f))

# Priors (explicit, proper, no brms defaults):
#   Intercept ~ N(4.8, 0.5)   log(120) = 4.8 packs per capita
#   price     ~ N(-0.5, 0.5)  elasticity, expected negative
#   pimin, income, year ~ N(0, 0.5)
#   lag       ~ N(0.5, 0.25)  persistence (M3)
#   sd state intercept ~ Exp(3), sd state elasticity ~ Exp(4)
#   sigma ~ Exp(5), correlation ~ LKJ(2)
pr_m1 <- c(
  prior(normal(4.8, 0.5), class = Intercept),
  prior(normal(-0.5, 0.5), class = b, coef = c_price),
  prior(normal(0, 0.5), class = b, coef = c_pimin),
  prior(normal(0, 0.5), class = b, coef = c_income),
  prior(normal(0, 0.5), class = b, coef = year_c),
  prior(exponential(5), class = sigma)
)
pr_m2 <- c(pr_m1,
  prior(exponential(3), class = sd, group = state_f, coef = Intercept),
  prior(exponential(4), class = sd, group = state_f, coef = c_price),
  prior(lkj(2), class = cor)
)
pr_m3 <- c(pr_m2, prior(normal(0.5, 0.25), class = b, coef = c_lag))

# 7.1 Prior predictive check: data simulated from the priors only.
#     Are the simulated sales plausible?
prior_m2 <- brm(f_m2, data = cig_m, prior = pr_m2, sample_prior = "only",
                chains = 2, iter = 1000, seed = 1, refresh = 0)
p9 <- pp_check(prior_m2, ndraws = 50) +
  labs(title = "Prior predictive check, M2 (log sales)")
save_plot(p9, "09_prior_predictive_m2.png")
round(quantile(exp(posterior_predict(prior_m2, ndraws = 200)),
               c(0.01, 0.05, 0.5, 0.95, 0.99)), 1)   # packs per capita

# 7.2 First rough fits (a few minutes)
fit_m1 <- brm(f_m1, data = cig_m, prior = pr_m1, cores = 4, seed = 1, refresh = 0)
fit_m2 <- brm(f_m2, data = cig_m, prior = pr_m2, cores = 4, seed = 1, refresh = 0)
fit_m3 <- brm(f_m3, data = cig_m, prior = pr_m3, cores = 4, seed = 1, refresh = 0)

summary(fit_m2)                       # Rhat ~ 1, ESS large enough?
pp_check(fit_m2, ndraws = 50)         # posterior predictive check
loo_compare(loo(fit_m1), loo(fit_m2), loo(fit_m3))

# long-run price elasticity in M3
d3 <- as_draws_df(fit_m3)
quantile(d3$b_c_price / (1 - d3$b_c_lag), c(0.05, 0.5, 0.95))


# ------------------------------------------------------------------
# 8. SUMMARY FOR THE TEACHING STAFF (draft text)
# ------------------------------------------------------------------
# Dataset : Cigar (Ecdat), 46 US states x 30 years (1963-1992),
#           N = 1380, balanced panel, no missing values.
# Questions: price elasticity of cigarette demand, its differences
#           across states, cross-border shopping, habit persistence.
# Models  : normal model on log sales; M1 pooled, M2 hierarchical with
#           state-varying intercepts and elasticities, M3 dynamic
#           hierarchical. Comparison with LOO-CV and predictive checks.
# Previous analyses: Baltagi & Levin (1986, 1992), classical panel
#           models with one common elasticity.
