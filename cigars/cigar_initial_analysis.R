# ABDA project - Cigar dataset
# First look at the data, research questions and ideas for the models
#
# Motivation: many states raise cigarette taxes to make people smoke less.
# With this data we can see how much sales really react to the price, and if
# the reaction is the same everywhere.
#
# Data: Cigar from the Ecdat package (source: Baltagi & Levin, 1992).
# Cigarette sales in 46 US states every year from 1963 to 1992,
# so 46 x 30 = 1380 rows. Also on Rdatasets:
# https://vincentarelbundock.github.io/Rdatasets/doc/Ecdat/Cigar.html
#
# Variables:
#   state : state code (number)
#   year  : year, from 63 to 92
#   price : price per pack of cigarettes (cents)
#   pop   : population (thousands)
#   pop16 : population above 16 years (thousands)
#   cpi   : consumer price index (1983 = 100), measures inflation
#   ndi   : per capita disposable income (dollars)
#   sales : cigarette sales in packs per capita
#   pimin : minimum price per pack in the neighbouring states (cents)
#
# RQ1: how much do cigarette sales per capita react to the real price, and
#      how different is this reaction between states?
# RQ2: is the time trend of sales linear or does it have a more complex shape?
#
# Previous analyses: Baltagi, Griffin & Xiong (2000),
# https://doi.org/10.1162/003465300558551. They use sales of the year before as predictor,
# one dummy per year for time, and classical estimators: pooled (same elasticity for all
# states), separate regressions per state and shrinkage estimators. They
# compare them by forecasting the last 10 years: the pooled ones forecast best.
# Our analysis is different: Bayesian models, a hierarchical model instead of choosing 
# between pooled and separate, and we study the shape of the time trend (RQ2), which they don't.


library(tidyverse)

data(Cigar, package = "Ecdat")
summary(Cigar)
head(Cigar)
unique(Cigar["state"])
table(table(Cigar$state))        # how many years every state has (and how many states)
colSums(is.na(Cigar))            # number of missing values in every column
# 46 states, all with the 30 years (63-92) and no NA, so the panel is
# complete. The states are only codes (1 to 51 with some missing), we think
  # they could be in alphabetical order with DC included (50 + 1 states).
# sales goes from 53 to 298 packs per capita, the max is very far from the
# 3rd quartile (133) so some values are much higher than the rest.


# Price
ggplot(Cigar, aes(x = year, y = price)) +
  geom_line(aes(group = state), alpha = 0.25) +
  geom_point(alpha = 0.4) +
  stat_summary(fun = mean, geom = "line", aes(group = 1),
               color = "#e74c3c", linewidth = 1.2)

# We convert price and income into real values (dividing by cpi) to remove
# the effect of inflation and see how expensive cigarettes really are
# compared to other goods

Cigar <- Cigar |>
  mutate(
    real_price = price / cpi * 100,
    real_inc = ndi / cpi * 100
  )

# Real price
ggplot(Cigar, aes(x = year, y = real_price)) +
  geom_line(aes(group = state), alpha = 0.25) +
  geom_point(alpha = 0.4) +
  stat_summary(fun = mean, geom = "line", aes(group = 1),
               color = "#e74c3c", linewidth = 1.2)

# completely different: the real price goes down in the 70s (to ~70 in 81)
# and goes up only after 82 (~123 in 92). So we use the real price.

# now we check if there are differences between the states
ggplot(Cigar, aes(x = year, y = real_price)) +
  geom_line(aes(group = state), alpha = 0.25) +
  geom_point(alpha = 0.4) +
  stat_summary(fun = mean, geom = "line", aes(group = 1),
               color = "#e74c3c", linewidth = 1.2) +
  facet_wrap(~state)

# all the states have more or less the same shape (down until 81, then up),
# with some differences in the level and in how much it goes up at the end

# Real income
ggplot(Cigar, aes(x = year, y = real_inc)) +
  geom_line(aes(group = state), alpha = 0.25) +
  geom_point(alpha = 0.4) +
  stat_summary(fun = mean, geom = "line", aes(group = 1),
               color = "#e74c3c", linewidth = 1.2)
# the mean goes up until ~75, stays almost flat (with ups and downs)
# until ~82 and then goes up again. Big differences between
# states.

# Sales
ggplot(Cigar, aes(x = year, y = sales)) +
  geom_line(aes(group = state), alpha = 0.25) +
  geom_point(alpha = 0.4) +
  stat_summary(fun = mean, geom = "line", aes(group = 1),
               color = "#e74c3c", linewidth = 1.2)
# the mean goes up a bit until ~77 and then goes down a lot,
# so it is not a straight line therefore RQ2 makes sense.
# A few states are much higher than the others (up to ~300 packs): sales are
# counted where cigarettes are bought, so maybe people from other states
# buy there (lower taxes?)

# Distribution of sales (we check the distribution of our response to know how
# to shape our model)
ggplot(Cigar, aes(x = sales)) +
  geom_histogram(bins = 40)
# skewed to the right, most values between ~85 and ~180 and a long tail up
# to ~300 (the states from the plot before). sales is always > 0 so we can
# try the log. We also change the variables "real_price" and "real_inc" into 
# log-variables so they are easier to interpret (their slopes become elasticities).

Cigar <- Cigar |>
  mutate(
    log_sales = log(sales),
    log_price = log(real_price),
    log_inc = log(real_inc)
  )

ggplot(Cigar, aes(x = log_sales)) +
  geom_histogram(bins = 40)

# much more symmetric -> we model log(sales) with a normal distribution.

# Sales vs real price (we also plot the time as colour to see if there is a relation)
ggplot(Cigar, aes(x = log_price, y = log_sales)) +
  geom_point(aes(color = year), alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE)
# negative relation, as expected.
# The colours show that high prices and low sales are both in the last
# years, so part of this relation is time -> year has to be in the model.

ggplot(Cigar, aes(x = log_price, y = log_sales)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE) +  # one line per state
  facet_wrap(~state)
# inside the states almost all the lines go down, but with different slopes,
# and the levels are very different -> every state should have its own
# intercept and price effect. But 30 points per state are not many,so we use
# hierarchical model instead of separate regressions

# Trend of cigar sales through the years compared with the linear regression
Cigar |>
  group_by(year) |>
  summarise(log_sales = mean(log_sales)) |>
  ggplot(aes(x = year, y = log_sales)) +
  geom_point() + 
  geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
  geom_smooth(method = "loess", se = FALSE) 
# Clearly not linear: up until the late 70s and then down. Part of this can be 
# the price (it goes up after 82),so the real question is the shape of the trend 
# once the price is in the model (like we saw before Q2 makes sense)


# Ideas for the models (from the plots above)
# - response: log(sales) with a normal likelihood
# - predictors: log (real price), log r(eal income), year
# - M1: same price effect for all the states:
#     log_sales ~ log_price + log_inc + year
# - M2: hierarchical, every state its own intercept and price effect:
#     log_sales ~ log_price + log_inc + year + (1 + log_price | state)
#   for Q1 we look at the average effect, the effect of every state and how
#   much they vary (sd between states)
# - M3: with a flexible trend instead of the straight line (splines or GP)
#  to answer Q2 compare M2 with M3 through loo
# - priors: weakly informative and based on studies on elasticity of the 
# tobacco demand