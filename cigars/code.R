library(tidyverse)
library(ggplot2)

data(Cigar, package = "Ecdat")
summary(Cigar)
head(Cigar)
unique(Cigar["state"])

Cigar <- Cigar |>
  mutate(
    real_price = price/cpi*100,
  )

# Price
ggplot(Cigar, aes(x = year, y = price)) +
  geom_line(aes(group = state), alpha = 0.25, color = "#2c3e50") +
  geom_point(alpha = 0.4, color = "#2c3e50", size = 1.5) +
  stat_summary(
    fun = mean,
    geom = "line",
    aes(group = 1),
    color = "#e74c3c",
    linewidth = 1.2
  )

# Real price
ggplot(Cigar, aes(x = year, y = real_price)) +
  geom_line(aes(group = state), alpha = 0.25, color = "#2c3e50") +
  geom_point(alpha = 0.4, color = "#2c3e50", size = 1.5) +
  stat_summary(
    fun = mean,
    geom = "line",
    aes(group = 1),
    color = "#e74c3c",
    linewidth = 1.2
  )

ggplot(Cigar, aes(x = year, y = real_price)) +
  geom_line(aes(group = state), alpha = 0.25, color = "#2c3e50") +
  geom_point(alpha = 0.4, color = "#2c3e50", size = 1.5) +
  stat_summary(
    fun = mean,
    geom = "line",
    aes(group = 1),
    color = "#e74c3c",
    linewidth = 1.2
  ) +
  facet_wrap(~state)