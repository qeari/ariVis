# Purpose: develop examples of visualisations for quantitative ARI outputs
#   that work with other ARI products

# Approach: let's work together, build up some examples, and practise
#   our git/GH skills along the way

# Guiding questions:
#   1. How should we structure this project?
#   2. What sorts of plots do you use?
#   3. Do you see any issues with the colour palettes?
#   4. What sorts of defaults should we consider for grids, axes, legends?

# Rules:
#   1. Give it a go; don't be afraid to break stuff
#   2. Be kind

# load some packages
library(dplyr)
library(purrr)
library(ggplot2)
library(scico)      # colour palettes for ggplot
library(khroma)     # alternative for colour palettes (hex codes)
library(aritheme)   # ARI fonts and theme
library(cowplot)    # extra for adding logos in margins

# set up some common data sets ----
#  1. Time series of abundance with lower/upper bounds by group
#       (line or point plot)
#  2. Distributions of an individual measurement (e.g., length, DBH) by group
#       (boxplot, violin plot, histogram)
#  3. Time series of categorical variable by group
#       (tile plot with 2 or more colours)
#  4. Comparison of measurements with two groups
#       (bar plot with error bars)

# TODO: list other plots for consideration: surface plots, maps, anything
#   with a continuous colour palette

# TODO: consider shunting data set up into a separate script
# time series data
ts <- tibble(x = seq_len(30))
ts1 <- ts |>
  mutate(
    eps = rnorm(nrow(ts)),
    mid = 0.5 * x + 10 + eps,
    upper = 0.55 * x + 12 + eps,
    lower = 0.45 * x + 8 + eps,
    species = "Species 1"
  )
ts2 <- ts |>
  mutate(
    eps = rnorm(nrow(ts)),
    mid = 0.2 * x + 8 + eps,
    upper = 0.25 * x + 9 + eps,
    lower = 0.15 * x + 6 + eps,
    species = "Species 2"
  )
ts <- bind_rows(ts1, ts2)

#  distributional data
nyear <- 5
ngroup <- 2
sample_size <- rpois(nyear * ngroup, lambda = 50)
distrib <- map2(
  sample_size,
  seq_along(sample_size),
  \(x, y) tibble(
    value = rlnorm(x, meanlog = 3, sdlog = 1),
    index = y
  )
)
distrib <- distrib |>
  bind_rows() |>
  mutate(
    year = ifelse(index > 5, index - 5, index),
    year = paste0("Year ", year),
    group = ifelse(index > 5, "Group 2", "Group 1")
  ) |>
  select(-index)

# time series of categorical data by group
ncat <- 4
nyear <- 10
ngroup <- 3
categorical <- sample(
  paste0("Level ", seq_len(ncat)),
  size = nyear * ngroup,
  replace = TRUE
)
categorical <- tibble(
  value = categorical,
  year = rep(seq_len(nyear), times = ngroup),
  group = rep(seq_len(ngroup), each = nyear)
)
categorical <- categorical |>
  mutate(
    year = paste0("Year ", year),
    year = factor(year, levels = paste0("Year ", seq_len(nyear))),
    group = paste0("Group ", group)
  )

# averages with bounds grouped by two factors
ngroup <- 2
nlevel <- 4
bars <- tibble(
  mid = rlnorm(ngroup * nlevel, meanlog = 3, sdlog = 1)
)
bars <- bars |>
  mutate(
    lower = mid - rlnorm(nrow(bars), meanlog = 0, sdlog = 2),
    lower = ifelse(lower < 0, 0, lower),
    upper = mid + rlnorm(nrow(bars), meanlog = 0, sdlog = 2),
    group = paste0("Group ", rep(seq_len(ngroup), each = nlevel)),
    level = paste0("Level ", rep(seq_len(nlevel), times = ngroup))
  )

# palettes under consideration ----
# sequential data: batlow, batlowW, batlowK
# diverging gradients: broc
# multi-sequential: oleron
# cyclic gradients (periodic data): brocO, vikO

# examples of time series plots ----
#   example 1: default categorical (hard to see Species 2)
ts |>
  ggplot(
    aes(x = x, y = mid, ymin = lower, ymax = upper, col = species)
  ) +
  geom_point() +
  geom_errorbar() +
  scale_colour_scico_d(palette = "batlow") +
  theme_ari()

#   example 2: default categorical (hard to see Species 2)
ts |>
  ggplot(
    aes(x = x, y = mid, ymin = lower, ymax = upper, col = species)
  ) +
  geom_point() +
  geom_errorbar() +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  xlab("Time step") +
  ylab("Value") +
  theme_ari()

# example 3: add a logo in the margin (messy!)
p <- ts |>
  ggplot(
    aes(x = x, y = mid, ymin = lower, ymax = upper, col = species)
  ) +
  geom_point() +
  geom_errorbar() +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  xlab("Time step") +
  ylab("Value") +
  theme_ari()
cowplot::ggdraw() +
  cowplot::draw_plot(p) +
  ari_logo_margin()

# example 4: add a logo within the plot (cleaner)
ts |>
  ggplot(
    aes(x = x, y = mid, ymin = lower, ymax = upper, col = species)
  ) +
  geom_point() +
  geom_errorbar() +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  xlab("Time step") +
  ylab("Value") +
  theme_ari() +
  ari_logo_panel()

# example 5: resize and move the logo within the plot, and change to black
ts |>
  ggplot(
    aes(x = x, y = mid, ymin = lower, ymax = upper, col = species)
  ) +
  geom_point() +
  geom_errorbar() +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  xlab("Time step") +
  ylab("Value") +
  theme_ari() +
  ari_logo_panel(
    left = 0.81,
    right = 0.95,
    bottom = 0.01,
    top = 0.15,
    style = "black"
  )

# examples of distributional plots ----
#   example 1: violin plot with semi-overlapping densities
distrib |>
  ggplot(aes(x = year, y = value, fill = group, colour = group)) +
  geom_violin(position = position_dodge(0.4), alpha = 0.5) +
  xlab("") +
  ylab("Value") +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  scale_fill_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  theme_ari()

#   example 2: faceted plot, overwrite legend position
distrib |>
  ggplot(aes(x = year, y = value, fill = group, colour = group)) +
  geom_violin(position = position_dodge(0.4), alpha = 0.5) +
  xlab("") +
  ylab("Value") +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  scale_fill_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  facet_wrap( ~ group) +
  theme_ari() +
  theme(legend.position = "none")

#   example 3: lumped years, side-by-side groups
distrib |>
  ggplot(aes(x = group, y = value, fill = group, colour = group)) +
  geom_violin(position = position_dodge(0.4), alpha = 0.5) +
  xlab("") +
  ylab("Value") +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  scale_fill_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  theme_ari() +
  theme(legend.position = "none")

#   example 4: histogram with faceted years and groups
distrib |>
  ggplot(aes(x = value, fill = group, colour = group)) +
  geom_histogram(bins = 20, alpha = 0.5) +
  xlab("") +
  ylab("Value") +
  scale_colour_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  scale_fill_scico_d(palette = "batlow", begin = 0, end = 0.7, name = "") +
  facet_grid(group ~ year) +
  theme_ari() +
  theme(legend.position = "none")

# examples of categorical time series plots ----
#   example 1: tile plot with groups and years
categorical |>
  ggplot(aes(x = year, y = group, fill = value)) +
  geom_tile(col = "grey40", alpha = 0.8) +
  scale_fill_scico_d(palette = "batlow", name = "") +
  xlab("") +
  ylab("") +
  theme_ari()

# examples of bar plots with multiple groupings ----
#   example 1: bar plot with two factors
bars |>
  ggplot(aes(x = level, y = mid, ymin = lower, ymax = upper, fill = group)) +
  geom_bar(stat = "identity", position = position_dodge(0.9)) +
  geom_errorbar(position = position_dodge(0.9), width = 0.4, linewidth = 1) +
  scale_fill_scico_d(palette = "batlow", begin = 0.2, end = 0.7, name = "") +
  xlab("") +
  ylab("Value") +
  theme_ari() +
  theme(legend.position = "none")

# Optional: how to get hex codes with the khroma package ----
# create a function for the required palette
batlow <- color("batlow")

# use this function to generate hex codes for the number of levels needed
batlow(3)
batlow(256)

# check out `?color` for more options; one option is a reverse palette
batlow_rev <- color("batlow", reverse = TRUE)
batlow(3)
batlow_rev(3)
