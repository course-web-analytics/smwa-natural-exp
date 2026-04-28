#' genre_diversity_solutions.R
#'
#' Code accompanying Lecture: Natural Experiments
#' of Social Media and Web Analytics
#' at TiSEM in 2026
#'
#' Genre Diversity Analysis:
#'   Does monetizing Goodreads Giveaways reduce genre diversity?
#'

# --- Libraries --- #
library(readr)
library(dplyr)
library(tidyr)
library(broom)
library(ggplot2)
library(estimatr)

# --- Load Data --- #

# Wide format: each column is a genre, each row is a month
df_wide <- read_csv("giveaway_genre_proportion.csv")
head(df_wide)

# --- Reshape: Wide to Long --- #

# Pivot genre columns to long format
df <- df_wide %>%
  pivot_longer(
    cols = -c(giveaway_year_month, year, month),
    names_to = "genre",
    values_to = "proportion"
  )

head(df)

# How many genres? How many time periods?
n_distinct(df$genre)
n_distinct(df$giveaway_year_month)

# --- Construct Variables --- #

# Post indicator: monetization announced January 2018
# Post period starts after March 2018 (transition period Jan-Mar excluded)
df <- df %>%
  mutate(
    post = case_when(
      giveaway_year_month > "2018-03" ~ 1L,
      giveaway_year_month < "2018-01" ~ 0L,
      TRUE ~ NA_integer_
    )
  )

# Compute mean pre-monetization proportion per genre
df <- df %>%
  group_by(genre) %>%
  mutate(
    mean_pre_proportion = mean(proportion[post == 0], na.rm = TRUE)
  ) %>%
  ungroup()

# Classify genres by pre-monetization popularity
# above_q75: genre's mean pre-proportion is above the 75th percentile
# below_q25: genre's mean pre-proportion is below the 25th percentile
genre_quantiles <- df %>%
  distinct(genre, mean_pre_proportion) %>%
  summarize(
    q25 = quantile(mean_pre_proportion, 0.25),
    q75 = quantile(mean_pre_proportion, 0.75)
  )

genre_quantiles

df <- df %>%
  mutate(
    above_q75 = as.numeric(mean_pre_proportion > genre_quantiles$q75),
    below_q25 = as.numeric(mean_pre_proportion < genre_quantiles$q25)
  )

# Normalized proportion: proportion relative to pre-monetization mean
df <- df %>%
  mutate(proportion_normalized = proportion / mean_pre_proportion)

# Check: how many genres are "top" vs "bottom"?
df %>%
  distinct(genre, above_q75) %>%
  count(above_q75)

df %>%
  distinct(genre, below_q25) %>%
  count(below_q25)

# --- Plot: Popular vs Niche Genres Over Time --- #

# Convert year-month to Date for plotting
df <- df %>%
  mutate(date = as.Date(paste0(giveaway_year_month, "-01")))

# Define example popular and niche genres
genre_high <- c("mystery", "historical-fiction", "thriller")
genre_low  <- c("psychology", "poetry", "science")

# Popular genres
df %>%
  filter(genre %in% genre_high, !is.na(post)) %>%
  ggplot(aes(x = date, y = proportion)) +
  facet_wrap(~ genre, nrow = 1, scales = "free_y") +
  geom_point(size = 3, alpha = 0.7, color = "#0072B2") +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "longdash", color = "#D55E00", linewidth = 1) +
  stat_smooth(method = "lm", aes(group = post),
              color = "#009E73", fill = "#009E7333") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = "", y = "Proportion of Giveaways",
       title = "Popular Genres") +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        panel.border = element_rect(color = "black", fill = NA))

# Niche genres
df %>%
  filter(genre %in% genre_low, !is.na(post)) %>%
  ggplot(aes(x = date, y = proportion)) +
  facet_wrap(~ genre, nrow = 1, scales = "free_y") +
  geom_point(size = 3, alpha = 0.7, color = "#0072B2") +
  geom_vline(xintercept = as.Date("2018-01-01"),
             linetype = "longdash", color = "#D55E00", linewidth = 1) +
  stat_smooth(method = "lm", aes(group = post),
              color = "#009E73", fill = "#009E7333") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(x = "", y = "Proportion of Giveaways",
       title = "Niche Genres") +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(size = 14, face = "bold"),
        panel.border = element_rect(color = "black", fill = NA))

# --- Estimate the Regression --- #
# GenreProportion_gt = beta1 Post_t x TopGenre_g
#                    + beta2 Post_t x BottomGenre_g
#                    + gamma_g + delta_t + epsilon_gt

# Model 1: Raw proportion as DV
model1 <- lm(proportion ~ post:above_q75 + post:below_q25
             + factor(genre) + factor(month),
             data = df)

tidy(model1) %>%
  filter(grepl("post", term))

# Model 2: Normalized proportion as DV (percentage change)
model2 <- lm(proportion_normalized ~ post:above_q75 + post:below_q25
             + factor(genre) + factor(month),
             data = df)

tidy(model2) %>%
  filter(grepl("post", term))
