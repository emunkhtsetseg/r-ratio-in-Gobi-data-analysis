########################################################################################################################
# Project name:    Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Script purpose:  Shared data loading + season derivation, sourced by scripts that need standard
#                  meteorological Winter/Spring/Summer/Autumn seasons with the Season_Year fix
#                  (December observations belong to the FOLLOWING year's winter).
#
# This is opt-in, not automatic. Only fig04.R and fig06_correlation_matrix.R use the standard
# Season/Season_Year definition and have been updated to source this file. fig05.R defines its
# own different, custom season grouping (NOV-FEB / MAR-JUN / JUL-OCT) for one specific plot and
# does NOT use this file - don't redirect it here, that would change its analysis.
#
# Usage in a script that needs it:
#   library(here)
#   source(here("code/01_data_prep/01_load_clean.R"))
#   # now `data` and `df` are available, df already has Season and Season_Year
########################################################################################################################
library(here)
library(tidyverse)
# ============================================================
# INPUT DATA
# ============================================================
data <- read.csv(here("data/df_processed.csv"))
df   <- read.csv(here("data/df_processed_filled.csv"))

# ============================================================
# FACTOR LEVELS
# ============================================================
data$Station.name <- factor(data$Station.name,
                            levels = c("UB", "DZ", "ZU", "SS"))

df$Station.name <- factor(df$Station.name,
                          levels = c("UB", "DZ", "ZU", "SS"))

# ============================================================
# DATE & SEASON — with Season_Year fix
# Step 1: Year/Month always derived fresh from Date.
# Step 2: Season_Year is computed in a SEPARATE mutate() so it
#         reads the just-created Year column, not a stale one.
#         December belongs to the following year's winter, e.g.
#         Dec 2008 + Jan/Feb 2009 are all Season_Year = 2009.
# ============================================================
data$Date <- as.Date(data$Date)
df$Date   <- as.Date(df$Date)

df <- df %>%
  filter(Year < 2021) %>%
  mutate(
    Year   = year(Date),
    Month  = month(Date),
    Season = case_when(
      Month %in% c(12, 1, 2)  ~ "Winter",
      Month %in% c(3, 4, 5)   ~ "Spring",
      Month %in% c(6, 7, 8)   ~ "Summer",
      Month %in% c(9, 10, 11) ~ "Autumn"
    )
  ) %>%
  mutate(
    Season_Year = case_when(
      Month == 12 ~ Year + 1,
      TRUE        ~ Year
    )
  )

df$Season <- factor(df$Season,
                    levels = c("Winter", "Spring", "Summer", "Autumn"))
