########################################################################################################################
# Project name:   Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Code author:    Munkhtsetseg E
# Date:           2025-06-01
# Purpose:        Seasonal correlation analysis (PM2.5, r-ratio) with data-availability filtering
########################################################################################################################

# ============================================================
# LIBRARIES
# ============================================================
library(ggplot2)
library(readr)
library(tidyverse)
library(here)
library(scales)
library(ggpubr)
library(ggbreak)
library(patchwork)
library(ggrepel)

# ============================================================
# INPUT DATA — shared loader (data, df, df$Season, df$Season_Year)
# ============================================================
source(here("code/01_data_prep/01_load_clean.R"))

# ============================================================
# STEP 1 — CHECK RAW DATA AVAILABILITY (Winter & Spring)
# ============================================================
df_availability <- df %>%
  filter(Season %in% c("Winter", "Spring"), Station.name %in% c("UB", "DZ")) %>%
  group_by(Station.name, Season, Season_Year) %>%
  dplyr::summarize(
    n_total    = n(),
    n_both_raw = sum(!is.na(pm10) & !is.na(pm2.5)),
    pct_avail  = round(100 * n_both_raw / n_total, 1),
    .groups = "drop"
  )

print(df_availability, n = Inf)

# Visualize availability
availability_plot <- ggplot(df_availability,
                            aes(x = factor(Season_Year), y = n_both_raw, fill = Season)) +
  geom_col(position = "dodge") +
  facet_wrap(~Station.name, scales = "free_y") +
  scale_fill_manual(values = c("Winter" = "#2a78d6", "Spring" = "#1baf7a")) +
  labs(
    title = "Raw hourly observations with both PM10 and PM2.5 present",
    x     = "Year",
    y     = "Number of hourly observations",
    fill  = "Season"
  ) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(availability_plot)

ggsave(here("output/figures/suppl_fig05a_raw_data_availability.png"),
       plot = availability_plot, width = 10, height = 5, dpi = 300)

# Flag low-confidence years
low_conf_years <- df_availability %>%
  filter(n_both_raw < 500) %>%
  select(Station.name, Season, Season_Year, n_both_raw)

cat("\n=== Low-confidence Season_Year groups (< 500 raw obs) ===\n")
print(low_conf_years, n = Inf)

# ============================================================
# STEP 2 — SEASONAL AVERAGES, FILTERED by minimum raw observation count
# ============================================================
MIN_OBS <- 672   # adjust threshold based on Step 1 results

df_seasonal <- df %>%
  group_by(Station.name, Season_Year, Season) %>%
  filter(sum(!is.na(pm10) & !is.na(pm2.5)) >= MIN_OBS) %>%
  dplyr::summarize(
    Seasonal_avg.WD    = mean(WD_deN.f,                na.rm = TRUE),
    Seasonal_avg.WS    = mean(WS_deN.f,                na.rm = TRUE),
    Seasonal_avg.VIS   = mean(Visibility_deNormalized,  na.rm = TRUE),
    Seasonal_avg.pm10  = mean(pm10_deN.f,              na.rm = TRUE),
    Seasonal_avg.pm2.5 = mean(pm2.5_deN.f,             na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    Seasonal_avg.r = Seasonal_avg.pm2.5 / Seasonal_avg.pm10,
    Seasonal_avg.r = if_else(Seasonal_avg.r > 1,   1,        Seasonal_avg.r),  # cap at 1
    Seasonal_avg.r = if_else(Seasonal_avg.r < 0.5, NA_real_, Seasonal_avg.r)   # below 0.5 -> NA
  )

cat("\n=== Seasonal years RETAINED after filtering ===\n")
df_seasonal %>%
  filter(Station.name %in% c("UB", "DZ")) %>%
  count(Station.name, Season) %>%
  print()

# ============================================================
# STEP 3 — EXTRACT SEASONS
# ============================================================
df_winter <- df_seasonal %>%
  filter(Season == "Winter") %>%
  select(Station.name, Season_Year,
         `pm2.5 DJF` = Seasonal_avg.pm2.5,
         `r DJF`     = Seasonal_avg.r)

df_spring <- df_seasonal %>%
  filter(Season == "Spring") %>%
  select(Station.name, Season_Year,
         `pm2.5 MAM` = Seasonal_avg.pm2.5,
         `r *MAM`    = Seasonal_avg.r)

df_summer <- df_seasonal %>%
  filter(Season == "Summer") %>%
  select(Station.name, Season_Year,
         `r JJA` = Seasonal_avg.r)

# ============================================================
# STEP 4 — JOIN seasons (Winter Y pairs with Spring Y, Summer Y)
# ============================================================
df_corr <- df_winter %>%
  left_join(df_spring, by = c("Station.name", "Season_Year")) %>%
  left_join(df_summer, by = c("Station.name", "Season_Year")) %>%
  filter(Station.name %in% c("UB", "DZ")) %>%
  drop_na()

cat("\n=== Years retained in final df_corr (post filtering) ===\n")
df_corr %>% count(Station.name)
df_corr %>% select(Station.name, Season_Year) %>% arrange(Station.name, Season_Year) %>% print(n = Inf)

# ============================================================
# STEP 5 — WIDE FORMAT FOR SCATTER PLOTS
# ============================================================
df_wide <- df_corr %>%
  rename(
    pm2.5_Winter = `pm2.5 DJF`,
    pm2.5_Spring = `pm2.5 MAM`,
    r_Spring     = `r *MAM`,
    r_Summer     = `r JJA`
  )

# ============================================================
# STEP 6 — SPLIT BY STATION FOR CORRPLOT
# ============================================================
df_corr_UB <- df_corr %>%
  filter(Station.name == "UB") %>%
  select(`pm2.5 DJF`, `pm2.5 MAM`, `r *MAM`, `r JJA`)

df_corr_DZ <- df_corr %>%
  filter(Station.name == "DZ") %>%
  select(`pm2.5 DJF`, `pm2.5 MAM`, `r *MAM`, `r JJA`)

cat("\n=== UB Correlation Matrix (post filtering) ===\n")
print(round(cor(df_corr_UB, use = "complete.obs"), 2))

cat("\n=== DZ Correlation Matrix (post filtering) ===\n")
print(round(cor(df_corr_DZ, use = "complete.obs"), 2))

# ============================================================
# STEP 7 — SCATTER PLOT DEFINITIONS
# ============================================================
plot_pairs <- list(
  list(x = "pm2.5_Winter", y = "pm2.5_Spring",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~PM[2.5]~(mu*g~m^{-3}))),
  list(x = "pm2.5_Winter", y = "r_Spring",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~italic(r)*"-ratio")),
  list(x = "pm2.5_Winter", y = "r_Summer",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Summer~italic(r)*"-ratio")),
  list(x = "pm2.5_Spring", y = "r_Spring",
       xlab = bquote(Spring~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~italic(r)*"-ratio")),
  list(x = "pm2.5_Spring", y = "r_Summer",
       xlab = bquote(Spring~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Summer~italic(r)*"-ratio")),
  list(x = "r_Spring", y = "r_Summer",
       xlab = bquote(Spring~italic(r)*"-ratio"),
       ylab = bquote(Summer~italic(r)*"-ratio"))
)

make_scatter <- function(pair, station) {
  col <- ifelse(station == "UB", "#937f52", "#c4b485")
  df_plot <- df_wide %>% filter(Station.name == station)
  
  ggplot(df_plot, aes_string(x = pair$x, y = pair$y)) +
    geom_point(size = 2.5, alpha = 0.8, color = col) +
    geom_smooth(method = "lm", se = TRUE, alpha = 0.15, color = col, fill = col) +
    stat_cor(method = "pearson", label.x.npc = "left", label.y.npc = "top",
             color = col, size = 3) +
    labs(x = pair$xlab, y = pair$ylab) +
    theme_bw(base_size = 9) +
    theme(
      axis.title.x     = element_text(size = 8),
      axis.title.y     = element_text(size = 8),
      panel.grid.minor = element_blank()
    )
}

# ============================================================
# STEP 8 — BUILD ALL SCATTER PLOTS
# ============================================================
UB_p1 <- make_scatter(plot_pairs[[1]], "UB")
UB_p2 <- make_scatter(plot_pairs[[2]], "UB")
UB_p3 <- make_scatter(plot_pairs[[3]], "UB")
UB_p4 <- make_scatter(plot_pairs[[4]], "UB")
UB_p5 <- make_scatter(plot_pairs[[5]], "UB")
UB_p6 <- make_scatter(plot_pairs[[6]], "UB")

DZ_p1 <- make_scatter(plot_pairs[[1]], "DZ")
DZ_p2 <- make_scatter(plot_pairs[[2]], "DZ")
DZ_p3 <- make_scatter(plot_pairs[[3]], "DZ")
DZ_p4 <- make_scatter(plot_pairs[[4]], "DZ")
DZ_p5 <- make_scatter(plot_pairs[[5]], "DZ")
DZ_p6 <- make_scatter(plot_pairs[[6]], "DZ")

# ============================================================
# STEP 9 — ASSEMBLE WITH TITLES (sealed blocks avoid layout bugs)
# ============================================================
UB_row <- (UB_p1        | UB_p2        | UB_p3) /
  (plot_spacer() | UB_p4        | UB_p5) /
  (plot_spacer() | plot_spacer() | UB_p6)

DZ_row <- (DZ_p1        | DZ_p2        | DZ_p3) /
  (plot_spacer() | DZ_p4        | DZ_p5) /
  (plot_spacer() | plot_spacer() | DZ_p6)

UB_panel <- UB_row +
  plot_annotation(title = "UB",
                  theme = theme(plot.title = element_text(size = 12, face = "bold", hjust = 0.5)))

DZ_panel <- DZ_row +
  plot_annotation(title = "DZ",
                  theme = theme(plot.title = element_text(size = 12, face = "bold", hjust = 0.5)))

UB_sealed <- wrap_elements(full = UB_panel)
DZ_sealed <- wrap_elements(full = DZ_panel)

final_scatter <- (UB_sealed | plot_spacer() | DZ_sealed) +
  plot_layout(widths = c(1, 0.05, 1)) +
  plot_annotation(
    title    = bquote("Seasonal"~PM[2.5]~"and"~italic(r)*"-ratio correlations"),
    subtitle = paste0("UB & DZ stations | Pearson R | Years filtered to ≥", MIN_OBS,
                      " raw hourly obs"),
    theme    = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10)
    )
  )

# ============================================================
# SEASONAL VALIDATION (Raw vs Gap-filled) — using MIN_OBS filter
# ============================================================
MIN_OBS <- 672   # 28 days *24 hour = 672 same threshold used in the correlation analysis

# ------------------------------------------------------------
# Step 1: Seasonal raw vs filled averages, filtered by raw n
# ------------------------------------------------------------
df_seasonal_compare <- df %>%
  filter(Season %in% c("Winter", "Spring")) %>%
  group_by(Station.name, Season_Year, Season) %>%
  filter(sum(!is.na(pm10) & !is.na(pm2.5)) >= MIN_OBS) %>%   # ← filter applied here
  dplyr::summarize(
    pm10_raw     = mean(pm10*1000,         na.rm = TRUE),
    pm10_filled  = mean(pm10_deN.f*1000,   na.rm = TRUE),
    pm2.5_raw    = mean(pm2.5*1000,        na.rm = TRUE),
    pm2.5_filled = mean(pm2.5_deN.f*1000,  na.rm = TRUE),
    n_obs        = sum(!is.na(pm10) & !is.na(pm2.5)),
    .groups = "drop"
  ) %>%
  mutate(
    r_raw    = if_else(pm10_raw    > 0, pm2.5_raw    / pm10_raw,    NA_real_),
    r_filled = if_else(pm10_filled > 0, pm2.5_filled / pm10_filled, NA_real_)
  ) %>%
  filter(Station.name %in% c("UB", "DZ")) %>%
  drop_na()

cat("=== Season_Year groups retained after MIN_OBS filter ===\n")
df_seasonal_compare %>%
  count(Station.name, Season) %>%
  print()

# ------------------------------------------------------------
# Step 2: Define comparison pairs
# ------------------------------------------------------------
validation_pairs <- list(
  list(x = "pm10_raw",  y = "pm10_filled",
       xlab = bquote("Raw"~PM[10]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[10]~(mu*g~m^{-3})),
       title = bquote(PM[10])),
  list(x = "pm2.5_raw", y = "pm2.5_filled",
       xlab = bquote("Raw"~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[2.5]~(mu*g~m^{-3})),
       title = bquote(PM[2.5])),
  list(x = "r_raw",     y = "r_filled",
       xlab = bquote("Raw"~italic(r)*"-ratio"),
       ylab = bquote("Gap-filled"~italic(r)*"-ratio"),
       title = bquote(italic(r)*"-ratio"))
)

# ------------------------------------------------------------
# Step 3: Plot function
# ------------------------------------------------------------
make_seasonal_validation <- function(pair, station) {
  df_plot <- df_seasonal_compare %>%
    filter(Station.name == station) %>%
    select(Season, all_of(c(pair$x, pair$y))) %>%
    filter(is.finite(.data[[pair$x]]), is.finite(.data[[pair$y]]))
  
  if (nrow(df_plot) < 3) {
    return(ggplot() + theme_void() + labs(title = paste("No data:", station)))
  }
  
  rng <- range(c(df_plot[[pair$x]], df_plot[[pair$y]]), na.rm = TRUE)
  
  ggplot(df_plot, aes_string(x = pair$x, y = pair$y, color = "Season")) +
    geom_abline(slope = 1, intercept = 0,
                linetype = "dashed", color = "grey50", linewidth = 0.5) +
    geom_point(size = 2, alpha = 0.7) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.6) +
    stat_cor(method = "pearson",
             label.x.npc = "left",
             label.y.npc = "top",
             size = 2.8,
             show.legend = FALSE) +
    scale_color_manual(values = c("Winter" = "#5B9BD5", "Spring" = "#70AD47")) +
    coord_equal(xlim = rng, ylim = rng) +
    labs(title = pair$title, x = pair$xlab, y = pair$ylab) +
    theme_bw(base_size = 9) +
    theme(
      plot.title       = element_text(size = 9, face = "bold"),
      axis.title       = element_text(size = 8),
      legend.position  = "bottom",
      legend.title     = element_blank(),
      panel.grid.minor = element_blank()
    )
}

# ------------------------------------------------------------
# Step 4: Build all 6 plots
# ------------------------------------------------------------
stations <- c("UB", "DZ")
all_plots <- list()
for (st in stations) {
  for (i in seq_along(validation_pairs)) {
    key <- paste0(st, "_p", i)
    all_plots[[key]] <- make_seasonal_validation(validation_pairs[[i]], st)
  }
}

# ------------------------------------------------------------
# Step 5: Assemble — title per row, sealed blocks
# ------------------------------------------------------------
UB_row <- (all_plots$UB_p1 | all_plots$UB_p2 | all_plots$UB_p3) +
  plot_annotation(
    title = "UB",
    theme = theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
  )

DZ_row <- (all_plots$DZ_p1 | all_plots$DZ_p2 | all_plots$DZ_p3) +
  plot_annotation(
    title = "DZ",
    theme = theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))
  )

UB_sealed <- wrap_elements(full = UB_row)
DZ_sealed <- wrap_elements(full = DZ_row)

final_validation <- UB_sealed / DZ_sealed +
  plot_annotation(
    title    = "Seasonal Validation: Raw vs Gap-filled (Winter & Spring)",
    subtitle = paste0("Dashed line = 1:1 reference | Colors = Season | UB & DZ | Years filtered to ≥",
                      MIN_OBS, " raw hourly obs"),
    theme    = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10)
    )
  )

final_validation

# ------------------------------------------------------------
# Step 6: Save
# ------------------------------------------------------------
ggsave(
  filename = here("output/figures/suppl_fig05b_seasonal_validation.png"),
  plot     = final_validation,
  width    = 14,
  height   = 9,
  dpi      = 300
)

