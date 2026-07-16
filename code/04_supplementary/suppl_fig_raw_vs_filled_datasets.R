########################################################################################################################
# Project name:                       Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Project purpose:                    Reveal the ongoing change in the PMs variations and ratio fine-to-coarse changes 
# Code author name:                   Munkhtsetseg E
# Where am I (code path):             
# Code purpose:                       
# Location of data used in the code:  
# Location of images etc. produced:   
# Date last edited:                   2025-06-01
########################################################################################################################
# open needed R packages for entire code file ---------------------------------------------------------------------
# open needed R packages for entire code file ---------------------------------------------------------------------
library(ggplot2)
library(readr)
library(tidyverse)      # scale_y_break
library(here)
#source(here("code/00_setup/00_colors.R"))
library(scales)
library(ggpubr)
library(ggbreak)
library(patchwork)
library(ggrepel)

# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
####### input DATA 
data <- read.csv("data/df_processed.csv")
df <- read.csv("data/df_processed_filled.csv")
## add order and levels
data$Station.name <- factor(data$Station.name, 
                            levels = c("UB", "DZ",  "ZU", "SS"))  
levels(data$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')

df <- read.csv("data/df_processed_filled.csv")
df$Station.name <- factor(df$Station.name, 
                          levels = c("UB", "DZ",  "ZU", "SS"))  
levels(df$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')

data$Date <- as.Date(data$Date) 
df$Date <- as.Date(df$Date) 
df <- df |>
  filter(Year<2021)


# ============================================================
# VALIDATION SCATTER PLOTS — Raw vs Gap-filled
# pm10 vs pm10_deN.f | pm2.5 vs pm2.5_deN.f
# ============================================================

# ------------------------------------------------------------
# Step 1: Calculate r-ratio for both raw and filled
# ------------------------------------------------------------
df_compare <- df %>%
  mutate(
    pm10   = pm10   * 1000,   # ✅ unit conversion
    pm10_deN.f = pm10_deN.f * 1000,
    pm2.5 = pm2.5  * 1000,
    pm2.5_deN.f = pm2.5_deN.f * 1000
  ) %>%
  filter(!is.na(pm10), !is.na(pm2.5))   # only rows with raw data available

# ------------------------------------------------------------
# Step 2: Define comparison pairs
# PM2.5 and PM10 only (no r-ratio - removed as requested)
# ------------------------------------------------------------
validation_pairs <- list(
  list(x = "pm10",   y = "pm10_deN.f",
       xlab = bquote("Raw"~PM[10]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[10]~(mu*g~m^{-3})),
       title = bquote(PM[10]~": Raw vs Gap-filled")),
  list(x = "pm2.5",  y = "pm2.5_deN.f",
       xlab = bquote("Raw"~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[2.5]~(mu*g~m^{-3})),
       title = bquote(PM[2.5]~": Raw vs Gap-filled"))
)

# ------------------------------------------------------------
# Step 3: Scatter plot function with 1:1 reference line
# ------------------------------------------------------------
make_validation_plot <- function(pair, station) {
  col <- ifelse(station == "UB", "#937f52", "#c4b485")
  
  df_plot <- df_compare %>%
    filter(Station.name == station) %>%
    select(all_of(c(pair$x, pair$y))) %>%
    filter(is.finite(.data[[pair$x]]), is.finite(.data[[pair$y]]))
  
  if (nrow(df_plot) < 3) {
    return(ggplot() + theme_void() +
             labs(title = paste("No data:", station, pair$x)))
  }
  
  rng <- range(c(df_plot[[pair$x]], df_plot[[pair$y]]), na.rm = TRUE)
  
  ggplot(df_plot, aes(x = .data[[pair$x]], y = .data[[pair$y]])) +
    geom_abline(slope = 1, intercept = 0,
                linetype = "dashed", color = "grey50", linewidth = 0.5) +
    geom_point(size = 1.5, alpha = 0.5, color = col) +
    geom_smooth(method = "lm", se = TRUE, color = col, fill = col, alpha = 0.15) +
    stat_cor(method = "pearson", label.x.npc = "left", label.y.npc = "top",
             color = col, size = 3) +
    scale_x_continuous(limits = rng) +   # ✅ replace coord_equal()
    scale_y_continuous(limits = rng) +   # ✅ same range on both axes
    labs(title = pair$title, x = pair$xlab, y = pair$ylab) +
    theme_bw(base_size = 9) +
    theme(
      plot.title       = element_text(size = 9, face = "bold"),
      axis.title       = element_text(size = 8),
      panel.grid.minor = element_blank(),
      plot.margin      = margin(2, 4, 2, 2)
    )
}

# ------------------------------------------------------------
# Step 4: Build plots for UB and DZ (2 pairs x 2 stations = 4 plots)
# ------------------------------------------------------------
stations <- c("UB", "DZ")
all_plots <- list()
for (st in stations) {
  for (i in seq_along(validation_pairs)) {
    all_plots[[paste0(st, "_p", i)]] <- make_validation_plot(validation_pairs[[i]], st)
  }
}

# ------------------------------------------------------------
# Step 5: Combine — UB and DZ side by side, 2 cols each
# ------------------------------------------------------------
# ============================================================
# Step 5: Combine — tighter layout
# ============================================================

# Use plot_annotation title per sealed block instead of a separate title plot
UB_row <- (all_plots$UB_p1 | all_plots$UB_p2)
DZ_row <- (all_plots$DZ_p1 | all_plots$DZ_p2)

UB_block <- UB_row +
  plot_annotation(
    title = "UB",
    theme = theme(plot.title = element_text(size = 12, face = "bold", hjust = 0.5))
  )

DZ_block <- DZ_row +
  plot_annotation(
    title = "DZ",
    theme = theme(plot.title = element_text(size = 12, face = "bold", hjust = 0.5))
  )

UB_sealed <- wrap_elements(full = UB_block)
DZ_sealed <- wrap_elements(full = DZ_block)

final_validation <- (UB_sealed | DZ_sealed) +
  plot_annotation(
    title    = bquote("Validation: Raw vs Gap-filled"~PM[10]~"and"~PM[2.5]),
    subtitle = "Dashed line = 1:1 reference | UB & DZ stations",
    theme    = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10),
      plot.margin   = margin(2, 2, 2, 2)    # ← tight margins: top, right, bottom, left
    )
  ) &
  theme(plot.margin = margin(2, 2, 2, 2))   # ← apply tight margins to ALL inner panels too


final_validation

# ------------------------------------------------------------
# Step 6: Save
# ------------------------------------------------------------
ggsave(
  filename = here("output/figures/suppl_fig_validation_raw_vs_filled.png"),
  plot     = final_validation,
  width    = 7,
  height   = 3,
  dpi      = 300
)

# ============================================================
# SEASONAL VALIDATION — Raw vs Gap-filled (Winter & Spring)
# ============================================================

source(here("code/01_data_prep/01_load_clean.R"))

df_seasonal_compare <- df %>%
  filter(Season %in% c("Winter", "Spring")) %>%
  group_by(Station.name, Season_Year, Season) %>%
  dplyr::summarize(
    pm10_raw     = 1000*mean(pm10,         na.rm = TRUE),
    pm10_filled  = 1000*mean(pm10_deN.f,   na.rm = TRUE),
    pm2.5_raw    = 1000*mean(pm2.5,        na.rm = TRUE),
    pm2.5_filled = mean(pm2.5_deN.f*1000,  na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(Station.name %in% c("UB", "DZ")) %>%
  drop_na()

seasonal_pairs <- list(
  list(x = "pm10_raw",  y = "pm10_filled",
       xlab = bquote("Raw"~PM[10]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[10]~(mu*g~m^{-3})),
       title = bquote(PM[10])),
  list(x = "pm2.5_raw", y = "pm2.5_filled",
       xlab = bquote("Raw"~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote("Gap-filled"~PM[2.5]~(mu*g~m^{-3})),
       title = bquote(PM[2.5]))
)

make_seasonal_validation <- function(pair, station) {
  col <- ifelse(station == "UB", "#937f52", "#c4b485")
  
  df_plot <- df_seasonal_compare %>%
    filter(Station.name == station) %>%
    select(Season, all_of(c(pair$x, pair$y))) %>%
    filter(is.finite(.data[[pair$x]]), is.finite(.data[[pair$y]]))
  
  if (nrow(df_plot) < 3) {
    return(ggplot() + theme_void() + labs(title = paste("No data:", station)))
  }
  
  rng <- range(c(df_plot[[pair$x]], df_plot[[pair$y]]), na.rm = TRUE)
  
  ggplot(df_plot, aes(x = .data[[pair$x]], y = .data[[pair$y]], color = Season)) +
    geom_abline(slope = 1, intercept = 0,
                linetype = "dashed", color = "grey50", linewidth = 0.5) +
    geom_point(size = 2, alpha = 0.7) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.6) +
    stat_cor(method = "pearson", label.x.npc = "left", label.y.npc = "top",
             size = 2.8, show.legend = FALSE) +
    scale_color_manual(values = c("Winter" = "#5B9BD5", "Spring" = "#70AD47")) +
    #coord_equal(xlim = rng, ylim = rng) +
    scale_x_continuous(limits = rng) +   # ✅ replace coord_equal()
    scale_y_continuous(limits = rng) +   # ✅ same range on both axes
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



# Build seasonal plots
seas_plots <- list()
for (st in stations) {
  for (i in seq_along(seasonal_pairs)) {
    seas_plots[[paste0(st, "_p", i)]] <- make_seasonal_validation(seasonal_pairs[[i]], st)
  }
}

UB_seas_row <- (seas_plots$UB_p1 | seas_plots$UB_p2)
DZ_seas_row <- (seas_plots$DZ_p1 | seas_plots$DZ_p2)

UB_seas_block <- (UB_title / UB_seas_row) + plot_layout(heights = c(0.08, 1))
DZ_seas_block <- (DZ_title / DZ_seas_row) + plot_layout(heights = c(0.08, 1))

final_seasonal <- (wrap_elements(full = UB_seas_block) | wrap_elements(full = DZ_seas_block)) +
  plot_annotation(
    title    = bquote("Seasonal Validation: Raw vs Gap-filled"~PM[10]~"and"~PM[2.5]),
    subtitle = "Dashed line = 1:1 reference | Colors = Season | UB & DZ stations",
    theme    = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10)
    )
  )

final_seasonal

ggsave(
  filename = here("output/figures/suppl_fig_seasonal_validation_raw_vs_filled.png"),
  plot     = final_seasonal,
  width    = 8,
  height   = 4,
  dpi      = 300
)
