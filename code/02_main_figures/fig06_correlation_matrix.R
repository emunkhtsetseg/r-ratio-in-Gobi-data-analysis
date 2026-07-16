########################################################################################################################
# Project name:   Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Code author:    Munkhtsetseg E
# Date:           2025-06-01
########################################################################################################################

# ============================================================
# LIBRARIES
# ============================================================
library(ggplot2)
library(readr)
library(tidyverse)
library(here)
#source(here("code/00_setup/00_colors.R"))
library(scales)
library(ggpubr)
library(ggbreak)
library(patchwork)
library(ggrepel)
library(corrplot)
library(Hmisc)
library(psych)

# ============================================================
# INPUT DATA — shared loader (data, df, df$Season, df$Season_Year)
# ============================================================
source(here("code/01_data_prep/01_load_clean.R"))

# ============================================================
# SEASONAL AVERAGES
# ============================================================
df_seasonal <- df %>%
  group_by(Station.name, Season_Year, Season) %>%
  dplyr::summarize(
    Seasonal_avg.WD    = mean(WD_deN.f,                na.rm = TRUE),
    Seasonal_avg.WS    = mean(WS_deN.f,                na.rm = TRUE),
    Seasonal_avg.VIS   = mean(Visibility_deNormalized,  na.rm = TRUE),
    Seasonal_avg.pm10  = mean(pm10_deN.f,              na.rm = TRUE),
    Seasonal_avg.pm2.5 = mean(pm2.5_deN.f,             na.rm = TRUE),
    .groups = "drop"
  ) %>%
#  mutate(
#    Seasonal_avg.r = Seasonal_avg.pm2.5 / Seasonal_avg.pm10,
#    Seasonal_avg.r = if_else(Seasonal_avg.r > 1, 1, Seasonal_avg.r)  # cap at 1
#    )
mutate(
  Seasonal_avg.r = case_when(
    Seasonal_avg.pm2.5 / Seasonal_avg.pm10 > 1   ~ 1,
    Seasonal_avg.pm2.5 / Seasonal_avg.pm10 < 0.4 ~ NA_real_,
    TRUE ~ Seasonal_avg.pm2.5 / Seasonal_avg.pm10
  )
)


# ============================================================
# EXTRACT SEASONS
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
# JOIN — Winter 2009 pairs with Spring 2009 & Summer 2009
# ============================================================
df_corr <- df_winter %>%
  left_join(df_spring, by = c("Station.name", "Season_Year")) %>%
  left_join(df_summer, by = c("Station.name", "Season_Year")) %>%
  filter(Station.name %in% c("UB", "DZ")) %>%
  drop_na()

# ============================================================
# WIDE FORMAT FOR SCATTER PLOTS
# ============================================================
df_wide <- df_corr %>%
  rename(
    pm2.5_Winter = `pm2.5 DJF`,
    pm2.5_Spring = `pm2.5 MAM`,
    r_Spring     = `r *MAM`,
    r_Summer     = `r JJA`
  )

# ============================================================
# SPLIT BY STATION — for corrplot
# ============================================================
df_corr_UB <- df_corr %>%
  filter(Station.name == "UB") %>%
  select(`pm2.5 DJF`, `pm2.5 MAM`, `r *MAM`, `r JJA`)

df_corr_DZ <- df_corr %>%
  filter(Station.name == "DZ") %>%
  select(`pm2.5 DJF`, `pm2.5 MAM`, `r *MAM`, `r JJA`)

# ============================================================
# VERIFY — print matrices before plotting
# ============================================================
cat("=== UB Correlation Matrix ===\n")
print(round(cor(df_corr_UB, use = "complete.obs"), 2))

cat("\n=== DZ Correlation Matrix ===\n")
print(round(cor(df_corr_DZ, use = "complete.obs"), 2))

# ============================================================
# CORRELATION MATRICES & P-VALUES
# ============================================================
corr_matrix_UB <- cor(df_corr_UB, use = "complete.obs")
corr_matrix_DZ <- cor(df_corr_DZ, use = "complete.obs")

pvalues_UB <- rcorr(as.matrix(df_corr_UB))
pvalues_DZ <- rcorr(as.matrix(df_corr_DZ))

pvalues_UB$P[is.na(pvalues_UB$P)] <- 1
pvalues_DZ$P[is.na(pvalues_DZ$P)] <- 1
trace(corrplot,edit=TRUE)
# Source - https://stackoverflow.com/a/69557495
# Posted by captcoma
# Retrieved 2026-06-29, License - CC BY-SA 4.0

# adjust text(X,Y ...) according to your needs, here +0.25 is added to the Y-position    
#place_points = function(sig.locs, point) {
#  text(pos.pNew[, 1][sig.locs], (pos.pNew[, 2][sig.locs])+0.25, 
#       labels = point, col = pch.col, cex = pch.cex, 
#       lwd = 2)
  

# ============================================================
# CORRPLOT — UB
# ============================================================
png(here("output/figures/fig06_corrmatrix_UB.png"), res = 300, width = 1000, height = 1000, pointsize = 10)
corrplot(corr_matrix_UB,
         diag        = FALSE,
         col         = COL1("YlOrBr", n = 5),
         method      = "square",
         cl.length   = 6,
         addCoef.col = "grey",
         type        = "upper",
         cl.pos      = "b",
         tl.col      = "black",
         tl.pos      = "n",
         tl.srt      = 0,
         order       = "alphabet",
         tl.offset   = 1,
         p.mat       = pvalues_UB$P,
         addrect     = 2,
         insig       = "label_sig",
         sig.level   = c(0.001, 0.01, 0.05),
         pch.cex     = 1.9,
         pch.col     = "white",
         mar         = c(0, 0, 1, 0))
dev.off()

# ============================================================
# CORRPLOT — DZ
# ============================================================
png(here("output/figures/fig06_corrmatrix_DZ.png"), res = 300, width = 1000, height = 1000, pointsize = 10)
corrplot(corr_matrix_DZ,
         diag        = FALSE,
         col         = COL1("YlOrBr", n = 5),
         method      = "square",
         cl.length   = 6,
         addCoef.col = "lightgrey",
         type        = "upper",
         cl.pos      = "b",
         tl.col      = "black",
         tl.pos      = "n",
         tl.srt      = 0,
         order       = "alphabet",
         tl.offset   = 1,
         p.mat       = pvalues_DZ$P,
         addrect     = 2,
         insig       = "label_sig",
         sig.level   = c(0.001, 0.01, 0.05),
         pch.cex     = 1.9,
         pch.col     = "white",
         mar         = c(0, 0, 1, 1))
dev.off()

# ============================================================
# SCATTER PLOTS — define pairs
# ============================================================
plot_pairs <- list(
  # Row 1: Winter PM2.5 as X
  list(x    = "pm2.5_Winter",
       y    = "pm2.5_Spring",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~PM[2.5]~(mu*g~m^{-3}))),
  list(x    = "pm2.5_Winter",
       y    = "r_Spring",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~italic(r)*"-ratio")),
  list(x    = "pm2.5_Winter",
       y    = "r_Summer",
       xlab = bquote(Winter~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Summer~italic(r)*"-ratio")),
  # Row 2: Spring PM2.5 as X
  list(x    = "pm2.5_Spring",
       y    = "r_Spring",
       xlab = bquote(Spring~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Spring~italic(r)*"-ratio")),
  list(x    = "pm2.5_Spring",
       y    = "r_Summer",
       xlab = bquote(Spring~PM[2.5]~(mu*g~m^{-3})),
       ylab = bquote(Summer~italic(r)*"-ratio")),
  # Row 3: Spring r-ratio as X
  list(x    = "r_Spring",
       y    = "r_Summer",
       xlab = bquote(Spring~italic(r)*"-ratio"),
       ylab = bquote(Summer~italic(r)*"-ratio"))
)

# ============================================================
# SCATTER FUNCTION
# ============================================================
make_scatter <- function(pair, station) {
  col <- ifelse(station == "UB", "#937f52", "#c4b485")
  
  df_plot <- df_wide %>% filter(Station.name == station)
  
  ggplot(df_plot, aes_string(x = pair$x, y = pair$y)) +
    geom_point(size = 2.5, alpha = 0.8, color = col) +
    geom_smooth(method = "lm", se = TRUE, alpha = 0.15,
                color = col, fill = col) +
    stat_cor(method      = "pearson",
             label.x.npc = "left",
             label.y.npc = "top",
             color        = col,
             size         = 3) +
    labs(x = pair$xlab, y = pair$ylab) +
    theme_bw(base_size = 9) +
    theme(
      axis.title.x     = element_text(size = 12),
      axis.title.y     = element_text(size = 12),
      panel.grid.minor = element_blank()
    )
}

# ============================================================
# BUILD ALL SCATTER PLOTS
# ============================================================
empty <- ggplot() + theme_void()

# UB
UB_p1 <- make_scatter(plot_pairs[[1]], "UB")
UB_p2 <- make_scatter(plot_pairs[[2]], "UB")
UB_p3 <- make_scatter(plot_pairs[[3]], "UB")
UB_p4 <- make_scatter(plot_pairs[[4]], "UB")
UB_p5 <- make_scatter(plot_pairs[[5]], "UB")
UB_p6 <- make_scatter(plot_pairs[[6]], "UB")


# DZ
DZ_p1 <- make_scatter(plot_pairs[[1]], "DZ")
DZ_p2 <- make_scatter(plot_pairs[[2]], "DZ")
DZ_p3 <- make_scatter(plot_pairs[[3]], "DZ")
DZ_p4 <- make_scatter(plot_pairs[[4]], "DZ")
DZ_p5 <- make_scatter(plot_pairs[[5]], "DZ")
DZ_p6 <- make_scatter(plot_pairs[[6]], "DZ")

# ============================================================
# ASSEMBLE — UB / DZ titles on TOP of each panel
# ============================================================
empty <- ggplot() + theme_void()

# Title plots — horizontal, on top
UB_title <- ggplot() +
  annotate("text", x = 0.5, y = 0.5,
           label    = "UB",
           size     = 5,
           fontface = "bold") +
  theme_void()

DZ_title <- ggplot() +
  annotate("text", x = 0.5, y = 0.5,
           label    = "DZ",
           size     = 5,
           fontface = "bold") +
  theme_void()

# ============================================================
# ASSEMBLE PANELS — title row on TOP
# ============================================================
UB_panel <-
  UB_title /                              # ← title on top
  ((UB_p1 | UB_p2 | UB_p3) /
     (empty  | UB_p4 | UB_p5) /
     (empty  | empty  | UB_p6)) +
  plot_layout(heights = c(0.05, 1))       # ← narrow title row

DZ_panel <-
  DZ_title /                              # ← title on top
  ((DZ_p1 | DZ_p2 | DZ_p3) /
     (empty  | DZ_p4 | DZ_p5) /
     (empty  | empty  | DZ_p6)) +
  plot_layout(heights = c(0.05, 1))

# ============================================================
# COMBINE UB + DZ SIDE BY SIDE
# ============================================================
final_scatter <- (UB_panel | plot_spacer() | DZ_panel) +
  plot_layout(widths = c(1, 0.05, 1)) +
  plot_annotation(
    title    = bquote("Seasonal"~PM[2.5]~"and"~italic(r)*"-ratio correlations"),
    subtitle = "UB & DZ stations  |  Pearson R  |  Winter-Spring-Summer alignment",
    theme    = theme(
      plot.title    = element_text(size = 12, face = "bold"),
      plot.subtitle = element_text(size = 10)
    )
  )

final_scatter

# ============================================================
# SAVE
# ============================================================
ggsave(
  filename = here("output/figures/fig06_scatter_seasonal_UB_DZ.png"),
  plot     = final_scatter,
  width    = 18,
  height   = 10,
  dpi      = 300, 
  scale=0.9
)

