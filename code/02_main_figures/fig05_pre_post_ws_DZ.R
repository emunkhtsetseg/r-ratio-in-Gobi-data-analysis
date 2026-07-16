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
########################### Plotting
x <- c("DJF", "MAM", "JJA","SON")
df <- df %>%
  mutate(
    Year = year(Date),
    Month = month(Date),
    Season = case_when(
      Month %in% c(12, 1, 2) ~ 'Winter',
      Month %in% c(3, 4, 5) ~ 'Spring',
      Month %in% c(6, 7, 8) ~ 'Summer',
      Month %in% c(9, 10, 11) ~ 'Autumn'
    )
  )
df$Season <- factor(df$Season, 
                    levels = c('Winter', 'Spring', 'Summer', 'Autumn')) 



df <- df %>%
  mutate(
    Year_cut = case_when(
      Year %in% c(2008:2013) ~ 'I',
      Year %in% c(2014:2020) ~ 'II'
    )
  )

df_DZ_spring <- df |>
  filter(Station.name == "DZ" & Season == "Spring" & WS_deN.f >=6 
         ) |>
  mutate(
    WS_bin = case_when(
      WS_deN.f <= 8 ~ '6-8',
      WS_deN.f >8 & WS_deN.f <= 10 ~ '8-10',
      WS_deN.f >10 & WS_deN.f <= 13 ~ '10-13',
      WS_deN.f >13  ~ '>13',
    )
  )

df_DZ_spring$WS_bin <- factor(df_DZ_spring$WS_bin, 
                    levels = c('6-8', '8-10', '10-13', '>13')) 


view(df_DZ_spring)
p3 <- df_DZ_spring |>
  ggplot(aes(x= WS_bin, y=pm2.5*100/pm10, fill = Year_cut)) +
  geom_boxplot(  outlier.shape = 19,
                 outlier.size = 0.6,
                 outlier.stroke = 0.5,
                 outlier.alpha = NULL,) +
 # stat_summary(geom = "bar", fun = "mean", 
 #              position = position_dodge2(preserve = "single", padding = 0), color = "black", size = 0.3, width =0.66) +
 # stat_summary(aes(label=round(..y..,0)), fun.y=mean, geom="text", size=6, hjust = -0.01, color="black") +
  labs(y = 'r-Ratio (%)', x= 'Wind speed (m/s)') +
  scale_fill_manual(values = c("#51ADA2", "#A70928" )) +
#facet_wrap(~Year_cut) +
  scale_y_continuous(limits = c(0, 100), expand = c(0,0)) +
  theme_minimal() +
  theme(
    axis.text = element_text(family = "Loretta",color = "black", size = 12),
    #plot.subtitle = element_text(family = "Montserrat", size = 12, face = "bold"),
    #plot.title = element_textbox_simple(margin = margin(0,0,15,0), lineheight = 1.1),
    panel.background = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(), 
    axis.line = element_line(color = "black", size = 0.5, 
                             arrow = arrow(length = unit(0, "mm"))),
    axis.ticks.length = unit(2, "mm"),
    axis.ticks = element_line(color = "black", size = 0.3),
   # axis.ticks.x = element_blank(),
  #  axis.text.x = element_blank(), 
  #  axis.title.x = element_blank(),
    axis.title.y = element_text(angle = 0),
    strip.placement = "none",
    strip.background = element_blank(),
    # strip.text.y.left = element_text(angle=0, family = "Montserrat", size = 12),
    # plot.title.position = "plot",
    legend.position = "none"
  )

p3
ggsave(here("output/figures/conc_fig01_windspeed_v1.png"), p3,  dpi =300, height = 2, width =3.5) # switch the color. Өнгийг нь солиод хадгалахгүй бол, өсөлт бууралт зохисгүй
ggsave(here("output/figures/conc_fig01_windspeed_v2_labeled.png"), p3,  dpi =300, height = 2, width =3.5) # switch the color. Өнгийг нь солиод хадгалахгүй бол, өсөлт бууралт зохисгүй


p3 <- df_DZ_spring |>
  ggplot(aes(x = WS_bin, y = pm2.5 * 100 / pm10, fill = Year_cut)) +
  geom_boxplot(
    outlier.shape  = 19,
    outlier.size   = 0.6,
    outlier.stroke = 0.5,
    outlier.alpha  = NULL
  ) +
  # ============================================================
# STATISTICAL SIGNIFICANCE — between Year_cut (I vs II)
# within each WS_bin group
# ============================================================
stat_compare_means(
  aes(group = Year_cut),
  method       = "wilcox.test",   # non-parametric — better for skewed PM data
  label        = "p.signif",      # shows * ** *** ns
  label.y      = 95,              # position above boxes
  size         = 4,
  hide.ns      = FALSE            # set TRUE to hide "ns"
) +
  labs(
    y        = "r-Ratio (%)",
    x        = expression("Wind speed (m " * s^{-1} * ")"),
    fill     = "Period",
    caption  = "Wilcoxon rank-sum test: *p<0.05  **p<0.01  ***p<0.001  ns = not significant"
  ) +
  scale_fill_manual(
    values = c("I"  = "#51ADA2",
               "II" = "#A70928"),
    labels = c("I"  = "2008–2013",
               "II" = "2014–2020")
  ) +
  scale_y_continuous(limits = c(0, 102), expand = c(0, 0)) +  # extend to show sig labels
  theme_minimal() +
  theme(
    axis.text        = element_text(family = "Loretta", color = "black", size = 12),
    panel.background = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.line        = element_line(color = "black", size = 0.5,
                                    arrow = arrow(length = unit(0, "mm"))),
    axis.ticks.length = unit(2, "mm"),
    axis.ticks       = element_line(color = "black", size = 0.3),
    axis.title.y     = element_text(angle = 0),
    strip.placement  = "none",
    strip.background = element_blank(),
    legend.position  = "top",          # show legend for Period I vs II
    legend.title     = element_text(size = 11),
    legend.text      = element_text(size = 10),
    plot.caption     = element_text(size = 10, color = "grey40")
  )

p3

ggsave(here("output/figures/fig05_pre_post_ws_DZ.png"), p3,  dpi =300, height = 5, width =6, scale=0.9) # switch the color. Өнгийг нь солиод хадгалахгүй бол, өсөлт бууралт зохисгүй
     


#-------------------------------
# ============================================================
# TABLE B — Percentages of fine-to-coarse particulates
# by wind speed bin for Period II (2014–2020)
# ============================================================
table_b <- df_DZ_spring %>%
  filter(Year_cut == "II") %>%
  mutate(
    r_ratio  = pm2.5 * 100 / pm10,          # fine (%)
    c_ratio  = 100 - r_ratio                 # coarse (%)
  ) %>%
  group_by(WS_bin) %>%
  dplyr::summarize(
    `Finer (%) mean`   = round(mean(r_ratio, na.rm = TRUE), 1),
    `Finer (%) sd`     = round(sd(r_ratio,   na.rm = TRUE), 1),
    `Coarser (%) mean` = round(mean(c_ratio, na.rm = TRUE), 1),
    `Coarser (%) sd`   = round(sd(c_ratio,   na.rm = TRUE), 1),
    n                  = n(),
    .groups = "drop"
  ) %>%
  mutate(
    `Finer (%)`   = paste0(`Finer (%) mean`,   " ± ", `Finer (%) sd`),
    `Coarser (%)` = paste0(`Coarser (%) mean`, " ± ", `Coarser (%) sd`)
  ) %>%
  select(
    `Wind speed (m/s)` = WS_bin,
    `Finer (%)`,
    `Coarser (%)`,
    n
  )

print(table_b)

library(gt)
library(svglite)
gt_table <- table_b %>%
  gt() %>%
  tab_header(
    title    = "Percentages of fine-to-coarse particulates",
    subtitle = "Change with wind speed for post-2014 (II) at DZ"
  ) %>%
  tab_spanner(
    label   = "Particulates",
    id      = "part_spanner",
    columns = c(`Finer (%)`, `Coarser (%)`)
  ) %>%
  cols_label(
    `Wind speed (m/s)` = html("Wind speed (m s<sup>&minus;1</sup>)"),
    `Finer (%)`        = "Finer (%)",
    `Coarser (%)`      = "Coarser (%)",
    n                  = "n"
  ) %>%
  tab_footnote(footnote = "Values shown as mean ± SD") %>%
  tab_style(
    style     = cell_text(weight = "bold"),
    locations = cells_column_labels()
  ) 

svglite(here("output/figures/conc_fig01_table_b_DZ_post2014.svg"), width = 6, height = 3)
print(gt_table)
dev.off()


