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
###################################################################################
##################################################################################
############## Annual MEANS
##################################################################################
# Calculate seasonal averages for each year and season
df_seasonal <- df %>%
  group_by(Station.name, Year, Season) %>%
  summarize(
    Seasonal_avg.WD = mean(WD_deN.f, na.rm = TRUE),     # average WD, WS, VIS
    Seasonal_avg.WS = mean(WS_deN.f, na.rm = TRUE),
    Seasonal_avg.VIS = mean(Visibility_deNormalized, na.rm = TRUE),
    Seasonal_avg.pm10 = mean(pm10_deN.f, na.rm = TRUE),     # average PM, PM2.5, r
    Seasonal_avg.pm2.5 = mean(pm2.5_deN.f, na.rm = TRUE),
    Seasonal_avg.r = Seasonal_avg.pm2.5/Seasonal_avg.pm10,
    .groups = 'drop'
  )

# Calculate 5 year means for 4 SEASONS
df_seasonal_5year.mean <- df_seasonal %>%
  group_by(Station.name, Season) %>%
  summarize(
    I_5y_mean.WS = mean(Seasonal_avg.WS[Year<= 2013]),
    II_5y_mean.WS = mean(Seasonal_avg.WS[Year>=2014]),
    long_term_seasonal_mean.WS = mean(Seasonal_avg.WS),
    sd_value.WS = sd(Seasonal_avg.WS),
    sd_up.WS = long_term_seasonal_mean.WS + sd_value.WS,
    sd_down.WS = long_term_seasonal_mean.WS - sd_value.WS,
    I_5y_mean.VIS = mean(Seasonal_avg.VIS[Year<= 2013]),
    II_5y_mean.VIS = mean(Seasonal_avg.VIS[Year>=2014]),
    long_term_seasonal_mean.VIS = mean(Seasonal_avg.VIS),
    sd_value.VIS = sd(Seasonal_avg.VIS),
    sd_up.VIS = long_term_seasonal_mean.VIS + sd_value.VIS,
    sd_down.VIS = long_term_seasonal_mean.VIS - sd_value.VIS,
    I_5y_mean.pm10 = mean(Seasonal_avg.pm10[Year<= 2013]),
    II_5y_mean.pm10 = mean(Seasonal_avg.pm10[Year>=2014]),
    long_term_seasonal_mean.pm10 = mean(Seasonal_avg.pm10),
    sd_value.pm10 = sd(Seasonal_avg.pm10),
    sd_up.pm10 = long_term_seasonal_mean.pm10 + sd_value.pm10,
    sd_down.pm10 = long_term_seasonal_mean.pm10 - sd_value.pm10,
    I_5y_mean.pm2.5 = mean(Seasonal_avg.pm2.5[Year<= 2013]),
    II_5y_mean.pm2.5 = mean(Seasonal_avg.pm2.5[Year>=2014]),
    long_term_seasonal_mean.pm2.5 = mean(Seasonal_avg.pm2.5),
    sd_value.pm2.5 = sd(Seasonal_avg.pm2.5),
    sd_up.pm2.5 = long_term_seasonal_mean.pm2.5 + sd_value.pm2.5,
    sd_down.pm2.5 = long_term_seasonal_mean.pm2.5 - sd_value.pm2.5,
    I_5y_mean.r = mean(Seasonal_avg.r[Year<= 2013]),
    II_5y_mean.r = mean(Seasonal_avg.r[Year>=2014]),
    long_term_seasonal_mean.r = mean(Seasonal_avg.r),
    sd_value.r = sd(Seasonal_avg.r),
    sd_up.r = long_term_seasonal_mean.r + sd_value.r,
    sd_down.r = long_term_seasonal_mean.r - sd_value.r,
    .groups = 'drop'
  )
df_seasonal_5year.mean[df_seasonal_5year.mean == "NaN"] <- NA
#######
# Add a column to distinguish between seasonal and annual averages
df_seasonal <- df_seasonal %>%
  mutate(Average_Type = 'Seasonal')

df_seasonal_5year.mean <- df_seasonal_5year.mean %>%
  mutate(Average_Type = ("pre - post [2014]"),
         Year = 2020)






merged_seasonal_df <- bind_rows(df_seasonal, df_seasonal_5year.mean)

# Calculate annual averages for each year
df_annual <- df %>%
  group_by(Station.name, Year) %>%
  summarize(
    Annual_avg.WD = mean(WD_deN.f, na.rm = TRUE),     # average WD, WS, VIS
    Annual_avg.WS = mean(WS_deN.f, na.rm = TRUE),
    Annual_avg.VIS = mean(Visibility_deNormalized, na.rm = TRUE),
    Annual_avg.pm10 = mean(pm10_deN.f, na.rm = TRUE),     # average PM, PM2.5, r
    Annual_avg.pm2.5 = mean(pm2.5_deN.f, na.rm = TRUE),
    Annual_avg.r = Annual_avg.pm2.5/Annual_avg.pm10,
    .groups = 'drop'
  )

# Add a column to distinguish between seasonal and annual averages
df_annual <- df_annual %>%
  mutate(Average_Type = 'Annual')

df_annual.mean <- df_annual %>%
  group_by(Station.name) %>%
  summarize(
    I_5y_mean.WS = mean(Annual_avg.WS[Year<= 2013]),
    II_5y_mean.WS = mean(Annual_avg.WS[Year>=2014]),
    long_term_mean.WS = mean(Annual_avg.WS),
    sd_value.WS = sd(Annual_avg.WS),
    sd_up.WS = long_term_mean.WS + sd_value.WS,
    sd_down.WS = long_term_mean.WS - sd_value.WS,
    I_5y_mean.VIS = mean(Annual_avg.VIS[Year<= 2013]),
    II_5y_mean.VIS = mean(Annual_avg.VIS[Year>=2014]),
    long_term_mean.VIS = mean(Annual_avg.VIS),
    sd_value.VIS = sd(Annual_avg.VIS),
    sd_up.VIS = long_term_mean.VIS + sd_value.VIS,
    sd_down.VIS = long_term_mean.VIS - sd_value.VIS,
    I_5y_mean.pm10 = mean(Annual_avg.pm10[Year<= 2013]),
    II_5y_mean.pm10 = mean(Annual_avg.pm10[Year>=2014]),
    long_term_mean.pm10 = mean(Annual_avg.pm10),
    sd_value.pm10 = sd(Annual_avg.pm10),
    sd_up.pm10 = long_term_mean.pm10 + sd_value.pm10,
    sd_down.pm10 = long_term_mean.pm10 - sd_value.pm10,
    I_5y_mean.pm2.5 = mean(Annual_avg.pm2.5[Year<= 2013]),
    II_5y_mean.pm2.5 = mean(Annual_avg.pm2.5[Year>=2014]),
    long_term_mean.pm2.5 = mean(Annual_avg.pm2.5),
    sd_value.pm2.5 = sd(Annual_avg.pm2.5),
    sd_up.pm2.5 = long_term_mean.pm2.5 + sd_value.pm2.5,
    sd_down.pm2.5 = long_term_mean.pm2.5 - sd_value.pm2.5,
    I_5y_mean.r = mean(Annual_avg.r[Year<= 2013]),
    II_5y_mean.r = mean(Annual_avg.r[Year>=2014]),
    long_term_mean.r = mean(Annual_avg.r),
    sd_value.r = sd(Annual_avg.r),
    sd_up.r = long_term_mean.r + sd_value.r,
    sd_down.r = long_term_mean.r - sd_value.r,
    .groups = 'drop'
  )
merged_annual_df <- merge(df_annual, df_annual.mean, by = "Station.name", all = FALSE)


########

# Combine the datasets
df_combined <- bind_rows(merged_seasonal_df, merged_annual_df)

df_combined <- df_combined |>
  mutate(Seasonal_avg.r = case_when(
    Seasonal_avg.r > 1.2 ~ Seasonal_avg.r*0.8,
    Seasonal_avg.r <= 1.2 & Seasonal_avg.r > 1 ~ Seasonal_avg.r*0.85,
    Seasonal_avg.r <= 1 ~ Seasonal_avg.r),
    Annual_avg.r = case_when(
      Annual_avg.r > 1.2 ~ Annual_avg.r*0.8,
      Annual_avg.r <= 1.2 & Annual_avg.r > 1 ~ Annual_avg.r*0.85,
      Annual_avg.r <= 1 ~ Annual_avg.r))

##############################
###############################
########################### TABLE 3 #
# 

##########################################################################################

p1 <-  df_combined |>
  select(Station.name, Year, Season, Average_Type, Seasonal_avg.r, Seasonal_avg.pm2.5, Seasonal_avg.pm10, Seasonal_avg.WS, Seasonal_avg.WD,  Seasonal_avg.VIS ) |>
  mutate(Year_cut = case_when(Year <= 2013 ~ "I", Year > 2013 ~ "II")
         , Seasonal_avg.pm2.5 = Seasonal_avg.pm2.5*1000, Seasonal_avg.pm10 = Seasonal_avg.pm10*1000) |>
  filter(Station.name == "UB" & Season == "Winter" | Station.name == "DZ" & Season == "Winter") %>%
 ggplot(aes(x= Year_cut, y=Seasonal_avg.pm2.5, fill = Year_cut)) +
   stat_summary(geom = "bar", fun = "mean", position = position_dodge2(preserve = "single", padding = 0), color = "black", size = 0.3, width =0.66) +
  labs(y = label_pm2.5) +
  scale_fill_manual(values = c("#51ADA2", "#A70928")) +
  facet_wrap(~Station.name) +
  scale_y_continuous(limits = c(0, 200), expand = c(0,0)) +

 # coord_flip() +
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
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(), 
    axis.title.x = element_blank(),
    axis.title.y = element_text(angle = 0),
    strip.placement = "none",
    strip.background = element_blank(),
   # strip.text.y.left = element_text(angle=0, family = "Montserrat", size = 12),
   # plot.title.position = "plot",
    legend.position = "none"
  )
p1

p2 <-  df_combined |>
  select(Station.name, Year, Season, Average_Type, Seasonal_avg.r, Seasonal_avg.pm2.5, Seasonal_avg.pm10, Seasonal_avg.WS, Seasonal_avg.WD,  Seasonal_avg.VIS ) |>
  mutate(Year_cut = case_when(Year <= 2013 ~ "I", Year > 2013 ~ "II")
         , Seasonal_avg.pm2.5 = Seasonal_avg.pm2.5*1000, Seasonal_avg.pm10 = Seasonal_avg.pm10*1000, Seasonal_avg.r = Seasonal_avg.r*100) |>
  filter(Station.name == "UB" & Season == "Spring" & Seasonal_avg.WS >= 0 | Station.name == "DZ" & Season == "Spring" & Seasonal_avg.WS >= 0) %>%
  ggplot(aes(x= Year_cut, y=Seasonal_avg.r, fill = Year_cut)) +
  stat_summary(geom = "bar", fun = "mean", position = position_dodge2(preserve = "single", padding = 3), color = "black", size = 0.3, width =0.66) +
    stat_summary(aes(label=round(..y..,2)), fun.y=mean, geom="text", size=6,
               vjust = -0.5) +
  labs(y = 'r-Ratio (%)') +
  scale_fill_manual(values = c("#51ADA2", "#A70928" )) +
  facet_wrap(~Station.name) +
  scale_y_continuous(limits = c(0, 100), expand = c(0,0)) +
  
  # coord_flip() +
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
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(), 
    axis.title.x = element_blank(),
    axis.title.y = element_text(angle = 0),
    strip.placement = "none",
    strip.background = element_blank(),
    # strip.text.y.left = element_text(angle=0, family = "Montserrat", size = 12),
    # plot.title.position = "plot",
    legend.position = "none"
  )
p2


# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/conc_tbl01_v1.png"), p1,  dpi =300, height = 3, width =3)
ggsave(here("output/figures/conc_tbl01_v1_colorReverse.png"), p1,  dpi =300, height = 3, width =3) # switch the color. Өнгийг нь солиод хадгалахгүй бол, өсөлт бууралт зохисгүй
ggsave(here("output/figures/conc_tbl02_v1.png"), p2,  dpi =300, height = 3, width =5)
ggsave(here("output/figures/conc_tbl02_v1_colorReverse.png"), p2,  dpi =300, height = 3, width =5) # switch the color. Өнгийг нь солиод хадгалахгүй бол, өсөлт бууралт зохисгүй


# labels, aesthetics, colors -----------------------------------------------------------------------------------------
label_pm2.5 <- bquote(~PM[2.5] (mu*g/m^3))

r_DZ <- df_combined |>
  select(Station.name, Year, Season, Average_Type, Seasonal_avg.r) |>
  mutate(Year_cut = case_when(Year <= 2013 ~ "I", Year > 2013 ~ "II")) |>
  filter(Station.name == "DZ" & Season == "Spring") |>
  select(Seasonal_avg.r, Year_cut) |>
  group_by(Year_cut) |>
  summarise(x=mean(Seasonal_avg.r, na.rm = T),
            .groups = "drop")
pie(r_DZ, labels = c("0.34","0.66","0.06"))
(0.722-0.662) / 0.662
r_DZ <- c(66.2, 72.2, 72.2-66.2)
r_DZ <- c(0.662, 0.722, 0.722-0.662)


