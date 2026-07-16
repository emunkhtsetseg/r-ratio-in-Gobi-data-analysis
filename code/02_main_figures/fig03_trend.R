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
library(ggtext)
library(gridtext)
library(ggforce)
library(ragg) # device = agg_png
# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
source(here("code/01_data_prep/01_load_clean.R"))
# `data`, `df` are now loaded, with df$Season and df$Season_Year already
# correctly derived (Dec belongs to the following year's winter).

########################### Plotting
x <- c("DJF", "MAM", "JJA","SON")
df$Season <- factor(df$Season, 
                    levels = c('Winter', 'Spring', 'Summer', 'Autumn')) 
############## Annual MEANS
##################################################################################
# Calculate seasonal averages for each year and season
# TODO (flagged during reorganization, not changed): this groups by `Year`
# (calendar year), not `Season_Year`. That means Winter data spanning a
# year boundary (e.g. Dec 2008 + Jan/Feb 2009) gets split across two
# different years instead of being treated as one winter. fig06's
# correlation analysis had the same bug and was fixed to use Season_Year
# (see code/01_data_prep/01_load_clean.R, sourced above - df$Season_Year
# is already available here, just not used in the group_by below yet).
# The pre-2014 vs post-2014 comparison further down (Year<=2013 vs
# Year>=2014) would also need to switch to Season_Year for the same fix
# to be fully consistent. Left as-is pending a decision on whether this
# should change Figure 4's results.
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
    Seasonal_avg.r > 1.2 ~ 1,
    Seasonal_avg.r <= 1.2 & Seasonal_avg.r > 1 ~ 1,
    Seasonal_avg.r <= 1 ~ Seasonal_avg.r),
    Annual_avg.r = case_when(
      Annual_avg.r > 1.2 ~ 1,
      Annual_avg.r <= 1.2 & Annual_avg.r > 1 ~ 1,
      Annual_avg.r <= 1 ~ Annual_avg.r))


df_combined$Station.name <- factor(df_combined$Station.name,
                                   levels = c('UB', 'DZ', 'ZU', 'SS'))

# Set aesthetics color and symbol
seasonal_color <- c('#a6611a','#dfc27d', '#80cdc1','#018571')
seasonal_color <- c('#0072B2','#E69F00', '#009E73','#D55E00')
seasonal_color <- c('#4E79A7','#E2C57D', '#F28E2B', '#9C755F')
seasonal_color <- c('#1f77b4','#2ca02c', '#ff7f0e', '#8c564b')



names(seasonal_color) <- unique(df_combined$Season[1:4])
df_combined$Average_Type <- factor(df_combined$Average_Type, 
                                   levels = c('Annual', 'Seasonal', 'pre - post [2014]')) 

mean_pch = 21
mean_bg_color = "white"
geom_line_size_L = 0.5
geom_line_size_M = 0.2
geom_point_size_L = 0.7
geom_point_size_M = 0.7
cex_size = 0.8

p1_ratio <- ggplot(df_combined, aes(x = Year, y = ifelse(Average_Type == 'Seasonal', Seasonal_avg.r, Annual_avg.r), 
                                    color = Season, shape = Average_Type)) +
  # geom_rect(data = filter(df_combined,  Station.name == 'UB' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'DZ' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure2", show.legend = F, linewidth = 0) +
  #  geom_smooth(alpha=0.2, method = "lm", data = filter(df_combined, Average_Type == 'Annual' & Station.name == "SS")) +
  geom_line(data = filter(df_combined, Average_Type == 'Annual' ), size = geom_line_size_M, color = 'black'
            , show.legend = F) +  # Annual average
  geom_point(data = filter(df_combined, Average_Type == 'Annual'), bg = mean_bg_color, col = "black", 
             cex = cex_size, show.legend = F) +
  geom_point(data = filter(df_combined, Average_Type == 'Annual'), pch = mean_pch, bg = mean_bg_color, col = "black", 
             cex = cex_size, show.legend = F) +
  # geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), size = 1) +  # Seasonal averages
  geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), 
            size = geom_line_size_M, linetype = "dashed", show.legend = F) +  # Seasonal averages
  geom_point(data = filter(df_combined, Average_Type == 'Seasonal' ), 
             size = geom_point_size_M, show.legend = T) +  # Seasonal points
 # geom_smooth(alpha=0.1, data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Spring' & Station.name == 'DZ' ), 
            #  size=0.2, show.legend = F) +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Spring' & Station.name == 'DZ' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Summer' & Station.name == 'DZ' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
    geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Spring' & Station.name == 'DZ' ), , pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Summer' & Station.name == 'DZ' ), pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Summer' & Station.name == 'UB' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), , pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Summer' & Station.name == 'UB' ), pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  
  geom_vline(aes(xintercept = 2020.5), linetype = "twodash", color = "grey", linewidth = 0.1) +
  #geom_segment(data=filter(df_combined, Average_Type == 'Annual'), aes(x=2020.3, y = I_5y_mean.r, yend = II_5y_mean.r), arrow = arrow(length = unit(0.1, "cm"))) +
  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Winter' ), 
               aes(x=2021.4, y = I_5y_mean.r, yend = II_5y_mean.r, color = Season), 
               arrow = arrow(length = unit(0.15, "cm"), type = "open"), show.legend = F) +  
  ### CORRECT in WINTER at UB   
  geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Station.name == 'UB' & Season == 'Winter'),
            aes(y=II_5y_mean.r,                                 
                x=2021.4, label = paste(round(II_5y_mean.r,2),"P")), vjust = 1.2, size = 2.5) +
  geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Station.name == 'UB' & Season == 'Winter'),
            aes(y=I_5y_mean.r,                                 
                x=2021.4,  label = round(I_5y_mean.r,2)), vjust = -0.2, size = 2.3) +
  
  ### CORRECT in SUMMER at UB, DZ 
  geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'UB'),
            aes(y=1,                                 
                x=2023.8,  label = paste(round(1,0),"P")), vjust = 0.2, size = 2.5) +
  geom_text(data = filter(df_combined,  
                          Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'DZ' ),
            aes(y=II_5y_mean.r,                                 
                x=2023.8,  label = paste(round(II_5y_mean.r,2),"P")), vjust = -0.2, size = 2.5) +
  geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'UB' | Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'DZ' ),
            aes(y=I_5y_mean.r,                                 
                x=2023.8,  label = round(I_5y_mean.r,2)), vjust = 1.2, size = 2.3) +
  ## CORRECT in SPRING at DZ
  # geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Station.name == 'DZ' & Season == 'Spring'),
  #           aes(y=I_5y_mean.r,
  #               x=2020.9, size = .3, label = round(I_5y_mean.r,2))) +
  geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Station.name == 'DZ' & Season == 'Spring'),
            aes(y=II_5y_mean.r,
                x=2021.9,  label = round(II_5y_mean.r,2)), vjust = 1, size = 2.5) +
  
  ### in PRE POST text in SUMMER at UB, DZ 
  # geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'UB' | 
  #                           Average_Type == 'pre - post [2014]' & Season == 'Summer' & Station.name == 'DZ' ),
  #           aes(y=II_5y_mean.r,                                 
  #               x=2021.8,  label = "Post"), vjust = -0.2, hjust = -0.7 , size = 2) +
  # geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Winter' & Station.name == 'UB' 
  #                         ),
  #            aes(y=II_5y_mean.r,                                 
  #                x=2020.8,  label = "Post"), vjust = 1.5, hjust = -0.7, size = 2) +
  ### Title of in PRE POST 2014
  # geom_text(data = filter(df_combined, Average_Type == 'pre - post [2014]' & Station.name == 'UB'),
  # aes(y=1.3,                                 
  #     x=2018,  label = "(pre) post-2014", vjust = 1.5, hjust = -0.7, size = 1)) +
  
  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Spring' ), 
               aes(x=2022.6, y = I_5y_mean.r, yend = II_5y_mean.r, color = Season), 
               arrow = arrow(length = unit(0.15, "cm"), type = "open"), show.legend = F) +  
  
  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer', Station.name != "UB"), 
               aes(x=2023.8, y = I_5y_mean.r, yend = II_5y_mean.r, color = Season), 
               arrow = arrow(length = unit(0.15, "cm"), type = "open"), show.legend = F) +  
  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer', Station.name == "UB"), 
               aes(x=2023.8, y = I_5y_mean.r, yend = 1, color = Season), 
               arrow = arrow(length = unit(0.15, "cm"), type = "open"), show.legend = F) +  
  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Autumn' ), 
               aes(x=2024.5, y = I_5y_mean.r, yend = II_5y_mean.r, color = Season), 
               arrow = arrow(length = unit(0.15, "cm"), type = "open"), show.legend = F) +    
  geom_line(aes(x= Year, y = long_term_mean.r), alpha=0.3, linetype="solid", linewidth = 0.3, color = "grey") +
  geom_line(aes(x= Year, y = long_term_mean.r),  linetype="dotdash", linewidth = 0.3, color = "black") +
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'ZU' & Season == "Spring"), 
                  aes(label = ifelse(Seasonal_avg.r< 0.5, round(Seasonal_avg.r,2), " "), color = Season),
                  size = 3, 
                  nudge_y = -0.1,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.1,
                  show.legend = F) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'SS' & Year == 2011 |
                                  Station.name == 'SS' & Season == "Spring" & Year <= 2016), aes(label = ifelse(Seasonal_avg.r < 0.5, round(Seasonal_avg.r,2), ""), color = Season),
                  size = 3, 
                  nudge_y = -0.1,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5,
                  show.legend = F) +  # Dynamic labels
  scale_shape_manual(values = c(1, 16, 17)) +  # Different shapes for seasonal vs annual
  scale_color_manual(values=seasonal_color) +
  labs(
    # title = "r-Ratio",
    subtitle = bquote(~italic(r)*"-ratio"),
    x = "Year",
    y = " ",
    color = "Season",
    shape = "Average Type"
  ) +
  scale_x_continuous(breaks = seq(min(df_combined$Year), max(df_combined$Year), 3), limits = c(2008, 2025), expand =c(0.01, 0)) +
  theme_custom() +
  theme(
    strip.text = element_text(size=0, margin=margin(0,0,0,0)),
    plot.margin = unit(c(0,0,0,0), "mm"),
    legend.position = "none"
  ) +
  facet_wrap(~Station.name, scales="free_y", strip.position = "right",  ncol = 1)

p1_ratio
p1_WS <- ggplot(df_combined, aes(x = Year, y = ifelse(Average_Type == 'Seasonal', Seasonal_avg.WS, Annual_avg.WS), 
                                 color = Season, shape = Average_Type)) +
  # geom_rect(data = filter(df_combined,  Station.name == 'UB' ), aes(xmin = 2019.95, xmax = 2020, ymin = 1.7, ymax = 1.75),
  #           alpha = 0.8,
  #           fill = "blue", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'ZU' ), aes(xmin = 2015.8, xmax = 2016.2, ymin = 3.15, ymax = 3.25),
  #           alpha = 0.8,
  #           fill = "red", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'ZU' ), aes(xmin = 2010.8, xmax = 2011.2, ymin = 3.15, ymax = 3.25),
  #           alpha = 0.8,
  #           fill = "red", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'SS' ), aes(xmin = 2011.8, xmax = 2012.2, ymin = 4.5, ymax = 4.6),
  #           alpha = 0.8,
  #           fill = "red", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'SS' ), aes(xmin = 2015.8, xmax = 2016.2, ymin = 4.5, ymax = 4.6),
  #           alpha = 0.8,
  #           fill = "red", show.legend = F, linewidth = 0) +
  #  geom_smooth(alpha=0.2, method = "lm", data = filter(df_combined, Average_Type == 'Annual' & Station.name == "SS")) +
  geom_line(data = filter(df_combined, Average_Type == 'Annual' ), size = geom_line_size_M, color = 'black') +  # Annual average
  geom_point(data = filter(df_combined, Average_Type == 'Annual'), pch = mean_pch, bg = mean_bg_color, col = "black", 
             cex = cex_size, show.legend = T) +  # Annual points
  # geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), size = 1) +  # Seasonal averages
  geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), size = geom_line_size_M, linetype = "dashed") +  # Seasonal averages
  geom_point(data = filter(df_combined, Average_Type == 'Seasonal' ), size = geom_point_size_M) +  # Seasonal points
  #geom_smooth(alpha=0.2, data = filter(df_combined, Average_Type == 'Annual'), method = "lm") +
  #  geom_vline(aes(xintercept = 2020.5), linetype = "twodash", color = "grey", linewidth = 0.1) +
  # geom_segment(data=filter(df_combined, Average_Type == 'Annual'), aes(x=2020.3, y = I_5y_mean.WS, yend = II_5y_mean.WS), arrow = arrow(length = unit(0.1, "cm"))) +
  ### Ene hesgiig hasya.
  #geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Winter' ), aes(x=2020.8, y = I_5y_mean.WS, yend = II_5y_mean.WS, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Spring' ), aes(x=2021.1, y = I_5y_mean.WS, yend = II_5y_mean.WS, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer' ), aes(x=2021.4, y = I_5y_mean.WS, yend = II_5y_mean.WS, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Autumn' ), aes(x=2021.7, y = I_5y_mean.WS, yend = II_5y_mean.WS, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +
  ###
  #   geom_rect(data=filter(df_combined, Average_Type == 'pre - post [2014]'), aes(xmin = 2020, xmax = 2022, ymin = min(df_combined$I_5y_mean.WS), ymax = max(df_combined$I_5y_mean.WS))) +
  geom_smooth(alpha=0.1, method = "lm", data = filter(df_combined,  Average_Type == 'Annual' & Station.name == 'SS' | Average_Type == 'Annual' & Station.name == 'ZU'), size=0.1) +
  geom_smooth(alpha=0.1, method = "lm", data = filter(df_combined,  Average_Type == 'Annual'), size=0.05) +
  # geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Season == "Spring" & 
  #                                 Year == 2020 & Station.name == 'UB'), 
  #                 aes(label = "WS (m/s)", color = "black"),
  #                 size = 3, 
  #                 nudge_y = 0.5,  # Adjusts vertical position
  #                 segment.color = "black", 
  #                 segment.size = 0.0) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Season == "Spring" & Year == 2011 & Station.name == 'ZU' | 
                                  Season == "Spring" & Year == 2012 & Station.name == 'SS' |
                                  Season == "Spring" & Year == 2016 & Station.name == 'ZU'|
                                  Season == "Spring" & Year == 2016 & Station.name == 'SS'), 
                  aes(label = round(Seasonal_avg.WS,1), color = Season),
                  size = 3, 
                  nudge_y = 0.5,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'SS' & Year > 2008), 
                  aes(label = ifelse(Seasonal_avg.WS > 10, round(Seasonal_avg.WS,1), ""), color = Season),
                  size = 3, 
                  nudge_y = 0.5,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  scale_shape_manual(values = c(1, 16, 17)) +  # Different shapes for seasonal vs annual
  # scale_color_viridis(discrete = TRUE, option = "D",   begin = 0,
  #                     end = 1,
  #                     direction = 1)+
  scale_color_manual(values=seasonal_color) +
  #scale_fill_viridis(discrete = TRUE) +
  labs(
    subtitle = bquote("WS"~(m~s^-1)),
    x = "Year",
    y = " ",
    color = "Season",
    shape = "Average Type"
  ) +
  scale_x_continuous(breaks = seq(min(df_combined$Year), max(df_combined$Year), 3), limits = c(2008, 2020), expand =c(0.01, 0.0)) +
  theme_custom() +
  facet_wrap(~Station.name, scales="free_y",  ncol = 1, strip.position = "left")

p1_WS

p1_pm10 <- ggplot(df_combined, aes(x = Year, y = ifelse(Average_Type == 'Seasonal', Seasonal_avg.pm10*1000, Annual_avg.pm10*1000), 
                                   color = Season, shape = Average_Type)) +
  # geom_rect(data = filter(df_combined,  Station.name == 'UB' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'DZ' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure2", show.legend = F, linewidth = 0) +
  geom_line(data = filter(df_combined, Average_Type == 'Annual' ), size = geom_line_size_M, color = 'black') +  # Annual average
  geom_point(data = filter(df_combined, Average_Type == 'Annual'), pch = mean_pch, bg = mean_bg_color, col = "black", 
             cex = cex_size, show.legend = T) +  # Annual points
  geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), size = geom_line_size_M, linetype = "dashed") +  # Seasonal averages
  geom_point(data = filter(df_combined, Average_Type == 'Seasonal' ), size = geom_point_size_M) +  # Seasonal points
  geom_line(aes(x= Year, y = long_term_mean.pm10*1000), alpha=0.3, linetype="solid", linewidth = 0.3, color = "grey") +
  geom_line(aes(x= Year, y = long_term_mean.pm10*1000),  linetype="dotdash", linewidth = 0.3, color = "black") +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'DZ' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'DZ' ), , pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  # geom_text(data = filter(df_combined, Station.name == 'ZU'),
  #           x = 2012.1, y = 57, label = "57",
  #           # stat = "unique",
  #           size = 3, color = "red", hjust = 0) +
  # geom_text(data = filter(df_combined, Station.name == 'ZU'),
  #           x = 2016.1, y = 70, label = "70",
  #           # stat = "unique",
  #           size = 3, color = "red", hjust = 0) +
  # geom_text(data = filter(df_combined, Station.name == 'SS'),
  #           x = 2011.1, y = 32, label = "32",
  #           # stat = "unique",
  #           size = 3, color = "red", hjust = 0) +
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'UB' & Year == 2013, Season == "Winter" ), 
                  aes(label = "~110 [post 2014]", color = Season),
                  size = 3, 
                  hjust=-1,
                  nudge_x = 1, #Adjusts vertical position
                  vjust = 1,
                  segment.color = "white",
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'DZ' & Year == 2017, Season == "Winter" ), 
                  aes(label = round(Seasonal_avg.pm10*1000,1), color = Season),
                  size = 3, 
                  hjust=-0.8,
                  nudge_y = 0, #Adjusts vertical position
                  segment.color = "#1f77b4",
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'ZU' & Year > 2008), aes(label = ifelse(Seasonal_avg.pm10*1000 > 50, round(Seasonal_avg.pm10*1000,1), ""), color = Season),
                  size = 3, 
                  # nudge_y = 0, Adjusts vertical position
                  hjust=-0.5,
                  nudge_y = 0,
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'SS' & Year > 2008), aes(label = ifelse(Seasonal_avg.pm10*1000 > 30, round(Seasonal_avg.pm10*1000,1), ""), color = Season),
                  size = 3, 
                  hjust=-0.5,  # Adjusts vertical position
                  nudge_y = 0,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  #  geom_segment(aes(x=2020.3, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000), arrow = arrow(length = unit(0.2, "cm"))) +
  #  geom_vline(aes(xintercept = 2020.5), linetype = "twodash", color = "grey", linewidth = 0.1) +
  # geom_segment(data=filter(df_combined, Average_Type == 'Annual'), aes(x=2020.3, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000), arrow = arrow(length = unit(0.1, "cm"))) +
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Winter' ), aes(x=2020.8, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Spring' ), aes(x=2021.1, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer' ), aes(x=2021.4, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Autumn' ), aes(x=2021.7, y = I_5y_mean.pm10*1000, yend = II_5y_mean.pm10*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +    
  scale_shape_manual(values = c(1, 16, 24)) +  # Different shapes for seasonal vs annual
  # scale_color_viridis(discrete = TRUE, option = "D",   begin = 0,
  #                     end = 1,
  #                     direction = 1)+
  scale_color_manual(values=seasonal_color) +
  #scale_fill_viridis(discrete = TRUE) +
  labs(subtitle = bquote("PM10"~(mu*g~m^-3)), x = "Year", y = " ", color = "Season", shape = "Average Type") +
  scale_x_continuous(breaks = seq(min(df_combined$Year), max(df_combined$Year), 3), limits = c(2008, 2020), expand =c(0, 0)) +
  theme_custom() +
  theme(
    strip.text = element_text(size=0, margin=margin(0,0,0,0)),
    plot.margin = unit(c(0,0,0,0), "mm")
  ) +
  facet_wrap(~Station.name, scales="free_y", strip.position = "right",  ncol = 1)
p1_pm10



# Plot both seasonal and annual averages on the same plot
p1_pm2.5 <- ggplot(df_combined, aes(x = Year, y = ifelse(Average_Type == 'Seasonal', Seasonal_avg.pm2.5*1000, Annual_avg.pm2.5*1000), 
                                    color = Season, shape = Average_Type)) +
  # geom_rect(data = filter(df_combined,  Station.name == 'UB' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure", show.legend = F, linewidth = 0) +
  # geom_rect(data = filter(df_combined,  Station.name == 'DZ' ), aes(xmin = 2013.9, xmax = 2020, ymin = -Inf, ymax = Inf),
  #           alpha = 0.8,
  #           fill = "azure2", show.legend = F, linewidth = 0) +
  # geom_text(data = filter(df_combined, Station.name == 'SS'),
  #           x = 2011.1, y = 12, label = "12",
  #           # stat = "unique",
  #           size = 3, color = "red", hjust = 0) +
  geom_line(data = filter(df_combined, Average_Type == 'Annual' ), size = geom_line_size_M, color = 'black') +  # Annual average
  geom_point(data = filter(df_combined, Average_Type == 'Annual'), pch = mean_pch, bg = mean_bg_color, col = "black", 
             cex = cex_size, show.legend = T) +  # Annual points
  geom_line(data = filter(df_combined, Average_Type == 'Seasonal'), size = geom_line_size_M, linetype = "dashed") +  # Seasonal averages
  #geom_line(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'UB' & Season == 'Summer' & Year >2013), size = geom_line_size_M) +  # Seasonal averages
  geom_point(data = filter(df_combined, Average_Type == 'Seasonal' ), size = geom_point_size_M) +  # Seasonal points
  
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'DZ' ), 
              size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_line(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), 
            size=geom_line_size_L,  linetype = "dashed", show.legend = F) +
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'DZ' ), , pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  geom_point(data = filter(df_combined,  Average_Type == 'Seasonal' & Season == 'Winter' & Station.name == 'UB' ), pch = mean_pch, bg = mean_bg_color,  
             cex = cex_size, show.legend = T) +  # Annual points
  geom_line(aes(x= Year, y = long_term_mean.pm2.5*1000), alpha=0.3, linetype="solid", linewidth = 0.3, color = "grey") +
  geom_line(aes(x= Year, y = long_term_mean.pm2.5*1000),  linetype="dotdash", linewidth = 0.3, color = "black") +
  #  geom_vline(aes(xintercept = 2020.5), linetype = "twodash", color = "grey", linewidth = 0.1) +
  # geom_segment(data=filter(df_combined, Average_Type == 'Annual'), aes(x=2020.3, y = I_5y_mean.pm2.5*1000, yend = II_5y_mean.pm2.5*1000), arrow = arrow(length = unit(0.1, "cm"))) +
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Winter'), aes(x=2020.8, y = I_5y_mean.pm2.5*1000, yend = II_5y_mean.pm2.5*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Spring'), aes(x=2021.1, y = I_5y_mean.pm2.5*1000, yend = II_5y_mean.pm2.5*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Summer'), aes(x=2021.4, y = I_5y_mean.pm2.5*1000, yend = II_5y_mean.pm2.5*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +  
  #  geom_segment(data=filter(df_combined, Average_Type == 'pre - post [2014]' & Season == 'Autumn'), aes(x=2021.7, y = I_5y_mean.pm2.5*1000, yend = II_5y_mean.pm2.5*1000, color = Season), arrow = arrow(length = unit(0.1, "cm"), type="closed")) +    
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'ZU' & Year > 2008), aes(label = ifelse(Seasonal_avg.pm2.5*1000 > 30, round(Seasonal_avg.pm2.5*1000,1), ""), color = Season),
                  size = 3, 
                  nudge_x = 0.5,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'SS' & Year > 2008), aes(label = ifelse(Seasonal_avg.pm2.5*1000 > 10, round(Seasonal_avg.pm2.5*1000,1), ""), color = Season),
                  size = 3, 
                  nudge_x = 0.5,  # Adjusts vertical position
                  segment.color = "gray50", 
                  segment.size = 0.5) +  # Dynamic labels
  #  geom_vline( data = filter(df_combined, Average_Type == 'Annual' ),
  #             aes(xintercept = 2013.5), linetype = "dotted", color = "black") +
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'UB' & Year == 2013, Season == "Winter" ), 
                  aes(label = "~70 [post 2014]", color = Season),
                  size = 3, 
                  hjust=-1,
                  nudge_x = 1, #Adjusts vertical position
                  vjust = 1.5,
                  segment.color = "white",
                  segment.size = 0.5) +  # Dynamic labels
  geom_text_repel(data = filter(df_combined, Average_Type == 'Seasonal' & Station.name == 'DZ' & Year == 2017, Season == "Winter" ), 
                  aes(label = round(Seasonal_avg.pm2.5*1000,1), color = Season),
                  size = 3, 
                  hjust=-0.8,
                  nudge_y = 0, #Adjusts vertical position
                  segment.color = "#1f77b4",
                  segment.size = 0.5) +  # Dynamic labels
  scale_shape_manual(values = c(1, 16, 17)) +  # Different shapes for seasonal vs annual
  # scale_color_viridis(discrete = TRUE, option = "D",   begin = 0,
  #                     end = 1,
  #                     direction = 1)+
  scale_color_manual(values=seasonal_color) +
  labs(subtitle = bquote("PM2.5"~(mu*g~m^-3)), x = "Year", y = " ", color = "Season", shape = "Average Type") +
  scale_x_continuous(breaks = seq(min(df_combined$Year), max(df_combined$Year), 3), limits = c(2008, 2020), expand = c(0, 0)) +
  theme_custom() +
  theme(
    strip.text = element_text(size=0, margin=margin(0,0,0,0)),
    plot.margin = unit(c(0,0,0,0), "mm")
  ) +
  facet_wrap(~Station.name, scales="free_y", strip.position = "right",  ncol = 1)
p1_pm2.5


title_text <- glue::glue(  
  '<span style = "color:{"black"}; font-size:12px">Seasons:</span> ',
  '<span style = "color:{seasonal_color["Winter"]}; font-size:12px">winter, </span>', 
  '<span style = "color:{seasonal_color["Spring"]}; font-size:12px">spring, </span>', 
  '<span style = "color:{seasonal_color["Summer"]}; font-size:12px">summer, </span>',
#  '<span style = "color:{"black"}; font-size:14px">and </span>',
  '<span style = "color:{seasonal_color["Autumn"]}; font-size:12px">autumn</span>   ', 
  '<span style = "color:{"black"}; font-size:12px">  In the panel of r-Ratio: P denotes post-2014</span> ',
)


patchwork0 <- p1_WS + labs(
  title = title_text,
  #title = str_wrap(title_text), #if LONG TEXT
  caption = "Note: WS data is incomplete for DZ in 2012."
)
patchwork0

plot <- patchwork0 +  p1_pm10+ p1_pm2.5+p1_ratio + plot_layout(nrow = 1, ncol = 4, widths = unit(c(1.65, 1.65, 1.65, 2.3), "in")
) +
  plot_annotation(subtitle = "")

plot


# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/fig03_trend.png"), plot, width = 7.3, height = 4, scale = 1.5, device = agg_png, units = "in", dpi = 300)

