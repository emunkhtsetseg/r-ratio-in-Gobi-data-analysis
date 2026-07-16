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
library(tidyverse)
library(ggplot2)
library(VIM)
library(readr)
library(ggbreak)      # scale_y_break
library(here)
library(ggsignif)
library(hrbrthemes)
library(viridis)
library(ggbreak) # scale_y_break(c(130, 1000)), scale_x_break(c(130, 1000))
library(gridExtra)

# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
data <- read.csv("data/df_processed.csv")

## add order and levels
data$Station.name <- factor(data$Station.name, 
                            levels = c("UB", "DZ",  "ZU", "SS"))  
levels(data$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')
#### data for daily
daily_data <- data |>
  group_by(Station.name, Date) |>
  summarise(across(where(is.numeric), ~ mean(.x,  by=c(Station.name, Date),na.rm = F)))

summ10 <- daily_data %>% 
  filter(Station.name != "UB") %>% 
  group_by(Station.name) %>% 
  summarize(mean = mean(pm10*1000,  na.rm=TRUE), median = median(pm10*1000,  na.rm=TRUE), max = max(pm10*1000,  na.rm=TRUE))
label10 <- daily_data %>% 
  filter(Station.name == "UB") %>% 
  summarize(mean = mean(pm10*1000,  na.rm=TRUE), median = median(pm10*1000,  na.rm=TRUE), max = max(pm10*1000,  na.rm=TRUE))
summ25 <- daily_data %>% 
  filter(Station.name != "UB") %>% 
  group_by(Station.name) %>% 
  summarize(mean = mean(pm2.5*1000,  na.rm=TRUE), median = median(pm2.5*1000,  na.rm=TRUE), max = max(pm2.5*1000,  na.rm=TRUE))
summ25
label25 <- daily_data %>% 
  filter(Station.name== "UB") %>% 
  summarize(mean = mean(pm2.5*1000,  na.rm=TRUE), median = median(pm2.5*1000,  na.rm=TRUE), max = max(pm2.5*1000,  na.rm=TRUE))


# plot PM2.5 for all sites to compare -----------------------------------------------------------------------------
p1 <- daily_data |>
  ggplot(aes(Station.name, pm2.5*1000)) +
  geom_jitter(aes(shape=Station.name, color=Station.name, size=Station.name), width = 0.3)+
  geom_boxplot(width = 0.4, outlier.shape=NA, outlier.colour = "transparent", alpha = 0.7) +
  labs(x = "Sites", y = label_pm2.5) +
  geom_signif(y_position=480,
              comparisons = list(c("UB", "DZ"),
                                 c("DZ", "ZU"),
                                 c("ZU", "SS")),
              test = "wilcox.test", step_increase = -0.1,
              map_signif_level = TRUE, tip_length = 0.015, 
              margin_top = 0, size=0.7, color = "black", textsize = 5, 
              alpha = 0.9) +
  stat_summary(fun=mean, geom='point', shape=20, size=3) +
  scale_y_continuous(limits = c(0, 800), expand = c(0, 0.5))
p1

# plot PM10 of the all sites --------------------------------------------------------------------------------------
p2 <- daily_data |>
  ggplot(aes(Station.name, y= pm10*1000)) +
  geom_jitter(aes(shape=Station.name, color=Station.name, size=Station.name), width = 0.3)+
  geom_boxplot(width = 0.4, fill = "white", outlier.shape=NA, alpha = 0.7
  ) +
  labs(x = "Sites", y = label_pm10) +
  geom_signif(y_position=560,
              comparisons = list(
                c("UB", "DZ"),
                c("DZ", "ZU"),
                c("ZU", "SS")),
              test = "wilcox.test", step_increase = -0.1,
              map_signif_level = T, tip_length = 0.01, 
              margin_top = 0., size=0.7, color = "black", textsize = 5, 
              alpha = 0.9) +
  stat_summary(fun=mean, geom='point', shape=20, size=3) +
  scale_y_continuous(limits = c(0, 800), expand = c(0, 0.5))
p2

# theme background, scale
p1 <- p1 + theme_custom_cowplot() +
  custom_fill_scale() +
  custom_shape_scale() +
  custom_size_scale() +
  custom_color_scale()
p2 <- p2 + theme_custom_cowplot() +
  custom_fill_scale() +
  custom_shape_scale() +
  custom_size_scale() +
  custom_color_scale()

# add descriptive labels to plot ----------------------------------------------------------------------------------
p1 <- p1 +   geom_label(data = summ25, aes(x = Station.name, y = mean, 
                                           label = paste(round(mean, 1), "\n ", round(median, 1), "\n ", round(max, 1)))
                        , hjust = 0.45, nudge_y = c(648, 679, 690), label.padding = unit(0.2, "lines"), label.r = unit(0.1, "lines"), label.size = 0, size=3, alpha = 0 ) +
  geom_label(data = label25, aes(x = Station.name, y = mean,
                                 label = paste("Mean:", round(mean, 1), "\nMdn: ", round(median, 1), "\ndMax: ", round(max, 1))),
             hjust = 0.45, nudge_y = 630, label.padding = unit(0.2, "lines"), label.r = unit(0.1, "lines"), label.size = 0,  size=3, alpha = 0 )


p2 <- p2 + geom_label(data = summ10, aes(x = Station.name, y = mean, 
                              label = paste(round(mean, 1), "\n", round(median, 1), "\n", round(max, 1)))
           , hjust = 0.5, nudge_y = c(650, 679, 700), label.padding = unit(0.2, "lines"), label.r = unit(0.1, "lines"), label.size = 0,  size=3, alpha = 0 ) +
  geom_label(data = label10, aes(x = Station.name, y = mean,
                                 label = paste("", round(mean, 1), "\n", round(median, 1), "\n", round(max, 1))),
             hjust = 0.5, nudge_y = 645, label.padding = unit(0.2, "lines"), label.r = unit(0.1, "lines"), label.size = 0,  size=3, alpha = 0 )


# wrap plots ------------------------------------------------------------------------------------------------------
plt <- grid.arrange(p1, p2, ncol = 2)


# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/fig01_timeseries.png"), plt, width=6, height=3.2, unit="in", dpi = 300)






