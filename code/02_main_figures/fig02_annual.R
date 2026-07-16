########################################################################################################################
# Project name:                       Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Project purpose:                    Reveal the ongoing change in the PMs variations and ratio fine-to-coarse changes 
# Code author name:                   Munkhtsetseg E
# Where am I (code path):             
# Code purpose:                       Annual variation
# Location of data used in the code:  
# Location of images etc. produced:   
# Date last edited:                   2025-06-01
########################################################################################################################
# open needed R packages for entire code file ---------------------------------------------------------------------
library(tidyverse)
library(here)
library(ggplot2)
library(VIM)
library(readr)
library(ggbreak)      # scale_y_break
library(gridExtra)

# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
data <- read.csv("data/df_processed.csv")

## add order and levels
data$Station.name <- factor(data$Station.name, 
                            levels = c("UB", "DZ",  "ZU", "SS"))  
levels(data$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')
#### DAILY data
daily_data <- data |>
  group_by(Station.name, Date) |>
  summarise(across(where(is.numeric), ~ mean(.x,  by=c(Station.name, Date),na.rm = F)))


# plot annual variation of PM2.5 ----------------------------------------------------------------------------------
p1_annual_pm2.5 <- daily_data |>
  ggplot(aes(Month, pm2.5*1000)) +
  geom_boxplot(aes(Month, pm2.5*1000, group = Month), position= position_nudge(x=.15), width=0.1, outlier.size=0) +
  geom_violin(aes(Month, pm2.5*1000, group = Month),  position= position_nudge(x=.4), width=0.35, size=0.3) +
  facet_wrap(~Station.name,  scales = 'free_y', ncol=1, strip.position = "left") +
  labs(x = "Month", subtitle = label_pm2.5) +
  scale_fill_manual(name='Mean concentrations',
                    breaks=c('PM10', 'PM2.5'),
                    values=c('PM10'='black', 'PM2.5'='#ef8a62'),
                    labels = c(label_pm10, label_pm2.5))+
  theme_custom_fig2() +
  scale_x_discrete(limits= c(1:12), breaks=c(1:12 ), labels = c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"), expand = c(0.01,0)) +
  scale_y_continuous(breaks = c(50,100, 200, 300), limits = c(0,310))

p1_annual_pm2.5




# plot annual variation of PM10 -----------------------------------------------------------------------------------
p2_annual_pm10 <- daily_data |>
  ggplot(aes(Month, pm10*1000)) +
  geom_bar(aes(Month, pm10*1000, group = Month, fill ='PM10'), stat = "summary", fun = "mean", position=position_dodge(width=0.1), alpha=0.5, width=0.2)+
  geom_bar(aes(Month, pm2.5*1000, group = Month, fill = 'PM2.5'), stat = "summary", fun = "mean", position=position_dodge(width=0.1), alpha=0.5, width=0.2)+
  geom_boxplot(aes(Month, pm10*1000, group = Month), position= position_nudge(x=.15), width=0.1, outlier.size=0) +
  geom_violin(aes(Month, pm10*1000, group = Month),  position= position_nudge(x=.4), width=0.35, size=0.3) +
  facet_wrap(~Station.name,  scales = 'free_y', ncol=1, strip.position = "left") +
  labs(x = "Month", subtitle = label_pm10) +
  scale_fill_manual(name='Mean concentrations',
                    breaks=c('PM10', 'PM2.5'),
                    values=c('PM10'='lightblue3', 'PM2.5'='#ef8a62'),
                    labels = c(labeltext_pm10, labeltext_pm2.5))+
  theme_custom_fig2() +
  scale_x_discrete(limits= c(1:12), breaks=c(1:12 ), labels = c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D"), expand = c(0.01,0)) +
  scale_y_continuous(breaks = c(50,100, 200, 300), limits = c(0,310)) 

p2_annual_pm10


# wrap plots ------------------------------------------------------------------------------------------------------

plt_annual <- grid.arrange(p1_annual_pm2.5, p2_annual_pm10, ncol = 2)


# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/fig02_annual.png"), plt_annual, width=7, height=4, unit="in", dpi = 300)
#ggsave("output/result_fig_2.png", plt_annual, device = agg_png)

#ggsave("output/result_fig_2a.png", p1_annual_pm2.5, width=6, height=4, unit="in", dpi = 300)
#ggsave("output/result_fig_2b.png", p2_annual_pm10, width=6, height=4, unit="in", dpi = 300)







