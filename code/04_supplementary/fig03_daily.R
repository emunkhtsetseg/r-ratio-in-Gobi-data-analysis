########################################################################################################################
# Project name:                       Spatial and Temporal Variations of PMs in Mongolia using the NIES data at 4 sites
# Project purpose:                    Reveal the ongoing change in the PMs variations and ratio fine-to-coarse changes 
# Code author name:                   Munkhtsetseg E
# Where am I (code path):             
# Code purpose:                       Diurnal variation in DZ and UB
# Location of data used in the code:  
# Location of images etc. produced:   
# Date last edited:                   2025-06-01
########################################################################################################################
# open needed R packages for entire code file ---------------------------------------------------------------------
library(ggplot2)
library(tidyverse)
library(here)


# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
data <- read.csv("data/df_processed.csv")

## add order and levels
data$Station.name <- factor(data$Station.name, 
                            levels = c("UB", "DZ",  "ZU", "SS"))  
levels(data$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')
#### hourly data for UB&DZ

data_ub_dz <- data |>
  filter(Station.name %in%  c('UB', 'DZ'))
data_ub_dz$Hour <- as.factor(data_ub_dz$Hour)

data_ub_dz <- data_ub_dz %>%
  arrange(Hour) %>%
  mutate(Hour = fct_relevel(Hour, "23", "0", "1",
                                      "2", "3", "4",
                                      "5", "6", "7", "8",
                                      "9", "10", "11",
                                      "12", "13", "14", "15",
                                      "16", "17", "18",
                                      "19", "20", "21", "22"))
view(data_ub_dz)


# plot daily variations -------------------------------------------------------------------------------------------
p3_daily_01 <- data_ub_dz |>
  ggplot(aes(Hour, pm10*1000)) +
  geom_bar(stat = 'summary', position=position_dodge2(padding = 0.3), alpha=0)+
  geom_boxplot(aes(Hour, pm10*1000, group = Hour, color='PM10'), position= position_nudge(x = -.2), alpha=0, width=0.3, outlier.size=0.0) +
  geom_boxplot(aes(Hour, pm2.5*1000, group = Hour,color='PM2.5'),  position= position_nudge(x=.2), width=0.3, alpha=0, outlier.size=0.0) +
  labs(x = "Local time", y = "Daily variations of PM10 and PM2.5") +
  geom_text(data = annotations_custom_peak1, aes(x = x, y = y, label = label), size = 3) +
  geom_text(data = annotations_custom_peak2, aes(x = x, y = y, label = label), size = 3) +
  geom_rect(
    data = rects_custom_peak1,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "lightgray",
    alpha = 0.09,
    inherit.aes = FALSE
  ) +
  geom_rect(
    data = rects_custom_peak2,
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "lightgray",
    alpha = 0.09,
    inherit.aes = FALSE
  ) +
  theme_bw()+
  theme( 
          plot.subtitle = element_text(family = "Montserrat", size = 12, face = "bold")) +
  scale_color_manual(name='',
                     breaks=c('PM10', 'PM2.5'),
                     values=c('PM2.5'='#ef8a62', 'PM10'='lightblue3'),
                     labels = c(label_pm10, label_pm2.5))+
  facet_wrap(~Station.name,  scales = 'free_y', ncol=1,  strip.position="left") +
  scale_x_discrete( breaks=c(23,0,3, 6,9,12,15,18,21), labels = label_LT, expand = c(0.01, 0.01)) +
  scale_y_continuous(breaks = c(0, 50,100, 150, 180) ,limits = c(0,180), expand = c(0.01,0) ) +
  theme(#strip.text.x = element_blank(), 
    axis.title.y = element_blank(), 
    axis.title.x = element_text(family = "Loretta", size = 10), 
    axis.title.y.left = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()) 

p3_daily_01 <- p3_daily_01 +
  theme( strip.placement = "outside",
         strip.background = element_blank(),
         strip.text.y.left = element_text(angle=0, size = 9, margin = margin(t = 0, b = 2, r = 8, unit = "pt")),
         strip.text.x.top = element_text(angle=90, size = 7, margin = margin(t = 0, b = 2, l = 12, unit = "pt")),
         legend.text = element_text(size=7),
         legend.position = "top", 
         legend.justification = "left",
         legend.key.height = unit(0.3, 'cm'), #change legend key height
         legend.key.width = unit(0.2, 'cm'),
         legend.margin=margin(b = 0, unit='cm'),
         legend.direction = "horizontal")

p3_daily_01 <- p3_daily_01 +
  ggtitle("Daily variations of PM10 and PM2.5 concentrations")+
#  geom_segment(aes(x = 0.5, y = 170, xend = 6.5, yend = 170), linewidth=unit(0.1,"cm")) +
#  geom_segment(aes(x = 13.5, y = 170, xend = 22.5, yend = 170), linewidth=unit(0.1,"cm")) +
  theme(plot.title = element_text(hjust=0.5, size=10),
        axis.scale.y.left = element_blank())



p3_daily_01 



# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/fig03_daily.png"), p3_daily_01, width=6.5, height=5, unit="in", dpi = 300)


