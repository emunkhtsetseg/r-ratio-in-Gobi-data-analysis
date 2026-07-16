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
library(here)
library(readr)
library(tidyverse)      # scale_y_break
source(here("code/00_setup/00_colors.R"))

# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------
data <- read.csv("data/df_processed.csv")

## add order and levels
data$Station.name <- factor(data$Station.name, 
                            levels = c("UB", "DZ",  "ZU", "SS"))  
levels(data$Station.name) <- c('UB', 'DZ', 'ZU', 'SS')
#### hourly data for UB&DZ

label_pm2.5 <- bquote(~PM[2.5] (mu*g/m^3))
label_pm10 <- bquote(~PM[10] (mu*g/m^3))

cols <- c("#d7191c", "#2c7bb6", "#abd9e9", "#fdae61")

########################### Plotting

#################### shape with Month

p3_2_scatter <- data |>
  mutate(Season = case_when(
    Month %in% 1:2 ~ 'NOV-FEB',
    Month %in% 3:6 ~ 'MAR-JUN',
    Month %in% 7:10 ~ 'JUL-OCT',
    Month %in% 11:12 ~ 'NOV-FEB')) |>
  ggplot(aes(as.factor(Season), pm10*1000, color = Visibility,  size = WS)) +
  geom_point() +
  geom_abline(linetype="dashed") +
  facet_wrap(~Station.name, strip.position="left", scales = 'free') +
  scale_shape_manual(values=c(2, 1,  3)) +
  #  scale_color_continuous(trans = 'reverse') +
  # guides(size = guide_legend(ncol = 2)) +
  labs(x = "PM2.5", y = "PM10", shape = " ",  size = "WS (m/s)", color="VIS (km)") +
  theme_minimal() +
  # theme_ipsum() +
  theme_bw() +
  # cowplot::theme_cowplot() +
  theme(
    #  legend.position=c(.73, .70),
    #   legend.direction="horizontal",
    #       legend.position="top", 
    #        legend.box = "vertical",
    legend.key.height = unit(20, "pt"),
    legend.key.spacing.y = unit(1, "pt"),
    legend.title = element_text(size=9, margin = margin(b =10)), #change legend title font size
    legend.text = element_text(size=7, margin = margin(l = 0)),
    #   strip.background=element_rect(colour="black", fill="white"),
    strip.background = element_blank(),
    strip.text.y.left = element_text(angle=0),
    strip.placement = "outside",
    # strip.text.x = element_blank(),
    axis.title.y = element_text(size=12),
    plot.title = element_text(size=5),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "white", linetype = "dashed", size = .1),
    panel.background = element_rect(fill = NA, colour = 'white', size = 0.7)
  )  

p3_2_scatter <- p3_2_scatter + guides(shape = guide_legend(position = "top", reverse = T, 
                                                           legend.title = element_text(size=0, margin = margin(b = 0)),
),
#reverse size order (higher diameter on top) 
size = guide_legend(order = -1))
#reverse color order (higher value on top)
#    color = guide_colorbar(reverse = TRUE)
p3_2_scatter 

###################################### STATION By STATION #########################


p3_2_scatter <- data |>
  mutate(Season = case_when(
    Month %in% 1:2 ~ 'NOV-FEB',
    Month %in% 3:6 ~ 'MAR-JUN',
    Month %in% 7:10 ~ 'JUL-OCT',
    Month %in% 11:12 ~ 'NOV-FEB')) |>
  mutate(VISfactor = case_when(
    Visibility < 10000 &  WS <= 3 ~ 'anthropogenic PM: \nVIS < 10000 & WS ≤ 3',
    Visibility >= 10000 ~ 'other PM: \nVIS ≥ 10 000',
    Visibility < 10000 & WS < 6 & WS > 3~ 'dusty (mixed) PM: \nVIS < 10 000 & 3< WS < 6',
    Visibility < 10000 & WS >= 6  ~ 'dust PM: \n VIS < 10000 & WS ≥ 6')) |>
  # Visibility < 10000 & WS >= 6  ~ paste(("≥")))) |>
  # Visibility < 10000 & WS >= 6  ~ expression(paste("Word Count ", ( WS>6))))
  mutate(WSfactor = case_when(
    WS < 3 ~ 'calm',
    WS >= 3 & WS < 7 ~ 'strong',
    WS > 7 ~ 'very strong')) |>
  # filter(Station.name == "ZU") |>
  ggplot(aes(pm2.5*1000, pm10*1000, shape = Station.name, color = as.factor(VISfactor), size = WS), na.rm=T) +
  geom_point() +
  # geom_abline( linetype="dashed", linewidth=0.1) +
  geom_abline(slope=1.3, linetype="dashed", linewidth=0.2) +
  geom_abline(slope=3, linetype="dashed", linewidth=0.2) +
  facet_wrap(~as.factor(Season), strip.position="top", scales = 'free') +
  scale_shape_manual(values=c(8, 1, 0, 2))+
  # scale_color_discrete("#ef8a62", "#67a9cf", "red") +
  #  scale_color_continuous(trans = 'reverse') +
  # guides(size = guide_legend(ncol = 2)) +
  labs(x = label_pm2.5, y = label_pm10, shape = " ",  color="PMs relative to VIS (km) & WS (m/s):", size = "WS (m/s)" ) +
  #theme_minimal() +
  # theme_ipsum() +
  theme_bw() +
  # cowplot::theme_cowplot() +
  theme(
    #  legend.position=c(.73, .70),
    # legend.direction="horizontal",
    #      legend.position="top", 
    legend.box = "horizontal",
    legend.key.height = unit(0, "pt"),
    legend.key.spacing.y = unit(4, "pt"),
    legend.title = element_text(size=8, margin = margin(b =4)), #change legend title font size
    legend.text = element_text(size=8, margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt")),
    #   strip.background=element_rect(colour="black", fill="white"),
    strip.background = element_blank(),
    # strip.text.y.left = element_text(angle=0),
    strip.text.x.top = element_text(angle=0, size = 7, margin = margin(t = 0, b = 2, l = 12, unit = "pt")),
    strip.placement = "outside",
    # strip.text.x = element_blank(),
    axis.title.y = element_text(size=10),
    axis.title.x = element_text(size=10),
    plot.title = element_text(size=5),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "white", linetype = "dashed", size = .1),
    panel.background = element_rect(fill = NA, colour = 'white', size = 0.2)
  )  

p3_2_scatter <- p3_2_scatter + guides(shape = guide_legend(position = "top", reverse = F, 
                                                           legend.title = element_text(size=0, margin = margin(b = 0)),
),
#reverse size order (higher diameter on top) 
size = guide_legend(order = 1)) +
  scale_y_continuous(limits = c(0,1700), expand = c(0, 0.5)) +
  scale_x_continuous( limits = c(0,1700), expand = c(0, 0.5)) +
  #scale_fill_viridis(discrete = TRUE, alpha=0.1) 
  scale_color_manual(values= cols)
p3_2_scatter



library(grid)
# Create a text
grob1 <- grobTree(textGrob("1:3", x=0.35,  y=0.95, hjust=0,
                           gp=gpar(col="black", fontsize=6
                           )))
grob2 <- grobTree(textGrob("1:1.3", x=0.75,  y=0.95, hjust=0,
                           gp=gpar(col="black", fontsize=6
                                   #, fontface="italic"
                           )))
# Plot
plot <- p3_2_scatter + annotation_custom(grob1) + annotation_custom(grob2)



# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/figures/fig05.png"), plot, width=9, height=2.8, unit="in", dpi = 300, device = agg_png)

