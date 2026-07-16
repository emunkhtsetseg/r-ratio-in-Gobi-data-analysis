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
# font functions -----------------------------------------------------------------------------------------------------
library(systemfonts)
register_variant(
  name = "Montserrat E",
  family = "Montserrat",
  weight = "semibold italic",
  features = font_feature(ligatures = "discretionary", letters = "stylistic")
)

# custom_theme_functions  --------------------------------------------------------------------------------------------
theme_custom <- function(){
  theme_minimal() +
    theme(
      axis.text = element_text(family = "Loretta",color = "black", size = 12),
      plot.subtitle = element_text(family = "Montserrat", size = 12, face = "bold"),
      plot.title = element_textbox_simple(margin = margin(0,0,15,0), lineheight = 1.1),
      legend.text = element_textbox_simple(#orientation = "left-rotated",
        width = grid::unit(2.5, "in"),
        hjust = 0, fill = "#F0F7FF",  
        padding = margin(5, 5, 5, 5),
        margin = margin(0, 0, 10, 0)),
      legend.byrow = T,
      legend.direction = "horizontal",
      panel.background = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(), 
      axis.line = element_line(color = "#e7e7e7", size = 0.8, 
                               arrow = arrow(length = unit(2, "mm"))),
      axis.ticks.length = unit(3, "mm"),
      axis.ticks = element_line(color = "#e7e7e7", size = 0.4),
      axis.title.y = element_text(angle = 0),
      strip.placement = "outside",
      strip.background = element_blank(),
      strip.text.y.left = element_text(angle=0, family = "Montserrat", size = 12),
      plot.title.position = "plot",
      legend.position = "none"
    )
}

theme_custom_cowplot <- function(){
  cowplot::theme_cowplot() +
    theme(
      legend.position="none",
      legend.title = element_text(size=9), #change legend title font size
      legend.text = element_text(size=7),
      axis.title.y = element_text(size=9),
      axis.title.x = element_text(size=9),
      axis.text = element_text(size = 8),
      axis.ticks.x=element_blank(),
      panel.grid.minor = element_blank(),
      panel.ontop = F,
      panel.background = element_rect(fill = NA, colour = 'black', size = 0.7))
}


# fig_2
theme_custom_fig2 <- function(){theme_bw()+
  theme(strip.text.x = element_blank(), axis.title.y = element_blank(), 
        strip.placement = "outside",
        strip.background = element_blank(),
        strip.text.y.left = element_text(angle=0),
        legend.key.size = unit(.3, 'cm'), 
        legend.key.height = unit(.2, 'cm'), 
        legend.direction="horizontal",
        legend.position = "inside",
        legend.position.inside = c(0.6, 1),
        legend.title = element_text(size=7), #change legend title font size
        legend.text = element_text(size=7),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
}


# labels, aesthetics, colors -----------------------------------------------------------------------------------------
label_pm2.5 <- bquote(PM[2.5] ~(mu*g~m^{-3}))
label_pm10 <- bquote(PM[10] ~(mu*g~m^{-3}))
labeltext_pm2.5 <- bquote(PM[2.5])
labeltext_pm10 <- bquote(PM[10])


custom_color_scale <- function(){
  scale_color_manual(
    values = c('#937f52','#c4b485', '#b88d2d','#dc9b09')
  )
}

seasonal_color_scale <- function(){
  scale_color_manual(
    values = c('#a6611a','#dfc27d', '#80cdc1','#018571')
  )
}

custom_fill_scale <- function(){
    scale_fill_viridis(discrete = TRUE, alpha=1)
}
custom_shape_scale <- function(){
    scale_shape_manual(values=c(8, 1, 0, 2))
}

custom_size_scale <- function(){
    scale_size_manual(values=c(1,1,1,1)) 
}


# fig 3
# Аннотацийн мэдээлэл
annotations_custom_peak1 <- data.frame(
  x = c(3.5, 3.5),
  y = c(165, 175),
  label = c("(cooking, commuting etc.)", "Morning peak: 7am-12pm "),
  Station.name = c( "DZ")
)

annotations_custom_peak2 <- data.frame(
  x = c(18, 18),
  y = c(165, 175),
  label = c("(heating, coal combustion etc.)", "Nighttime peak: 8pm-4am"),
  Station.name = c( "DZ")
 # Station.name = c("UB", "DZ")
)


## Сегмент, shade  үүсгэх
rects_custom_peak1 <- data.frame(
  Station.name = c("UB", "DZ"),
  xmin = c(0.5, 0.5),
  xmax = c(6.5, 6.5),
  ymin = c(-Inf, -Inf),
  ymax = c(Inf, Inf)
)

rects_custom_peak2 <- data.frame(
  Station.name = c("UB", "DZ"),
  xmin = c(13.5, 13.5),
  xmax = c(22.5, 22.5),
  ymin = c(-Inf, -Inf),
  ymax = c(Inf, Inf)
)




###############
label_pm2.5 <- bquote(~PM[2.5] ~(mu*g~m^{-3}))
label_pm10 <- bquote(~PM[10] ~(mu*g~m^{-3}))

#label_pm2.5 <- expression(~PM[2.5] ~(mu*g~m^{-3}))
#label_pm10 <- expression(~PM[10] ~(mu*g~m^{-3}))

label_month <- c("J", "F", "M", "A", "M", "J", "J", "A", "S", "O", "N", "D")

#### Label of peaks using geom

####### Label of Local Time
label_LT <- c(
  "23" = "7am",
  "0" = "8am",
  "3" = "11am",
  "6" = "2pm",
  "9" = "5pm",
  "12" = "8pm",
  "15" = "11pm",
  "18" = "2am",
  "21" = "5am"
)


# seed and constant values -------------------------------------------------------------------------------------------


# loop functions -----------------------------------------------------------------------------------------------------


