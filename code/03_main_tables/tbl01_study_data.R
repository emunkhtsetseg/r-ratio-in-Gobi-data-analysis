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
library(tidyverse)
library(here)


# open the PMs NIES data set: hourly, and gap filled --------------------------------------------------------------




# save the plot to the output folder ------------------------------------------------------------------------------
ggsave(here("output/tables/tbl01_study_data.png"), device = agg_png)

