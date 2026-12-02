# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: 

# ------------------

library(tidyverse)
library(viridis)
library(scales)

# ----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv") %>%
  glimpse()