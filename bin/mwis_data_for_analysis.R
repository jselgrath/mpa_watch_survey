# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: turn cleaned data to final dataset for analysis
# -----------------

library(tidyverse)
library(scales)
library(viridis)
library(clipr)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean14_transect.csv")%>%
   glimpse()

# save
write_csv(d1,"./results/mwis_p2_clean_final.csv")