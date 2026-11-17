# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: home and origin
# -----------------

library(tidyverse)
library(scales)
library(viridis)
library(clipr)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean8.csv")%>%
   glimpse()

# location ---------------
# Optional: define local zip codes  (otherwise leave NULL)
local.zips <- NULL 

# Classify home location (California, Other States, International) and home location------
d2 <- d1 %>%
  mutate(
    # Day Origin (Home vs Another Location)
    origin = case_when(
      is.na(q1_origin) | str_trim(q1_origin) == "" ~ NA_character_,
      str_detect(q1_origin, regex("^home", ignore_case = TRUE)) ~ "Home",
      TRUE ~ "Another location"
    ),
    
    # Home Location (California, Other States, International)
    loc = case_when(
      # 1. International
      str_detect(international, regex("international", ignore_case = TRUE)) |
        !is.na(q2_other_country) ~ "International",
      
      # 2. California (includes local county and any other CA responses)
      (!is.null(local.zips) & (q2_zip_clean %in% as.numeric(local.zips))) |
        (q2_zip_clean >= 90001 & q2_zip_clean <= 96162) |
        str_detect(residence, regex("california", ignore_case = TRUE)) ~ "California",
      
      # 3. Other US States
      !is.na(q2_zip_clean) |
        str_detect(residence, regex("state_other", ignore_case = TRUE)) ~ "Other States",
      
      TRUE ~ NA_character_
    )
  )%>%
  glimpse()



# save -----------
write_csv(d2,"./results/mwis_p2_clean9.csv")

