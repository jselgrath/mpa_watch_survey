# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal : to organize transect data and to clean known errors

# ------------------
library(tidyverse)
library(ggplot2)
library(janitor)
library(colorspace)


# transect manual: https://mpawatch.org/wp-content/uploads/2023/01/MPA-Watch-California-Manual.pdf p10
#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean14.csv") %>% 
  glimpse()

# fix known encoding errors
d2 <- d1 %>%
  mutate(
    m4_site_transect = case_when(
      response_id == "R_1joCkbH2KkgQLIx" ~ "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)",
      response_id %in% c("R_7MRq2ixOQaAOfMd", "R_7643DjsbV0I0iMF", "R_1mO4YuTWXbXaLb1") ~ "Unknown",
      response_id == "R_6YSrHSA0owZkjWp" ~ "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)",
      .default = m4_site_transect))%>%
  mutate(
    m3_program = case_when(  
        response_id == "R_71XEKlOZbEgMzTK" ~ "Heal the Bay",
        .default = m3_program))%>%
  glimpse()





d3 <- d2 %>% 
  # filter(QID7=="Andrew Allanson (EAC Marin)"&QID6=="Aliso Beach (OCCK)")%>%
  glimpse()

d4 <- read_csv("./data/mwis_phase2_20260921.csv") %>% 
  filter(endDate=="2026-07-17 10:35:15")%>% #startDate  endDate recordedDate
  # filter(QID45=="EAC Marin")%>%
  glimpse()




unique(d4$QID45)
"AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)"

unique(d4$QID6)
"Lim Beach 01: Outside MPA Limantour Beach (EAC Marin)" "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)"


d3 <- d2 %>% 
  filter(QID7=="Susan Pierson (EAC Marin)"&QID6=="Scripps 2 (WILDCOAST)")%>%
  glimpse()

d3 <- d2 %>% 
  filter(QID7=="Susan Pierson (EAC Marin)")%>%
  glimpse()

unique(d3$QID6)
"AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)"

unique(d2$m4_site_transect)
"Lim Beach 01: Outside MPA Limantour Beach (EAC Marin)" "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)"


