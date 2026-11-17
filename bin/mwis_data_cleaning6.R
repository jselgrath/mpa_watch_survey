# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: demographics - clean gender
# -----------------

library(tidyverse)
library(scales)
library(viridis)


#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# survey data ------
d1<-read_csv("./results/mwis_p2_clean5.csv")%>%
   glimpse()

unique(d1$q13_gender_text) # no responses
unique(d1$q13_gender)

# 1. Clean and group gender into d4 -> $q13_gender2
d2 <- d1 %>%
  mutate(
    q13_gender2 = case_when(
      q13_gender %in% c("Transgender", "Non-binary") ~ "Transgender, non-binary, or another gender",
      q13_gender == "Prefer not to say" | is.na(q13_gender) ~ "Choose not to answer",
      TRUE ~ q13_gender
    ),
    q13_gender2 = factor(
      q13_gender2,
      levels = c(
        "Female",
        "Male",
        "Transgender, non-binary, or another gender",
        "Choose not to answer"
      )))%>%
  glimpse()


write_csv(d2,"./results/mwis_p2_clean6.csv")


