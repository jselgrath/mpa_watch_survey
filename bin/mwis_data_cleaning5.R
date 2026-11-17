# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: demographics - clean age
# -----------------

library(tidyverse)
library(scales)
library(viridis)


#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

year<-2026

# survey data ------
d1<-read_csv("./results/mwis_p2_clean4_maindata_responses.csv")%>%
   glimpse()

# copy text
writeClipboard(d1$q12_year_born)

# ------------------------
# age ----
# -----------------------
# 2. Clean values & group into birth decades
d2 <- d1 %>%
  mutate(
    year_born2 = str_trim(q12_year_born),
    # Fix specific data-entry typos found in your dataset
    fixed_year = case_when(
      year_born2 == "20003"  ~ "2003",
      year_born2 == "1006"   ~ "2006",
      year_born2 == "~1960s" ~ "1965", # Midpoint proxy for decade binning; use NA_character_ if excluding
      TRUE ~ year_born2
    ),
    # Coerce text non-responses ("declined to respond", "surveying error", etc.) to NA
    birth_year = suppressWarnings(as.numeric(fixed_year)),
    # Validate realistic year bounds
    birth_year = if_else(birth_year >= 1920 & birth_year <= 2020, birth_year, NA_real_),
    # Create decade bins (e.g., "1990s")
    birth_decade = paste0(floor(birth_year / 10) * 10, "s")
  ) %>%
  mutate(age=year-birth_year,
          # Create decade bins (e.g., "1990s")
    age_group1 = paste0(floor(age / 10) * 10, "s"))%>%
  filter(age>=18|is.na(age))%>%
   mutate(
    age_group = case_when(
      age >= 18 & age <= 24 ~ "18-24",
      age >= 25 & age <= 34 ~ "25-34",
      age >= 35 & age <= 44 ~ "35-44",
      age >= 45 & age <= 54 ~ "45-54",
      age >= 55 & age <= 64 ~ "55-64",
      age >= 65             ~ "65+",
      TRUE                  ~ NA_character_
    ),
    age_group = factor(
      age_group,
      levels = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+")))%>%
  glimpse()

range(d2$age, na.rm=T) #14/18 86 - added filter above. four minors.


# save -----
write_csv(d2,"./results/mwis_p2_clean5.csv")