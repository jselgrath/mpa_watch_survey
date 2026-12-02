# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal : to organize transect data and to clean known errors

# ------------------
library(tidyverse)
library(ggplot2)
library(janitor)


# transect manual: https://mpawatch.org/wp-content/uploads/2023/01/MPA-Watch-California-Manual.pdf p10
#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# transects ----
mpa_codes <- c("SMRMA", "SMCA \\(No-Take\\)", "SMCA", "SMR", "SMP", "FMCA", "FMR", "Special Closure")
pattern <- paste0("\\b(", paste(mpa_codes, collapse = "|"), ")\\b")


d010<-st_read("./gis_data/mwis_transects/mwis_transects_20211202.shp")%>%
  st_transform(3310) %>%
  mutate(
    mpa_b = if_else(str_detect(MPA_NAME, regex("control", ignore_case = TRUE)), 0, 1, missing = 0),
    mpa_type = case_when(
      mpa_b == 0 ~ "Control", # or NA_character_ if you prefer
      TRUE ~ str_extract(MPA_NAME, pattern)))%>%
  glimpse()

glimpse(d010)
d010$m4_site_transect
writeClipboard(as.character(d010$m4_site_transect))

st_crs(d010)

plot(d010[1])
plot(d010)
unique(d010$MPA_NAME)
unique(d010$LENGTH)
unique(d010$WIDTH) # is this based on beach size?
unique(d010$mpa_type)

d010%>%filter(is.na(mpa_type))

# Check which TRANS_NAME values appear more than once in program transects ----
# d010 %>%
#   st_drop_geometry() %>%
#   count(TRANS_NAME) %>%
#   filter(n > 1)
# none 

# check for transect form missing data
check<-d010%>%
  filter(is.na(REGION)|is.na(LENGTH)|is.na(WIDTH)|is.na(RESTROOMS))%>%
  glimpse()



# survey data ------
d1 <- read_csv("./results/mwis_p2_clean13.csv") %>% 
  dplyr::mutate(
    m3_program = dplyr::recode(
      m3_program,
      "Orange County Coastkeeper"    = "OC Coastkeeper",
      "Santa Barbara Channelkeepers" = "SB Channelkeeper",
      "TDN"                          = "Tolowa Dee-ni")) %>% 
  glimpse()

writeClipboard(unique(as.character(d1$m4_site_transect)))

# address known transect errors from dataentry
# check that transects and programs match

# CP4& CP5 should be combined (coal oil point)
# duxbury should be combined

# One program confused during data entry (this one we could manually fix)
# 2026-07-31 19:00:29
# North Zuma Beach (Heal the Bay)
# Marcos Moreno (Heal the Bay)
# So should change the Program from EAC Marin to Heal the Bay because it’s pretty likely he just put the wrong program



# -----------------------------------------------------------------------
# create infrastructure for joining survey and program transect data ----

# survey and program transect crosswalk
crosswalk <- tribble(
  ~survey_transect,                                         ~program_transect,
  "South La Jolla 4 (WILDCOAST)",                           "South La Jolla 4 (SLJ 4)",
  "Matlahuyal 1 (WILDCOAST",                                "Matlahuayl 1 (MAT 1)",
  "Aliso Beach (OCCK)",                                     "Aliso Creek",
  "Campus Point CP1 (SBCK)",                                "CP1",
  "Campus Point CP2 (SBCK)",                                "CP2",
  "Coal Oil Point CP3 (SBCK)",                              "CP3",
  "Coal Oil Point CP4 (SBCK)",                              "CP4",
  "Coal Oil Point CP5 (SBCK)",                              "CP5",
  "Kashtayit K2 (SBCK)",                                    "K2",
  "Lim Beach 01: Outside MPA Limantour Beach (EAC Marin)",  "LIM_BEACH 01: Outside MPA",
  "Lim Beach 03 (Point Reyes SMR) (EAC Marin)",             "LIM_BEACH 03: Point Reyes SMR",
  "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)",  "AG_BEACH 01: Duxbury Reef South",
  "AG Beach 01 and AG Beach 02: Duxbury Reef (EAC Marin)",  "AG_BEACH 02: Agate Beach North",
  "Crescent Bay (OCCK)",                                    "Crescent",
  "Dana Point Headlands (OCCK)",                            "Dana Point",
  "Little Corona (OCCK)",                                   "Little Corona",
  "Swami's 3A (WILDCOAST)",                                 "Swamis 3a",
  "Shaw's Cove (OCCK)",                                     "Shaw's Cove",
  "Castaways (OCCK)",                                       "Castaways",
  "Scripps 2 (WILDCOAST)",                                  "Scripps 2",
  "Pyramid Point 2 (Tolowa Dee-ni' Nation)",                "Pyramid Point 2",
  "Table Rock (OCCK)",                                      "Table Rock DP-SMCA"
  # Add specific transect mappings for Point Dume, Point Vicente, and North Zuma Beach once confirmed
)

# transect look up is needed to deal with duxbury reef transects entered together
transect_lookup <- crosswalk %>%
  dplyr::left_join(
    sf::st_drop_geometry(d010),
    by = c("program_transect" = "TRANS_NAME")
  ) %>%
  dplyr::group_by(survey_transect) %>%
  dplyr::summarise(
    program_transect = paste(unique(program_transect), collapse = " & "),
    TRANS_ID         = paste(unique(TRANS_ID), collapse = ", "),
    MPA_NAME         = dplyr::first(MPA_NAME),
    mpa_b            = dplyr::first(mpa_b),
    mpa_type         = dplyr::first(mpa_type),
    REGION           = dplyr::first(REGION),
    BEACHTYPE        = paste(unique(stats::na.omit(BEACHTYPE)), collapse = " / "),
    LENGTHMILE       = sum(LENGTHMILE, na.rm = TRUE),
    .groups          = "drop"
  )

stopifnot("survey_transect" %in% names(transect_lookup))

d2 <- d1 %>%
  dplyr::left_join(transect_lookup, by = c("m4_site_transect" = "survey_transect")) %>%
  dplyr::glimpse()

dir.create("./doc", showWarnings = FALSE, recursive = TRUE)
dir.create("./results", showWarnings = FALSE, recursive = TRUE)

write_csv(sf::st_drop_geometry(check), "./doc/mwis_transects_missing_data.csv")
write_csv(d2, "./results/mwis_p2_clean14_transect.csv")