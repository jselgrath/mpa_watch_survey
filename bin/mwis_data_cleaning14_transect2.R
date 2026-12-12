# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal : to organize transect data and to clean known errors

# ------------------
library(tidyverse)
library(ggplot2)
library(janitor)


# transect manual: https://mpawatch.org/wp-content/uploads/2023/01/MPA-Watch-California-Manual.pdf p10
# note: # CP4& CP5 should be combined (coal oil point)

# note: heal the bay issues:
# In the intercept survey, there is one transect for Point Dume, Point Vincente, and North Zuma but in the GIS files there are four transects at each site. Can we check if they surveyed specific ones or all of them?
# Below left = intercept survey transect name, right = GIS file options

# "Point Dume (Heal the Bay)" = 4 transects (SMCA1-SMCA4) at mpa_name=Point Dume SMCA

# "North Zuma Beach (Heal the Bay)" = 4 transects (SMR1,SMR2a,SMR2b,SMR3) at MPA name=Point Dume SMR

# "Point Vicente (Heal the Bay)" = 4 transects ("Point Vicente SMCA Boating", "PVSMCA1", "PVSMCA2", "PVSMCA3") at 

# notes from Zoe: This past summer we did SMR2a, SMCA3, and PVSMCA1. In 2025 it was just SMR2a and PVSMCA1. 
#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# transects ----
mpa_codes <- c("SMRMA", "SMCA \\(No-Take\\)", "SMCA", "SMR", "SMP", "FMCA", "FMR", "Special Closure")
pattern <- paste0("\\b(", paste(mpa_codes, collapse = "|"), ")\\b")

# -----------------------------------------------------------------------
# create infrastructure for joining survey and program transect data ----

# survey and program transect crosswalk - update if add transects ------
crosswalk <- tribble(
  ~survey_transect,                                         ~program_transect,
  "South La Jolla 4 (WILDCOAST)",                           "South La Jolla 4 (SLJ 4)",
  "Matlahuyal 1 (WILDCOAST)",                                "Matlahuayl 1 (MAT 1)",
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
  "Table Rock (OCCK)",                                      "Table Rock DP-SMCA",
  "Point Dume (Heal the Bay)",                              "SMR2a", 
  "Point Vicente (Heal the Bay)",                           "PVSMCA1",
  "North Zuma Beach (Heal the Bay)",                        "SMCA3"
)

# look at qualities of transects


d0 <- sf::st_read("./gis_data/mwis_transects/mwis_transects_20211202.shp", quiet = TRUE) %>%
  sf::st_transform(3310) %>%
  rename_with(tolower)%>%
  arrange(trans_name) %>%
  filter(mpa_name=="Point Vicente SMCA")%>%
  glimpse()

unique(d0$mpa_name) 
  
# load GIS file with transect metadata, filter to just mpa watch intercept survey transects -----
d1 <- sf::st_read("./gis_data/mwis_transects/mwis_transects_20211202.shp", quiet = TRUE) %>%
  sf::st_transform(3310) %>%
  rename_with(tolower)%>% # make column names lowercase
  dplyr::mutate(
    mpa_b = dplyr::if_else(
      stringr::str_detect(mpa_name, stringr::regex("control", ignore_case = TRUE)),
      0L,
      1L,
      missing = 0L),
    mpa_type = dplyr::case_when(
      mpa_b == 0L ~ "Control",
      TRUE ~ stringr::str_extract(mpa_name, pattern)),
    program_transect = trans_name) %>%
  dplyr::semi_join(
    dplyr::distinct(crosswalk, program_transect),
    by = "program_transect") %>%
  mutate(region=if_else(prog_name=="San Diego MPA Watch (WildCoast and San Diego Coastkeeper)","San Diego County",region))%>% # fix misc NA for region
  
  # fix names
    mutate(description=descriptio,water_qualiy=waterquali,parking_street=streetpark,parking_lot=lotparking,development=developmen,tidepooling=tidepoolin,length_mile=lengthmile)%>%
  dplyr::select(-descriptio,-waterquali,-streetpark,-developmen,-lotparking,-tidepoolin,-lengthmile,-trans_name)%>%
  glimpse()

# glimpse(d1)
# writeClipboard(as.character(names(d1)))

# st_crs(d1)

# plot(d1[1])
# plot(d1)
unique(d1$mpa_type)

# only one control
d1%>%filter(d1$mpa_name=="Control PRSOUTH" )%>%
  glimpse()


# survey data ------
d2 <- read_csv("./results/mwis_p2_clean13.csv") %>% 
  dplyr::mutate(
    m3_program = dplyr::recode(
      m3_program,
      "Orange County Coastkeeper"    = "OC Coastkeeper",
      "Santa Barbara Channelkeepers" = "SB Channelkeeper",
      "TDN"                          = "Tolowa Dee-ni")) %>% 
  glimpse()

# writeClipboard(unique(as.character(d2$m4_site_transect)))

# transect look up is needed to deal with duxbury reef transects entered together
transect_lookup <- crosswalk %>%
  dplyr::left_join(
    sf::st_drop_geometry(d1),
    by = c("program_transect" = "program_transect")
  ) %>%
  dplyr::group_by(survey_transect) %>%
  dplyr::summarise(
    program_transect2 = paste(unique(program_transect), collapse = " & "),
    program_transect2 = paste(unique(program_transect), collapse = ", "),
    trans_id         = dplyr::first(trans_id), # if two transects, ID from the first - only for campus point and duxbury
    beachtype2        = paste(unique(stats::na.omit(beachtype)), collapse = " / "),
    length_mile2       = sum(length_mile, na.rm = TRUE),
    .groups          = "drop"
  )

# stopifnot("survey_transect" %in% names(transect_lookup))

d3 <- d2 %>%
  dplyr::left_join(transect_lookup, by = c("m4_site_transect" = "survey_transect")) %>%
  dplyr::left_join(d1, by = c("trans_id" = "trans_id")) %>%
  mutate(mpa_b2 = dplyr::if_else(mpa_b == 1, "MPA Site", "Non-MPA Site"))%>%
  dplyr::glimpse()

d3%>%
  filter(is.na(mpa_b))%>%
  select(m4_site_transect)%>%
  unique()%>%
  glimpse()

# save -----
write_csv(d3, "./results/mwis_p2_clean14_transect.csv")