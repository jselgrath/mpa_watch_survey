# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: graph two versions of barriers/difficulties
#       (q6_difficulties2 and q6_barriers) faceted by barrier version,
#       combining two race pairs while keeping all other race categories,
#       with barrier categories on x-axis and counts on y-axis
# ------------------

library(tidyverse)
library(scales)
library(viridis)

# ----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv") %>%
  glimpse()

# 1. Recode combined race pairs while preserving all other race categories
d_race <- d1 %>%
  dplyr::filter(!is.na(q_demographic_race2_minority2)) %>%
  dplyr::mutate(
    respondent_id = dplyr::row_number(),
    race_group = dplyr::case_when(
      q_demographic_race2_minority2 %in% c("Multiracial", "Another race") ~ "Multiracial/Another race",
      q_demographic_race2_minority2 %in% c("Choose not to answer", "White") ~ "White",
      TRUE ~ as.character(q_demographic_race2_minority2)
    )
  )

race_levels <- d_race %>%
  dplyr::count(race_group, sort = TRUE) %>%
  dplyr::pull(race_group)

d_race <- d_race %>%
  dplyr::mutate(race_group = factor(race_group, levels = race_levels))

# 2. Reshape both barrier columns to long format & split multi-select items
barriers_long <- d_race %>%
  tidyr::pivot_longer(
    cols = c(q6_difficulties2, q6_barriers),
    names_to = "barrier_version",
    values_to = "barrier_raw"
  ) %>%
  dplyr::filter(!is.na(barrier_raw), stringr::str_trim(barrier_raw) != "") %>%
  tidyr::separate_longer_delim(barrier_raw, delim = ";") %>%
  dplyr::mutate(
    barrier_category = stringr::str_trim(barrier_raw),
    barrier_version = dplyr::case_when(
      barrier_version == "q6_difficulties2" ~ "Barriers: Original",
      barrier_version == "q6_barriers" ~ "Barriers: Including Write-Ins",
      TRUE ~ barrier_version
    ),
    barrier_version = factor(
      barrier_version,
      levels = c(
        "Barriers: Original",
        "Barriers: Including Write-Ins"
      )
    )
  ) %>%
  dplyr::filter(!is.na(barrier_category), barrier_category != "")

# Denominator: distinct respondents per barrier version and race group
group_totals <- barriers_long %>%
  dplyr::group_by(barrier_version, race_group) %>%
  dplyr::summarise(
    n_respondents = dplyr::n_distinct(respondent_id),
    .groups = "drop"
  )

# Raw counts per barrier version, race group, and category
raw_counts <- barriers_long %>%
  dplyr::group_by(barrier_version, race_group, barrier_category) %>%
  dplyr::summarise(
    count = dplyr::n_distinct(respondent_id),
    .groups = "drop"
  )

# Complete grid within each barrier_version so missing race bars stay aligned
barrier_summary_by_version <- raw_counts %>%
  tidyr::complete(
    barrier_version,
    race_group,
    barrier_category,
    fill = list(count = 0)
  ) %>%
  dplyr::left_join(group_totals, by = c("barrier_version", "race_group")) %>%
  dplyr::mutate(
    n_respondents = dplyr::coalesce(n_respondents, 0L),
    pct = dplyr::if_else(n_respondents > 0, count / n_respondents, 0),
    label = dplyr::if_else(
      count > 0,
      paste0(count, "\n(", scales::percent(pct, accuracy = 0.1), ")"),
      ""
    )
  )

# Order categories overall from most to least frequent (left to right on x-axis)
category_order <- barrier_summary_by_version %>%
  dplyr::group_by(barrier_category) %>%
  dplyr::summarise(total_count = sum(count), .groups = "drop") %>%
  dplyr::filter(total_count > 0) %>%
  dplyr::arrange(dplyr::desc(total_count)) %>%
  dplyr::pull(barrier_category)

barrier_summary_by_version <- barrier_summary_by_version %>%
  dplyr::filter(barrier_category %in% category_order) %>%
  dplyr::mutate(barrier_category = factor(barrier_category, levels = category_order))

glimpse(barrier_summary_by_version)


# save ------------
write_csv(barrier_summary_by_version, "./doc/tbl_barrier_race.csv")
