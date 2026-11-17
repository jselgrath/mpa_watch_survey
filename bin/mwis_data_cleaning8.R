# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: clean time and season
# -----------------

library(tidyverse)
library(scales)
library(viridis)
library(clipr)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean7.csv")%>%
   glimpse()

# time/ date variables
# d1$m1_survey_date 
# d1$m2_1_1_start_hour
# d1$m2_3_1_start_ampm 
# d1$m2_1_2_end_hour
# d1$m2_3_2_end_ampm

# writeClipboard(d1$m1_survey_date)
# write_clip(d1$m2_1_1_start_hour)
# writeClipboard(d1$m2_3_1_start_ampm)
# write_clip(d1$m2_1_2_end_hour)
# writeClipboard(d1$m2_3_2_end_ampm)

# year details:  2025-2026, use mixed seperators mm/dd/yyyy or m/d/yyyy or m-d-yyyy - lubridate can deal with all this. some year typos (old year surrounded by new year entries), 1 NA
# time details: high NA for start and end time, and just AM or PM entered. can recover, but maybe set options in future surveys vs write in. AM PM sometimes flipped (usually start AM and end PM but typed AM)
# some survey lengths are 12-15 hours (also 7) are these typos? 9am-4pm may be accurate, other ones seem like morning only surveys

d2 <- d1 %>%
  dplyr::mutate(
    # -------------------------------------------------------------------------
    # 1. Parse survey date (handles both "/" and "-" separators automatically)
    # -------------------------------------------------------------------------
    survey_date_raw = mdy(str_trim(as.character(m1_survey_date))),
    survey_year_raw = year(survey_date_raw),

    survey_date = case_when(
      survey_date_raw == as.Date("2024-08-06") ~ as.Date("2025-08-06"),
      survey_date_raw == as.Date("2025-01-13") ~ as.Date("2026-01-13"),
      survey_date_raw == as.Date("2025-04-25") ~ as.Date("2026-04-25"),
      TRUE ~ survey_date_raw
    ),

    survey_year  = year(survey_date),
    survey_month = month(survey_date, label = TRUE, abbr = FALSE),

    # -------------------------------------------------------------------------
    # 2. Season (Meteorological seasons)
    # -------------------------------------------------------------------------
    season = case_when(
      month(survey_date) %in% c(12, 1, 2)  ~ "Winter",
      month(survey_date) %in% c(3, 4, 5)   ~ "Spring",
      month(survey_date) %in% c(6, 7, 8)   ~ "Summer",
      month(survey_date) %in% c(9, 10, 11) ~ "Fall",
      TRUE ~ NA_character_
    ),
    season = factor(season, levels = c("Winter", "Spring", "Summer", "Fall")),

    # -------------------------------------------------------------------------
    # 3. Convert 12-hour Start & End Hours + AM/PM into 24-hour clock (0–23)
    # -------------------------------------------------------------------------
    start_hr_num = as.numeric(m2_1_1_start_hour),
    start_ampm   = str_to_upper(str_trim(as.character(m2_3_1_start_ampm))),
    start_hour_24 = case_when(
      is.na(start_hr_num) | is.na(start_ampm) | start_hr_num < 1 | start_hr_num > 12 ~ NA_real_,
      start_ampm == "AM" ~ start_hr_num %% 12,
      start_ampm == "PM" ~ (start_hr_num %% 12) + 12,
      TRUE ~ NA_real_
    ),

    end_hr_num = as.numeric(m2_1_2_end_hour),
    end_ampm   = str_to_upper(str_trim(as.character(m2_3_2_end_ampm))),
    end_hour_24 = case_when(
      is.na(end_hr_num) | is.na(end_ampm) | end_hr_num < 1 | end_hr_num > 12 ~ NA_real_,
      end_ampm == "AM" ~ end_hr_num %% 12,
      end_ampm == "PM" ~ (end_hr_num %% 12) + 12,
      TRUE ~ NA_real_
    ),

    # Fix 1: Any hour outside daytime fieldwork (5 AM–8 PM, i.e., 5–20) is an AM/PM flip
    # - 12 AM–4 AM (0–4)   -> +12 hrs -> 12 PM–4 PM (12–16)
    # - 9 PM–11 PM (21–23) -> -12 hrs -> 9 AM–11 AM (9–11)
    start_hour_24 = case_when(
      is.na(start_hour_24) ~ NA_real_,
      start_hour_24 < 5    ~ start_hour_24 + 12,
      start_hour_24 > 20   ~ start_hour_24 - 12,
      TRUE                 ~ start_hour_24
    ),

    end_hour_24 = case_when(
      is.na(end_hour_24) ~ NA_real_,
      end_hour_24 < 5    ~ end_hour_24 + 12,
      end_hour_24 > 20   ~ end_hour_24 - 12,
      TRUE               ~ end_hour_24
    ),

    # Fix 2: Catch remaining PM -> AM typos when start is morning (5–11) and duration > 7 hrs
    end_hour_24 = if_else(
      !is.na(start_hour_24) & !is.na(end_hour_24) &
        start_hour_24 < 12 & (end_hour_24 - start_hour_24) > 7,
      end_hour_24 - 12,
      end_hour_24
    ),

    # Survey length in hours
    survey_length_hrs = case_when(
      is.na(start_hour_24) | is.na(end_hour_24) ~ NA_real_,
      end_hour_24 >= start_hour_24              ~ end_hour_24 - start_hour_24,
      TRUE                                      ~ NA_real_
    ),

    # Best available representative hour for the survey shift
    survey_hour_24 = coalesce(start_hour_24, end_hour_24),

    # -------------------------------------------------------------------------
    # 4. Daytime-only Time of Day categories
    # -------------------------------------------------------------------------
    time_of_day = case_when(
      is.na(survey_hour_24) ~ NA_character_,
      survey_hour_24 >= 5  & survey_hour_24 < 12 ~ "Morning (5 AM–11 AM)",
      survey_hour_24 >= 12 & survey_hour_24 < 17 ~ "Afternoon (12 PM–4 PM)",
      TRUE                                       ~ "Evening (5 PM–8 PM)"
    ),
    time_of_day = factor(
      time_of_day,
      levels = c(
        "Morning (5 AM–11 AM)",
        "Afternoon (12 PM–4 PM)",
        "Evening (5 PM–8 PM)"
      )
    )
  ) %>%
  select(-start_hr_num, -start_ampm, -end_hr_num, -end_ampm) %>%
  glimpse()

# check-----------
# 1. Check year & season breakdown
d2 %>% dplyr::count(survey_year, season)

# 2. Check time-of-day distribution
d2 %>% 
  dplyr::count(time_of_day)

d2 %>%
  filter(time_of_day == "Night (9 PM–4 AM)") %>%
  dplyr::select(
    m1_survey_date,
    m2_1_1_start_hour, m2_3_1_start_ampm,
    m2_1_2_end_hour, m2_3_2_end_ampm,
    start_hour_24, end_hour_24, survey_hour_24
  )

# 3. Flag any rows where end time is earlier than start time (potential AM/PM typo)
d2 %>%
  filter(!is.na(start_hour_24), !is.na(end_hour_24), end_hour_24 < start_hour_24) %>%
  dplyr::select(m1_survey_date, m2_1_1_start_hour, m2_3_1_start_ampm, m2_1_2_end_hour, m2_3_2_end_ampm)

# Summary of valid survey lengths
d2 %>%
  dplyr::count(survey_length_hrs)

# look at very long surveys
d2%>%
  filter(survey_length_hrs>=7)%>%
  dplyr::select(m2_1_1_start_hour,m2_1_2_end_hour,start_hour_24,end_hour_24,survey_length_hrs)


# save--------
write_csv(d2,"./results/mwis_p2_clean8.csv")

