# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: demographics - race

# References:

# 1) OMB Bulletin 00-02: Guidance on Aggregation and Allocation of Data on Race for Use in Civil Rights Monitoring and Enforcement
# https://obamawhitehouse.archives.gov/omb/bulletins_b00-02/
      # II. Allocation Guidance: Federal agencies will use the following rules to allocate multiple race responses for use in civil rights monitoring and enforcement.
      # - Responses in the five single race categories are not allocated.
      # - Responses that combine one minority race and white are allocated to the minority race.
      # - Responses that include two or more minority races are allocated as follows:
      # If the enforcement action is in response to a complaint, allocate to the race that the complainant alleges the discrimination was based on.
      # If the enforcement action requires assessing disparate impact or discriminatory patterns, analyze the patterns based on alternative allocations to each of the minority groups.

# here: OMB Bulletin 00-02 Allocation - version 1 (multiracial) - allocates two or more minority races to "multiracial"
# here: OMB Bulletin 00-02 Allocation - version 2 (indigenous aware) - allocates two or more minority races including american indian and alaska native to american indian and alaska native

# 2) OMB Statistical Policy Directive No. 15: Standards for Maintaining, Collecting, and Presenting Federal Data on Race and Ethnicity (SPD 15)
# https://spd15revision.gov/content/spd15revision/en/2024-spd15.html
# Approach 1, alone or in combination: Multiracial people count multiple times - once per race. This practice has been in place since the 1997 revision of SPD 15 and is useful if the goal is capturing all people who might face a given life experience (e.g., increased risk of a disease or discrimination). Percentages across the categories sum to greater than 100 percent because the response categories are not mutually exclusive in this approach.
# Approach 2, most frequent multiple responses: reports as many possible race and ethnicity combinations as possible.
# Approach 3, combined Multiracial and/or Multiethnic. The combined Multiracial and/or Multiethnic approach presents data for those reporting one of the seven race and/or ethnic categories alone, and then combines all other respondents reporting multiple race and/or ethnicity categories into an aggregated Multiracial and/or Multiethnic category. This approach will often obscure the specific racial and ethnic diversity of the population (e.g., over half of the population who identify as American Indian or Alaska Native and Native Hawaiian or Pacific Islander may be assigned to the Multiracial and/or Multiethnic group). The seven minimum race and ethnicity categories shall be treated co-equally except if a program or collection effort focuses on a specific racial or ethnic group, and as approved by OIRA. 

#3) Revisions to the Standards for the Classification of Federal Data on Race and Ethnicity
# https://obamawhitehouse.archives.gov/omb/fedreg_1997standards
# (1) the Asian or Pacific Islander category will be separated into two categories -- "Asian" and "Native Hawaiian or Other Pacific Islander," and (2) the term "Hispanic" will be changed to "Hispanic or Latino." Hispanic is commonly used in the eastern portion of the United States, whereas Latino is commonly used in the western portion. People can select more than one race. When the two question format is used, the Hispanic origin question should precede the race question. "Alaska Native" should replace the term "Alaskan Native." Central and South American Indians should be classified as American Indian. The term "Hispanic" refers to persons who trace their origin or descent to Mexico, Puerto Rico, Cuba, Central and South America, and other Spanish cultures. American Indian or Alaska Native. A person having origins in any of the original peoples of North and South America (including Central America), and who maintains tribal affiliation or community attachment.  

# Principles: 1. Race and ethnicity may be thought of in terms of social and cultural characteristics as well as ancestry. 2. Respect for individual dignity should guide the processes and methods for collecting data on race and ethnicity; ideally, respondent self-identification should be facilitated to the greatest extent possible. 5. Foremost consideration should be given to data aggregations by race and ethnicity that are useful for statistical analysis and program administration and assessment. 6. The standards should be developed to meet, at a minimum, Federal legislative and programmatic requirements. Consideration should also be given to needs at the State and local government levels, including American Indian tribal and Alaska Native village governments, as well as to general societal needs for these data.


# -----------------

library(tidyverse)
library(scales)
library(viridis)


#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean6.csv")%>%
   glimpse()

# when people select both specific races and also "Another race" or "Choose not to answer" I want to drop those non-specific categories. when people select all of the options or almost all I want to group them as "Another race". If values are NA then I want to classify them as "Choose not to answer". Because they have low samples I want to group Middle Eastern/North African as White (based on Historical OMB Directive 15 (1977–2024)) and Native Hawaiian/Pacific Islander as Asian (then that category can be updated to "Asian American/Pacific Islander"). Historical Federal Standards (1977–1997): Under the original Office of Management and Budget (OMB) Directive 15 established in 1977, the official federal reporting category was explicitly "Asian or Pacific Islander" (API). I want to keep native Americans distinct. Be sure to drop duplicates (e.g., if the were native hawaiian and asian). 

# Task 2: I would like to make binary categories for all original races ($race_white_b, $race_black_b, $race_latinx_b,$race_asian_b, $race_indigenous_b, $race_nhpi_b,$race_meha_b,$race_another_b,$race_na). 

# Task 3: I would like to make four new race columns: 
# 1) $q_demographic_race1_minority1 - follow OMB Bulletin 00-02 Allocation and prioritize classification of non-white races
# 2) $q_demographic_race2_minority2 - indigenous aware (native americans and alaska natives) combined with with OMB Bulletin 00-02
# 3) $q_demographic_race3_equal - omb 2024 guidelines (co-equal multirace)
# 4) $q_demographic_race4 -  The Standard U.S. Census / Polling Benchmark with Hispanic Prioritized
# --------------------------------------

# -----------------------------------------------------------------------------
# Clean & Categorize Race Data for Ocean Access & MPA Watch Surveys
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------
# ("Choose not to answer", NA, and "Another race" -> "Choose not to answer";
#  "Multiracial" remains separate)
# North African > White; Hawaiian and Pacific Islander > API
# -----------------------------------------------------------------------------
clean_survey_race <- function(df, race_col, straightline_thresh = 5) {
  raw_vec <- df %>%
    pull({{ race_col }}) %>%
    as.character()

  f_clean_original_race <- function(val) {
    if (is.na(val) || str_trim(val) == "" || str_trim(val) == "NA") {
      return("Choose not to answer")
    }

    tokens <- str_trim(unlist(str_split(val, ",")))
    tokens <- tokens[tokens != ""]

    tokens <- case_when(
      tokens %in% c("Hispanic or Latino", "Hispanic or Latinx") ~ "Hispanic or Latino",
      tokens %in% c("American Indian or Alaska Native", "Native American or Alaskan Native", "American Indian or Alaskan Native") ~ "American Indian or Alaska Native",
      tokens %in% c("Native Hawaiian or Other Pacific Islander", "Native Hawaiian or other Pacific Islander", "Native Hawaiian or Pacific Islander") ~ "Native Hawaiian or Pacific Islander",
      tokens %in% c("Other", "Another race or ethnicity, please specify:", "Another race or ethnicity", "Another race") ~ "Another race",
      tokens %in% c("Prefer not to say", "Choose not to answer") ~ "Choose not to answer",
      TRUE ~ tokens
    )

    tokens <- unique(tokens)

    non_specific <- c("Another race", "Choose not to answer")
    specific <- setdiff(tokens, non_specific)

    if (length(specific) >= straightline_thresh) {
      return("Another race")
    }

    if (length(specific) > 0) {
      return(sort(specific))
    } else if ("Another race" %in% tokens) {
      return("Another race")
    } else {
      return("Choose not to answer")
    }
  }

  f_group_historical_omb <- function(tokens) {
    grouped <- case_when(
      tokens == "Middle Eastern or North African" ~ "White",
      tokens %in% c("Asian", "Native Hawaiian or Pacific Islander") ~ "Asian American/Pacific Islander",
      TRUE ~ tokens
    )
    sort(unique(grouped))
  }

  orig_tokens <- map(raw_vec, f_clean_original_race)
  grouped_tokens <- map(orig_tokens, f_group_historical_omb)

  df %>%
    mutate(
      # TASK 2: Binary indicators (0/1)
      race_white_b      = as.integer(map_lgl(orig_tokens, ~ "White" %in% .x)),
      race_black_b      = as.integer(map_lgl(orig_tokens, ~ "Black or African American" %in% .x)),
      race_latinx_b     = as.integer(map_lgl(orig_tokens, ~ "Hispanic or Latino" %in% .x)),
      race_asian_b      = as.integer(map_lgl(orig_tokens, ~ "Asian" %in% .x)),
      race_indigenous_b = as.integer(map_lgl(orig_tokens, ~ "American Indian or Alaska Native" %in% .x)),
      race_nhpi_b       = as.integer(map_lgl(orig_tokens, ~ "Native Hawaiian or Pacific Islander" %in% .x)),
      race_meha_b       = as.integer(map_lgl(orig_tokens, ~ "Middle Eastern or North African" %in% .x)),
      race_another_b    = as.integer(map_lgl(orig_tokens, ~ "Another race" %in% .x)),
      race_na           = as.integer(map_lgl(orig_tokens, ~ "Choose not to answer" %in% .x)),

      # TASK 1: Cleaned & grouped multi-select string
      q_demographic_race = map_chr(grouped_tokens, ~ paste(.x, collapse = ", ")),

      # TASK 3 #1: OMB Bulletin 00-02 (multiracial for 2+ non-white groups)
      q_demographic_race1_minority1 = map_chr(grouped_tokens, function(t) {
        if (length(t) == 1 && t %in% c("Choose not to answer", "Another race")) return(t)
        non_white <- setdiff(t, c("White", "Choose not to answer", "Another race"))
        if (length(non_white) == 0) return("White")
        if (length(non_white) == 1) return(non_white)
        return("Multiracial")
      }),

      # TASK 3 #2: OMB Bulletin 00-02 (Indigenous-aware)
      q_demographic_race2_minority2 = map_chr(grouped_tokens, function(t) {
        if (length(t) == 1 && t %in% c("Choose not to answer", "Another race")) return(t)
        if ("American Indian or Alaska Native" %in% t) return("American Indian or Alaska Native")
        non_white <- setdiff(t, c("White", "Choose not to answer", "Another race"))
        if (length(non_white) == 0) return("White")
        if (length(non_white) == 1) return(non_white)
        return("Multiracial")
      }),

      # TASK 3 #3: OMB 2024 co-equal multirace
      q_demographic_race3_equal = map_chr(grouped_tokens, function(t) {
        if (length(t) == 1) return(t)
        non_special <- setdiff(t, c("Choose not to answer", "Another race"))
        if (length(non_special) == 1) return(non_special)
        return("Multiracial")
      }),

      # TASK 3 #4: Census / Polling benchmark (Hispanic prioritized)
      q_demographic_race4_hispanic = map_chr(grouped_tokens, function(t) {
        if (length(t) == 1) return(t)
        if ("Hispanic or Latino" %in% t) return("Hispanic or Latino")
        non_special <- setdiff(t, c("Choose not to answer", "Another race"))
        if (length(non_special) == 1) return(non_special)
        return("Multiracial")
      })
    )
}


# ------------------------------------------
# run function
d2 <- d1 %>%
  clean_survey_race(race_col = q14_race, straightline_thresh = 5) %>%
  glimpse()

# Quick check to confirm "Choose not to answer" is merged into "Another race"
d2 %>%
  dplyr::count(q_demographic_race2_minority2, race_another_b, race_na) %>%
  print()


# save ---------------
write_csv(d2, "./results/mwis_p2_clean7.csv")