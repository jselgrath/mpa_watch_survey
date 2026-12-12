# Jennifer Selgrath
# MPA Watch Intercept Survey

# Goal : Driver file to run code for mpa watch intercept survey data analysis

# ------------------
library(tidyverse)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# TO DO - check that duplicates are removed

# survey data ----------------

# review data and remove unneeded columns
source("./bin/mwis_data_cleaning.R")
# input:  ./data/mwis_phase2_20260921.csv
# output: ./results/mwis_p2_clean1.csv

# clean zip and country data
source("./bin/mwis_data_cleaning2.R")
# input:  ./results/mwis_p2_clean1.csv
# output: ./results/mwis_p2_clean2.csv
#         ./doc/country_count.csv

# create categories for residence info: state, international, etc
# TO DO - add variable for local in oregon near Tolowa
source("./bin/mwis_data_cleaning3.R")
# input: ./results/mwis_p2_clean2.csv
# output:  ./results/mwis_p2_clean3_zip.csv


# separate metadata, responses, and no-responses
source("./bin/mwis_data_cleaning4.R")
# input: ./results/mwis_p2_clean3.csv
# output:  ./results/mwis_p2_clean4_metadata.csv
#         ./results/mwis_p2_clean4_maindata_all.csv
#         ./results/mwis_p2_clean4_maindata_responses.csv
#         ./results/mwis_p2_clean4_maindata_non_responses.csv

# clean demographics ------

# clean age datadata
source("./bin/mwis_data_cleaning5.R")
# input:    ./results/mwis_p2_clean4_maindata_responses.csv
# output:   ./results/mwis_p2_clean5.csv

# clean gender data
source("./bin/mwis_data_cleaning6.R")
# input:    ./results/mwis_p2_clean5.csv
# output:   ./results/mwis_p2_clean6.csv

# clean race data
source("./bin/mwis_data_cleaning7_race.R")
# input:    ./results/mwis_p2_clean6.csv
# output:   ./results/mwis_p2_clean7.csv

# cleaned survey time and date info > seasons
source("./bin/mwis_data_cleaning8.R")
# input:    ./results/mwis_p2_clean7.csv
# output:   ./results/mwis_p2_clean8.csv

# make location variable 
source("./bin/mwis_data_cleaning9.R")
# input:    ./results/mwis_p2_clean8.csv
# output:   ./results/mwis_p2_clean9.csv

# clean activities (q3/q4 - clean write ins and create combined categories)
source("./bin/mwis_data_cleaning10.R")
# input:    ./results/mwis_p2_clean9.csv
# output:  ./results/mwis_p2_clean10.csv

# clean challenges/barriers (q6) - simplify category names and clean write in categories
source("./bin/mwis_data_cleaning11.R")
# input:    ./results/mwis_p2_clean10.csv
# output:  ./results/mwis_p2_clean11.csv

# cleaning MPA information sources (q9)
source("./bin/mwis_data_cleaning12.R")
# input:    ./results/mwis_p2_clean11.csv
# output:  ./results/mwis_p2_clean12.csv

# management priority - long form (may skip this till later) (q11) - clean and categorize
# also creates word list but not saved yet
source("./bin/mwis_data_cleaning13.R")
# input:    ./results/mwis_p2_clean12.csv
# output:  ./results/mwis_p2_clean13.csv

# clean transect data and merge with program transect data
source("./bin/mwis_data_cleaning14_transect2.R")
# input:  ./results/mwis_p2_clean13.csv
# output:  ./results/mwis_p2_clean14_transect.csv


# this version has output of errors from GIS file that are missing info
# source("./bin/mwis_data_cleaning14_transect.R")
# input:  ./results/mwis_p2_clean13.csv
# output:  


# clean misc errors 
# source("./bin/mwis_data_cleaning_misc_encoding_errors.R")
# input:  ./results/mwis_p2_clean14.csv
# output:  none - moved cleaning code to first code chunk so it propagated through other cleaning

# ------------------- 
# cleaning > analysis
source("./bin/mwis_data_for_analysis.R")
# input:    ./results/mwis_p2_clean14_transect.csv
# output:   ./results/mwis_p2_clean_final.csv





# -------------------
# summarize no-responses
source("./bin/mwis_graph_q0_non-responses.R")
# input: ./results/mwis_p2_clean4_maindata_non_responses.csv
# output:  ./doc/survey_non_response.png
#         ./results/mwis_p2_clean3_maindata_non_responses2.csv # includes categories

# --------------------
# maps ----
# --------------------

# map of responses by zip (california)
source("./bin/mwis_map_zip.R")
# input: ./gis_data/zip_codes_ca/california_zip_codes4.shp
#         ./results/mwis_p2_clean_final.csv
#         ./gis_data/mpa_ca_state_124/ca_state_mpas_124.shp
# output:  ./doc/mwis_map_zip_codes.png


# map of respondents zip by program (california)
source("./bin/mwis_map_program.R")
# input:    ./gis_data/zip_codes_ca/california_zip_codes4.shp
#           ./results/mwis_p2_clean_final.csv
#           ./gis_data/mpa_ca_state_124/ca_state_mpas_124.shp
# output:   ./doc/mwis_map_program2.png

# map of respondents zip by state 
source("./bin/mwis_map_national.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_map_us_states.png

# map of respondents' states by program (national) (q2)
source("./bin/mwis_map_national2.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_map_us_program_faceted.png    # better output
#           ./doc/mwis_map_us_program2.png          # simpler output
#           ./doc/mwis_map_us_county_faceted.png

# map of respondents zip by country - no US 
source("./bin/mwis_map_international.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_map_international.png

# map of respondents zip by country - with US
# update US N to match manually
source("./bin/mwis_map_international2.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_map_international2.png

# --------------------------
# metadata ----
# --------------------------
# season and time
source("./bin/mwis_graph_meta_season_time.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_meta_survey_season.png
#           ./doc/mwis_graph_meta_survey_season_mpa.png
#           ./doc/mwis_graph_meta_survey_season_program.png
#           ./doc/mwis_graph_meta_transect_time.png
#           ./doc/mwis_graph_meta_transect_time_mpa.png
#           ./doc/mwis_graph_meta_transect_duration.png



# ---------------------------
# univariate graphs -------
# --------------------------
# where started day (q1) 
# origin - percent CA, US, International (bar graph)
source("./bin/mwis_graph_q1_origin_home.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_home_location_DETAIL.png
#           ./doc/mwis_graph_origin_DETAIL.png


# activities (q3/q4 - graph)
source("./bin/mwis_graph_q3_4_purpose_activities.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_activities_all_q3.png
#           ./doc/mwis_graph_activities_most_important_q4.png

# frequency of visit CA beaches (q5)
source("./bin/mwis_graph_q5_frequency.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:  ./doc/mwis_graph_frequency_count_all_q5.png
#         ./doc/mwis_graph_frequency_pct_all_q5.png  

# challenges/barriers (q6) - graph updated categories
source("./bin/mwis_graph_q6_barriers1.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_barriers_all_q6.png
#           ./doc/barrier_summary.csv

# challenges/barriers (q6) - graph original categories
source("./bin/mwis_graph_q6_barriers2.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_barriers_all_q6_original_categories.png

# MPA awareness (q7)
source("./bin/mwis_graph_q7_mpa_awareness.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_mpa_awareness_all_q7.png

# MPA location (q8)
source("./bin/mwis_graph_q8_mpa_location.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_mpa_location_q8.png

# MPA info sources (q9)
source("./bin/mwis_graph_q9_mpa_information_source.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_mpa_information_source2.png

# management priority (q10)
source("./bin/mwis_graph_q10_ocean_management.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_ocean_management_q10.png


# management priority - long form (q11) - graph
source("./bin/mwis_graph_q11_mpa_value_source.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_value_source_not_final.png


# --------------------------------------------------------------
# Demographics  --------
# --------------------------------------------------------------
# graph age classes
source("./bin/mwis_graph_age.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_age_decade.png
#           ./doc/mwis_graph_age_group.png

# graph gender
source("./bin/mwis_graph_gender.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_gender.png

# languages
source("./bin/mwis_graph_languages.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/languages_DETAIL.png  # detail = all, program, etc
#           ./doc/language_non_english_DETAIL.png
#           ./doc/language_no_english_at_home_DETAIL.png

# race 
source("./bin/mwis_graph_race_options.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mpa_graph_race_comparison1.png
#           ./doc/mpa_graph_race_comparison2.png
#           ./doc/mwis_graph_race_indigenous_first.png    # IF classification only







# --------------------------------------------------------------
# multi-variate graphs based on OPC and CDFW Questions --------
# --------------------------------------------------------------

# barriers and demographics (OPC 1) - horizontal bar graphs
source("./bin/mwis_graph_mvar_barriers_demographics.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_mvar_barriers_writein_race.png
#           ./doc/tbl_barrier_by_race.csv
#           ./doc/mwis_graph_mvar_barriers_orig_race.png

# same as above but vertical bar graphs
source("./bin/mwis_graph_mvar_barriers_demographics2.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph_mvar_race_barrier_v1_pct
#           ./doc/mwis_graph_mvar_race_barrier_v2_pct

# table of calculations
source("./bin/mwis_table_mvar_barrier_race.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/tbl_barrier_race.csv

# Frequency × Purpose of Visit  (and potentially Demographics?) (OPC 2)


# Home Location × Purpose of Visit (OPC 3)

# Respondent clustering based on demographics, visitation, awareness, motivations, activities (OPC 4)

# Purpose of Visit × Barriers to Participation x MPA 
source("./bin/mwis_graph2_barriers_activity_mpa.R")
#           ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph2_barriers_purpose_mpa_b.png
#           ./doc/tbl2_barriers_purpose_mpa_b.csv


# Purpose of Visit × Barriers to Participation (CDFW / OPC 5)
source("./bin/mwis_graph2_barriers_activity.R")

# Access and Home Location  × Awareness (CDFW / OPC 6)


# Proximity: Is MPA proximity to home related to MPA awareness?


# Frequency of ocean/coastal area visitation (5) x Access limitations (6)
source("./bin/mwis_graph2_barriers_frequency_mpa.R")
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph2_difficulties_frequency.png
#           ./doc/tbl2_difficulties_frequency.csv
#           ./doc/mwis_graph2_difficulties_frequency_mpa.png
#           ./doc/tbl2_difficulties_frequency_mpa.csv
#           ./doc/mwis_graph2_difficulties_frequency_mpa2.png   #no decline to respond for frequency
#           ./doc/tbl2_difficulties_frequency_mpa2.csv          #no decline to respond for frequency


# Frequency of ocean/coastal area visitation (5) x Importance of ocean/coastal management (10)
# input:    ./results/mwis_p2_clean_final.csv
# output:   
#           
#           
#   
# Frequency of ocean/coastal area visitation (5) x Race/ethnicity (14): Who is accessing the beach and how often? (Would also be interested to see gender (13) and language (15) crossed with frequency of visitation)
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph2_difficulties_frequency.png
#           ./doc/tbl2_difficulties_frequency.csv
#           
#           
#   

# Access limitations (6) x Purpose of visit (3): Are there specific activities that make it worthwhile to overcome difficulties in getting to the beach? 
# input:    ./results/mwis_p2_clean_final.csv
# output:   ./doc/mwis_graph2_difficulties_frequency.png
#           ./doc/tbl2_difficulties_frequency.csv
#           
#           
#   

# --------------------------------------------------------------
# transect information and data -------
# --------------------------------------------------------------
# variables that might be useful: Beach Type, Access, Restrooms, Lifeguard Stations, Lot Parking, Street Parking, Surfing, Diving, Tidepooling, ADA data
# may want to update 
 
# input:    ./results/mwis_p2_clean_final.csv
# output:  





