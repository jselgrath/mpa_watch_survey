# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: graph respondent survey time and season
# ------------------

library(tidyverse)
library(viridis)
library(scales)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean_final.csv")%>%
  glimpse()

# ----------------------------------
# graph ----
# ----------------------------------

# order seasons
season_order <- c("Spring", "Summer", "Fall", "Winter")

# season -------------
d1 %>%
  filter(!is.na(season), !is.na(survey_year)) %>%
  mutate(season = factor(season, levels = season_order)) %>%
  dplyr::count(survey_year, season, name = "n") %>%
  tidyr::complete(survey_year, season, fill = list(n = 0)) %>%
  dplyr::group_by(survey_year) %>%
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = season, y = n, fill = factor(survey_year))) +
  geom_col(position = position_dodge(width = 0.75), width = 0.68) +
  geom_text(
    aes(label = paste0(n, "\n(", pct, "%)")),
    position = position_dodge(width = 0.75),
    vjust = -0.25,
    size = 3.2
  ) +
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "MPA Watch Intercept Surveys by Season and Year",
    subtitle = paste0("n = ", sum(!is.na(d1$season) & !is.na(d1$survey_year)), " valid survey dates"),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

ggsave("./doc/mwis_graph_survey_season.png", width = 12, height = 7, dpi = 300, bg = "white")


# time of day -----------
time_order <- c(
  "Morning (5 AM–11 AM)",
  "Afternoon (12 PM–4 PM)",
  "Evening (5 PM–8 PM)"
)

d1 %>%
  filter(!is.na(time_of_day)) %>%
  dplyr::mutate(time_of_day = factor(time_of_day, levels = time_order)) %>%
  dplyr::count(time_of_day, name = "n") %>%
  tidyr::complete(time_of_day, fill = list(n = 0)) %>%
  dplyr::mutate(pct = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = time_of_day, y = n, fill = time_of_day)) +
  geom_col(show.legend = FALSE, width = 0.62) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")), vjust = -0.4, size = 3.8) +
  scale_x_discrete(labels = scales::label_wrap(18), drop = FALSE) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "MPA Watch Intercept Surveys by Time of Day",
    subtitle = paste0("n = ", sum(!is.na(d1$time_of_day)), " surveys with valid start/end hour"),
    x = NULL,
    y = "Number of Surveys"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("./doc/mwis_graph_survey_time.png", width = 12, height = 7, dpi = 300, bg = "white")



# length of survey ----------
d1 %>%
  filter(!is.na(survey_length_hrs)) %>%
  dplyr::count(survey_length_hrs, name = "n") %>%
  mutate(
    pct = round(100 * n / sum(n), 1),
    length_label = factor(
      paste0(survey_length_hrs, " hr", if_else(survey_length_hrs == 1, "", "s")),
      levels = paste0(sort(unique(survey_length_hrs)), " hr", if_else(sort(unique(survey_length_hrs)) == 1, "", "s"))
    )
  ) %>%
  ggplot(aes(x = length_label, y = n, fill = length_label)) +
  geom_col(show.legend = FALSE, width = 0.65) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")), vjust = -0.4, size = 3.5) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "MPA Watch Intercept Survey Duration",
    subtitle = paste0("n = ", sum(!is.na(d1$survey_length_hrs)), " surveys with both start and end times (0 hrs = within same hour)"),
    x = "Survey Length",
    y = "Number of Surveys"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("./doc/mwis_graph_survey_length.png", width = 12, height = 7, dpi = 300, bg = "white") 
