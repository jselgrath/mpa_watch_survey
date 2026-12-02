# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: graph respondent survey time, season, and duration
#       faceted by program (m3_program) and transect (program_transect)
# ------------------

library(tidyverse)
library(viridis)
library(scales)

# ----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv") %>%
  glimpse()

# ----------------------------------
# graph (faceted) ----
# ----------------------------------

# 1. season -------------
season_order <- c("Spring", "Summer", "Fall", "Winter")

d_season <- d1 %>%
  filter(
    !is.na(season),
    !is.na(survey_year),
    !is.na(m3_program),
    !is.na(program_transect)
  ) %>%
  mutate(
    season = factor(season, levels = season_order),
    survey_year = factor(survey_year)
  )

n_season_valid <- nrow(d_season)

d_season2 <-d_season %>%
  dplyr::count(m3_program, program_transect, survey_year, season, name = "n") %>%
  tidyr::complete(
    tidyr::nesting(m3_program, program_transect),
    survey_year,
    season,
    fill = list(n = 0)
  ) %>%
  dplyr::group_by(m3_program, program_transect, survey_year) %>%
  dplyr::mutate(
    year_total = sum(n),
    pct = if_else(year_total > 0, round(100 * n / year_total, 1), 0)
  ) %>%
  dplyr::ungroup() 

# graph faceted by program ------------
ggplot(d_season2, aes(x = season, y = n, fill = survey_year)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  # geom_text(
  #   aes(label = if_else(n > 0, paste0(n, "\n(", pct, "%)"), "")),
  #   position = position_dodge(width = 0.78),
  #   vjust = -0.25,
  #   size = 2.5,
  #   lineheight = 0.95
  # ) +
  facet_grid(m3_program ~ .) + #  program_transect
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(
    title = "MPA Watch Intercept Surveys by Season, Year, Program",
    subtitle = paste0("n = ", n_season_valid, " surveys with valid season, year, program, and transect"),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "grey80", fill = NA),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 0, hjust = 1),
    plot.title = element_text(face = "bold"),
    legend.position = "top"  )

ggsave("./doc/mwis_graph_survey_season_faceted_program.png",
  width = 16,
  height = 10,
  dpi = 300,
  bg = "white")




# graph formatted by transect
transect_order_by_program <- d_season2 %>%
  distinct(m3_program, program_transect) %>%
  arrange(m3_program, program_transect) %>%
  pull(program_transect)

d_season3 <- d_season2 %>%
  mutate(program_transect = factor(program_transect, levels = transect_order_by_program))

# Graph faceted by transect, ordered by program
ggplot(d_season2, aes(x = season, y = n, fill = survey_year)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  facet_grid(. ~ program_transect) +
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.22))) +
  labs(
    title = "MPA Watch Intercept Surveys by Season, Year, Program, Transect",
    subtitle = paste0("n = ", n_season_valid, " surveys with valid season, year, program, and transect"),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "grey80", fill = NA),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 90, hjust = 1),
    plot.title = element_text(face = "bold"),
    legend.position = "top"  )

ggsave(  "./doc/mwis_graph_survey_season_faceted_transect.png",
  width = 16,
  height = 10,
  dpi = 300,
  bg = "white")

# 2. time of day -----------
time_order <- c(
  "Morning (5 AM–11 AM)",
  "Afternoon (12 PM–4 PM)",
  "Evening (5 PM–8 PM)"
)

d_time <- d1 %>%
  filter(
    !is.na(time_of_day),
    !is.na(m3_program),
    !is.na(program_transect)
  ) %>%
  mutate(time_of_day = factor(time_of_day, levels = time_order))

n_time_valid <- nrow(d_time)

d_time %>%
  dplyr::count(m3_program, program_transect, time_of_day, name = "n") %>%
  tidyr::complete(
    tidyr::nesting(m3_program, program_transect),
    time_of_day,
    fill = list(n = 0)
  ) %>%
  dplyr::group_by(m3_program, program_transect) %>%
  dplyr::mutate(
    panel_total = sum(n),
    pct = if_else(panel_total > 0, round(100 * n / panel_total, 1), 0)
  ) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = time_of_day, y = n, fill = time_of_day)) +
  geom_col(show.legend = FALSE, width = 0.65) +
  geom_text(
    aes(label = if_else(n > 0, paste0(n, " (", pct, "%)"), "")),
    vjust = -0.35,
    size = 2.8
  ) +
  facet_grid(m3_program ~ program_transect) +
  scale_x_discrete(labels = scales::label_wrap(14), drop = FALSE) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "MPA Watch Intercept Surveys by Time of Day, Program, and Transect",
    subtitle = paste0("n = ", n_time_valid, " surveys with valid start/end hour, program, and transect"),
    x = NULL,
    y = "Number of Surveys"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "grey80", fill = NA),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(size = 9),
    plot.title = element_text(face = "bold")
  )

ggsave(
  "./doc/mwis_graph_survey_time_faceted.png",
  width = 16,
  height = 10,
  dpi = 300,
  bg = "white"
)


# 3. length of survey ----------
d_length <- d1 %>%
  filter(
    !is.na(survey_length_hrs),
    !is.na(m3_program),
    !is.na(program_transect)
  )

n_length_valid <- nrow(d_length)

length_levels <- d_length %>%
  pull(survey_length_hrs) %>%
  unique() %>%
  sort() %>%
  (\(x) paste0(x, " hr", if_else(x == 1, "", "s")))()

d_length %>%
  dplyr::count(m3_program, program_transect, survey_length_hrs, name = "n") %>%
  tidyr::complete(
    tidyr::nesting(m3_program, program_transect),
    survey_length_hrs = sort(unique(d_length$survey_length_hrs)),
    fill = list(n = 0)
  ) %>%
  dplyr::group_by(m3_program, program_transect) %>%
  dplyr::mutate(
    panel_total = sum(n),
    pct = if_else(panel_total > 0, round(100 * n / panel_total, 1), 0),
    length_label = factor(
      paste0(survey_length_hrs, " hr", if_else(survey_length_hrs == 1, "", "s")),
      levels = length_levels
    )
  ) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = length_label, y = n, fill = length_label)) +
  geom_col(show.legend = FALSE, width = 0.65) +
  geom_text(
    aes(label = if_else(n > 0, paste0(n, " (", pct, "%)"), "")),
    vjust = -0.35,
    size = 2.8
  ) +
  facet_grid(m3_program ~ program_transect) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "MPA Watch Intercept Survey Duration by Program and Transect",
    subtitle = paste0("n = ", n_length_valid, " surveys with start/end times, program, and transect (0 hrs = within same hour)"),
    x = "Survey Length",
    y = "Number of Surveys"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(color = "grey80", fill = NA),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(angle = 25, hjust = 1),
    plot.title = element_text(face = "bold")
  )

ggsave(
  "./doc/mwis_graph_survey_length_faceted.png",
  width = 16,
  height = 10,
  dpi = 300,
  bg = "white"
)