# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: graph respondent survey time and season
# ------------------

library(tidyverse)
library(viridis)
library(scales)
# --------------------------------------------------
rm(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

season_order <- c("Spring", "Summer", "Fall", "Winter")

time_order <- c(
  "Morning (5 AM–11 AM)",
  "Afternoon (12 PM–4 PM)",
  "Evening (5 PM–8 PM)"
)

time_axis_labels <- c(
  "Morning (5 AM–11 AM)"   = "Morning\n(5 AM–11 AM)",
  "Afternoon (12 PM–4 PM)" = "Afternoon\n(12 PM–4 PM)",
  "Evening (5 PM–8 PM)"    = "Evening\n(5 PM–8 PM)"
)

theme_mwis_base <- theme_minimal(base_size = 18) +
  theme(
    text = element_text(color = "black"),
    plot.title = element_text(face = "bold", color = "black"),
    plot.subtitle = element_text(color = "black"),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    legend.text = element_text(color = "black"),
    legend.title = element_text(color = "black"),
    strip.text = element_text(face = "bold", color = "black"),
    panel.grid.major.x = element_blank()
  )

# 1. Load and standardize base fields -------------------------------------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::mutate(
    mpa_b2_clean = dplyr::case_when(
      is.na(mpa_b2) | stringr::str_trim(as.character(mpa_b2)) == "" ~ NA_character_,
      stringr::str_trim(as.character(mpa_b2)) %in% c("MPA", "MPA Site") ~ "MPA Site",
      stringr::str_trim(as.character(mpa_b2)) %in% c("Non-MPA", "Non-MPA Site") ~ "Non-MPA Site",
      TRUE ~ stringr::str_trim(as.character(mpa_b2))
    ),
    mpa_b2_clean = factor(mpa_b2_clean, levels = c("MPA Site", "Non-MPA Site"))
  ) %>%
    dplyr::mutate(
      m3_program = dplyr::recode(
      m3_program,
      "OC Coastkeeper"    = "OC CK",
      "SB Channelkeeper" = "SB CK",
      "Tolowa Dee-ni"                = "Tolowa"))%>%
  glimpse()

unique(d1$m3_program)

# Helper for single-variable categorical bar charts with count + pct -----
plot_cat_bar <- function(
  df,
  x_var,
  x_levels = NULL,
  x_labels = NULL,
  fill_palette_end = 0.9,
  title_text,
  subtitle_text,
  x_title = NULL,
  y_title = "Number of Surveys",
  out_path = NULL,
  width = 12,
  height = 7
) {
  d_sub <- df %>%
    dplyr::filter(!is.na(.data[[x_var]]), stringr::str_trim(as.character(.data[[x_var]])) != "") %>%
    dplyr::mutate(
      .x_cat = if (!is.null(x_levels)) {
        factor(stringr::str_trim(as.character(.data[[x_var]])), levels = x_levels)
      } else {
        factor(stringr::str_trim(as.character(.data[[x_var]])))
      }
    ) %>%
    dplyr::filter(!is.na(.x_cat))

  n_valid <- nrow(d_sub)

  plot_tbl <- d_sub %>%
    dplyr::count(.x_cat, name = "n") %>%
    tidyr::complete(.x_cat, fill = list(n = 0L)) %>%
    dplyr::mutate(
      pct = if (n_valid > 0) round(100 * n / n_valid, 1) else rep(0, dplyr::n()),
      label = paste0(scales::comma(n), " (", pct, "%)")
    )

  x_scale <- if (!is.null(x_labels)) {
    scale_x_discrete(labels = x_labels, drop = FALSE)
  } else {
    scale_x_discrete(drop = FALSE)
  }

  p <- ggplot(plot_tbl, aes(x = .x_cat, y = n, fill = .x_cat)) +
    geom_col(show.legend = FALSE, width = 0.62) +
    geom_text(aes(label = label), vjust = -0.4, size = 5, color = "black") +
    x_scale +
    scale_fill_viridis(discrete = TRUE, option = "D", end = fill_palette_end) +
    scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.14))) +
    labs(title = title_text, subtitle = subtitle_text, x = x_title, y = y_title) +
    theme_mwis_base

  print(p)
  if (!is.null(out_path)) {
    ggsave(out_path, plot = p, width = width, height = height, dpi = 300, bg = "white")
  }
  invisible(p)
}

# 2. Season x survey_year (overall) ---------------------------------------
d_season_yr <- d1 %>%
  dplyr::filter(!is.na(season), !is.na(survey_year)) %>%
  dplyr::mutate(
    season = factor(season, levels = season_order),
    yr_fac = factor(survey_year)
  )

p_season_yr <- d_season_yr %>%
  dplyr::count(yr_fac, season, name = "n") %>%
  tidyr::complete(yr_fac, season, fill = list(n = 0L)) %>%
  dplyr::group_by(yr_fac) %>%
  dplyr::mutate(
    pct = dplyr::case_when(
      sum(n) > 0 ~ round(100 * n / sum(n), 1),
      TRUE ~ 0
    ),
    label = paste0(scales::comma(n), "\n(", pct, "%)")
  ) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = season, y = n, fill = yr_fac, group = yr_fac)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.68) +
  geom_text(
    aes(label = label),
    position = position_dodge(width = 0.75),
    vjust = -0.25,
    size = 5,
    color = "black"
  ) +
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.16))) +
  labs(
    title = "MPA Watch Intercept Surveys by Season and Year",
    subtitle = paste0("n = ", scales::comma(nrow(d_season_yr))),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_mwis_base +
  theme(legend.position = "top")

print(p_season_yr)
ggsave("./doc/mwis_graph_meta_survey_season.png", plot = p_season_yr, width = 12, height = 7, dpi = 300, bg = "white")

# 3. Season x survey_year faceted by mpa_b2_clean -------------------------
d_season_mpa <- d_season_yr %>%
  dplyr::filter(!is.na(mpa_b2_clean))

facet_n_season <- d_season_mpa %>%
  dplyr::count(mpa_b2_clean, name = "n_facet")

strip_labels_season <- stats::setNames(
  paste0(as.character(facet_n_season$mpa_b2_clean), " (n = ", scales::comma(facet_n_season$n_facet), ")"),
  as.character(facet_n_season$mpa_b2_clean)
)

p_season_mpa <- d_season_mpa %>%
  dplyr::count(mpa_b2_clean, yr_fac, season, name = "n") %>%
  tidyr::complete(
    mpa_b2_clean = levels(d_season_mpa$mpa_b2_clean),
    yr_fac = levels(d_season_mpa$yr_fac),
    season = levels(d_season_mpa$season),
    fill = list(n = 0L)
  ) %>%
  dplyr::group_by(mpa_b2_clean, yr_fac) %>%
  dplyr::mutate(
    pct = dplyr::case_when(
      sum(n) > 0 ~ round(100 * n / sum(n), 1),
      TRUE ~ 0
    ),
    label = paste0(scales::comma(n), "\n(", pct, "%)")
  ) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = season, y = n, fill = yr_fac, group = yr_fac)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.68) +
  geom_text(
    aes(label = label),
    position = position_dodge(width = 0.75),
    vjust = -0.25,
    size = 5,
    color = "black"
  ) +
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.20))
  ) +
  facet_wrap(~ mpa_b2_clean, labeller = ggplot2::as_labeller(strip_labels_season)) +
  labs(
    title = "MPA Watch Intercept Surveys by Season and Year",
    subtitle = paste0("n = ", scales::comma(nrow(d_season_mpa))),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_mwis_base +
  theme(
    legend.position = "top",
    panel.border = element_rect(color = "grey80", fill = NA)
  )

print(p_season_mpa)
ggsave("./doc/mwis_graph_meta_survey_season_mpa.png", plot = p_season_mpa, width = 14, height = 7.5, dpi = 300, bg = "white")


# 4. Season x survey_year faceted by program -------
d_season_prog <- d1 %>%
  dplyr::filter(
    !is.na(season),
    !is.na(survey_year),
    !is.na(m3_program),
    !is.na(m3_program)
  ) %>%
  dplyr::mutate(
    season = factor(season, levels = season_order),
    yr_fac = factor(survey_year)
  )

transect_order_by_program <- d_season_prog %>%
  dplyr::distinct(m3_program, m3_program) %>%
  dplyr::arrange(m3_program, m3_program) %>%
  dplyr::pull(m3_program) %>%
  unique()

season_program_tbl <- d_season_prog %>%
  dplyr::mutate(m3_program = factor(m3_program, levels = transect_order_by_program)) %>%
  dplyr::count(m3_program, yr_fac, season, name = "n") %>%
  tidyr::complete(
    m3_program = levels(factor(m3_program, levels = transect_order_by_program)),
    yr_fac = levels(d_season_prog$yr_fac),
    season = levels(d_season_prog$season),
    fill = list(n = 0L)
  )

p_season_program<- ggplot(season_program_tbl, aes(x = season, y = n, fill = yr_fac, group = yr_fac)) +
  geom_col(position = position_dodge(width = 0.78), width = 0.7) +
  facet_grid(m3_program~.) +
  scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.2, end = 0.75) +
  scale_y_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.22))) +
  labs(
    title = "MPA Watch Intercept Surveys",
    subtitle = paste0("n = ", scales::comma(nrow(d_season_prog))),
    x = "Season",
    y = "Number of Surveys",
    fill = "Survey Year"
  ) +
  theme_mwis_base +
  theme(
    axis.text.x = element_text(angle = 0, hjust = 1, vjust = 0.5),
    panel.border = element_rect(color = "grey80", fill = NA),
    legend.position = "top"
  )

print(p_season_program)
ggsave("./doc/mwis_graph_meta_survey_season_program.png", plot = p_season_program, width = 8, height = 11, dpi = 300, bg = "white")

# 5. Time of day (overall + faceted by MPA site type) --------------------
n_time_overall <- d1 %>%
  dplyr::filter(!is.na(time_of_day), stringr::str_trim(as.character(time_of_day)) != "", !is.na(factor(stringr::str_trim(as.character(time_of_day)), levels = time_order))) %>%
  nrow()

plot_cat_bar(
  df = d1,
  x_var = "time_of_day",
  x_levels = time_order,
  x_labels = time_axis_labels,
  fill_palette_end = 0.9,
  title_text = "MPA Watch Intercept Surveys by Time of Day",
  subtitle_text = paste0("n = ", scales::comma(n_time_overall)),
  x_title = NULL,
  y_title = "Number of Surveys",
  out_path = "./doc/mwis_graph_meta_transect_time.png",
  width = 12,
  height = 7
)

d_time_mpa <- d1 %>%
  dplyr::filter(
    !is.na(time_of_day),
    stringr::str_trim(as.character(time_of_day)) != "",
    !is.na(mpa_b2_clean)
  ) %>%
  dplyr::mutate(time_of_day = factor(stringr::str_trim(as.character(time_of_day)), levels = time_order)) %>%
  dplyr::filter(!is.na(time_of_day))

facet_n_time <- d_time_mpa %>%
  dplyr::count(mpa_b2_clean, name = "n_facet")

strip_labels_time <- stats::setNames(
  paste0(as.character(facet_n_time$mpa_b2_clean), " (n = ", scales::comma(facet_n_time$n_facet), ")"),
  as.character(facet_n_time$mpa_b2_clean)
)

p_time_facet <- d_time_mpa %>%
  dplyr::count(mpa_b2_clean, time_of_day, name = "n") %>%
  tidyr::complete(
    mpa_b2_clean = levels(d_time_mpa$mpa_b2_clean),
    time_of_day = levels(d_time_mpa$time_of_day),
    fill = list(n = 0L)
  ) %>%
  dplyr::group_by(mpa_b2_clean) %>%
  dplyr::mutate(
    pct = dplyr::case_when(
      sum(n) > 0 ~ round(100 * n / sum(n), 1),
      TRUE ~ 0
    ),
    label = paste0(scales::comma(n), " (", pct, "%)")
  ) %>%
  dplyr::ungroup() %>%
  ggplot(aes(x = time_of_day, y = n, fill = time_of_day)) +
  geom_col(show.legend = FALSE, width = 0.62) +
  geom_text(
    aes(label = label),
    vjust = -0.4,
    size = 5,
    color = "black"
  ) +
  scale_x_discrete(labels = time_axis_labels, drop = FALSE) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(
    labels = scales::comma,
    expand = expansion(mult = c(0, 0.14))
  ) +
  facet_wrap(~ mpa_b2_clean, labeller = ggplot2::as_labeller(strip_labels_time)) +
  labs(
    title = "MPA Watch Intercept Transects by Time of Day",
    subtitle = paste0("n = ", scales::comma(nrow(d_time_mpa))),
    x = "Time of Day",
    y = "Number of Surveys"
  ) +
  theme_mwis_base +
  theme(panel.border = element_rect(color = "grey80", fill = NA))

print(p_time_facet)
ggsave("./doc/mwis_graph_meta_transect_time_mpa.png", plot = p_time_facet, width = 13, height = 7, dpi = 300, bg = "white")

# 6. Transect duration ----------------------------------------------------
d_dur <- d1 %>%
  dplyr::filter(!is.na(survey_length_hrs)) %>%
  dplyr::mutate(
    dur_chr = paste0(survey_length_hrs, " hr", dplyr::if_else(survey_length_hrs == 1, "", "s"))
  )

dur_lvls <- d_dur %>%
  dplyr::distinct(survey_length_hrs, dur_chr) %>%
  dplyr::arrange(survey_length_hrs) %>%
  dplyr::pull(dur_chr)

plot_cat_bar(
  df = d_dur,
  x_var = "dur_chr",
  x_levels = dur_lvls,
  fill_palette_end = 0.9,  
  title_text = "MPA Watch Intercept Transect Duration",  
  subtitle_text = paste0("n = ", scales::comma(nrow(d_dur)), " (0 hrs = less than one hour)"),  
  x_title = "Transect Duration",  y_title = "Number of Surveys",  
  out_path = "./doc/mwis_graph_meta_transect_duration.png",  width = 12,  height = 7)
