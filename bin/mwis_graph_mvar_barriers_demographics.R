# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: Graph two separate versions of barriers/difficulties
#       (q6_difficulties2 and q6_barriers)
#       1) Faceted by race (y = barrier)
#       2) Faceted by barrier (y = race, fill = race)
#       All plots use % of respondents within race on a fixed x-axis scale.
# -------------------------------------------------------------------------

library(tidyverse)
library(scales)
library(viridis)

# -------------------------------------------------------------------------
# Setup & Load Data
# -------------------------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

caption_text <- paste0("Questions: *How do you identify your race/ethnicity (Check all that apply)*"," & ","<br>Is there anything that makes being at the beach difficult for you? (Check all that apply)")


d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::mutate(
    respondent_id = dplyr::row_number(),
    race_collapsed = dplyr::case_when(
      q_demographic_race2_minority2 == "Choose not to answer" ~ "White",
      q_demographic_race2_minority2 == "Another race" ~ "Multiracial",
      TRUE ~ as.character(q_demographic_race2_minority2)
    )
  ) %>%
  dplyr::glimpse()

# -------------------------------------------------------------------------
# Helper 1: Reshape one barrier column into distinct respondent-category pairs
# -------------------------------------------------------------------------
prep_barrier_version <- function(df, col_name, version_label) {
  df %>%
    dplyr::filter(
      !is.na(race_collapsed),
      !is.na(.data[[col_name]]),
      stringr::str_trim(.data[[col_name]]) != ""
    ) %>%
    dplyr::mutate(
      barrier_raw = as.character(.data[[col_name]]),
      barrier_version = version_label
    ) %>%
    tidyr::separate_longer_delim(barrier_raw, delim = ";") %>%
    dplyr::mutate(barrier_category = stringr::str_trim(barrier_raw)) %>%
    dplyr::filter(!is.na(barrier_category), barrier_category != "") %>%
    dplyr::distinct(
      respondent_id,
      race_collapsed,
      barrier_version,
      barrier_category
    )
}

# -------------------------------------------------------------------------
# Helper 2: Summarize one barrier version by collapsed race group
# -------------------------------------------------------------------------
summarize_barrier_version <- function(df_long) {
  race_group_n <- df_long %>%
    dplyr::group_by(race_collapsed) %>%
    dplyr::summarise(
      n_respondents = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(n_respondents), race_collapsed) %>%
    dplyr::mutate(
      race_facet_label = paste0(race_collapsed, " (n=", n_respondents, ")")
    )

  # Order barriers from smallest to largest so largest appears at top after coord/y-axis
  category_order <- df_long %>%
    dplyr::count(barrier_category, name = "total_count") %>%
    dplyr::arrange(total_count, barrier_category) %>%
    dplyr::pull(barrier_category)

  df_long %>%
    dplyr::group_by(
      race_collapsed,
      barrier_version,
      barrier_category
    ) %>%
    dplyr::summarise(
      count = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    ) %>%
    # Ensure zero-count race x barrier combinations are kept for clean barrier facets
    tidyr::complete(
      race_collapsed = race_group_n$race_collapsed,
      barrier_category = category_order,
      fill = list(
        barrier_version = unique(df_long$barrier_version)[1],
        count = 0
      )
    ) %>%
    dplyr::left_join(
      race_group_n,
      by = "race_collapsed"
    ) %>%
    dplyr::mutate(
      pct = dplyr::if_else(n_respondents > 0, count / n_respondents, 0),
      label = paste0(count, " (", scales::percent(pct, accuracy = 0.1), ")"),
      race_collapsed = factor(
        race_collapsed,
        levels = race_group_n$race_collapsed
      ),
      race_facet_label = factor(
        race_facet_label,
        levels = race_group_n$race_facet_label
      ),
      barrier_category = factor(barrier_category, levels = category_order),
      # Top-to-bottom barrier order (largest first) for barrier-faceted panels
      barrier_facet = factor(barrier_category, levels = rev(category_order))
    )
}

# -------------------------------------------------------------------------
# Helper 3A: Faceted by Race (x = %, fixed range, no bar text labels)
# -------------------------------------------------------------------------
plot_barrier_by_race <- function(summary_df, title_text, n_valid_respondents, x_max) {
  ggplot(
    summary_df,
    aes(x = pct, y = barrier_category, fill = race_collapsed)
  ) +
    geom_col(width = 0.68, show.legend = FALSE) +
    facet_wrap(~ race_facet_label) +
    viridis::scale_fill_viridis(
      discrete = TRUE,
      option = "D",
      begin = 0.15,
      end = 0.85
    ) +
    scale_x_continuous(
      limits = c(0, x_max),
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.04))
    ) +
    labs(
      title = title_text,
      subtitle = paste0(
        "n = ",
        n_valid_respondents,
        " (barriers not mutually exclusive; % respondents within race)"
      ),
      x = "% Respondents Within Race",
      y = NULL,
    caption  = caption_text
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", margin = margin(b = 12)),
      strip.text = element_text(face = "bold"),
      panel.border = element_rect(color = "grey80", fill = NA),
      axis.text = element_text(color = "black"),
      axis.title.x = element_text(margin = margin(t = 10)),
      plot.caption       = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank()
    )
}

# -------------------------------------------------------------------------
# Helper 3B: Faceted by Barrier (y = race, fill = race, x = %, fixed range)
# -------------------------------------------------------------------------
plot_barrier_by_category <- function(summary_df, title_text, n_valid_respondents, x_max) {
  # Reverse race factor on y-axis so largest race group appears at top of each facet
  plot_df <- summary_df %>%
    dplyr::mutate(
      race_y = factor(race_collapsed, levels = rev(levels(race_collapsed)))
    )

  ggplot(
    plot_df,
    aes(x = pct, y = race_y, fill = race_collapsed)
  ) +
    geom_col(width = 0.68) +
    facet_wrap(~ barrier_facet, labeller = label_wrap_gen(width = 28)) +
    viridis::scale_fill_viridis(
      discrete = TRUE,
      option = "D",
      begin = 0.15,
      end = 0.85,
      name = "Race / Ethnicity"
    ) +
    scale_x_continuous(
      limits = c(0, x_max),
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.04))
    ) +
    labs(
      title = title_text,
      subtitle = paste0(
        "n = ",
        n_valid_respondents,
        " (barriers not mutually exclusive; % respondents within race)"
      ),
      x = "% Respondents Within Race",
      y = NULL,
      caption  = caption_text
    ) +
    theme_minimal(base_size = 16) +
    theme(
      plot.title = element_text(face = "bold", margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", margin = margin(b = 12)),
      strip.text = element_text(face = "bold", size = 10),
      panel.border = element_rect(color = "grey80", fill = NA),
      axis.text = element_text(color = "black"),
      axis.title.x = element_text(margin = margin(t = 10)),
      legend.position = "bottom",
      legend.title = element_text(face = "bold"),
      plot.caption       = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank()
    ) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
}

# -------------------------------------------------------------------------
# 1. Reshape Both Barrier Columns Separately
# -------------------------------------------------------------------------
v_orig_long <- prep_barrier_version(
  d1,
  "q6_difficulties2",
  "Original Categories (q6_difficulties2)"
)

v_writein_long <- prep_barrier_version(
  d1,
  "q6_barriers",
  "Including Write-Ins (q6_barriers)"
)

# -------------------------------------------------------------------------
# 2. Summarize Each Version & Compute Shared Fixed X-Axis Limit
# -------------------------------------------------------------------------
summary_orig <- summarize_barrier_version(v_orig_long)
summary_writein <- summarize_barrier_version(v_writein_long)
barrier_race_summary <- dplyr::bind_rows(summary_orig, summary_writein)

print(barrier_race_summary, n = Inf)

# Shared fixed x-axis upper bound (rounded up to nearest 10%, e.g. 0.60 or 0.70)
max_x_limit <- ceiling(max(barrier_race_summary$pct, na.rm = TRUE) * 10) / 10

n_valid_orig <- v_orig_long %>%
  dplyr::pull(respondent_id) %>%
  dplyr::n_distinct()

n_valid_writein <- v_writein_long %>%
  dplyr::pull(respondent_id) %>%
  dplyr::n_distinct()

# -------------------------------------------------------------------------
# 3A. Build & Save Graphs Faceted by Race
# -------------------------------------------------------------------------
p_orig <- plot_barrier_by_race(
  summary_orig,
  "Barriers by Race",
  n_valid_orig,
  x_max = max_x_limit
)

p_writein <- plot_barrier_by_race(
  summary_writein,
  "Barriers by Race: Write-Ins",
  n_valid_writein,
  x_max = max_x_limit
)

print(p_orig)
print(p_writein)

ggsave(
  "./doc/mwis_graph_mvar_barriers_race.png",
  plot = p_orig,
  width = 15,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "./doc/mwis_graph_mvar_barriers_race2.png",
  plot = p_writein,
  width = 15,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

# -------------------------------------------------------------------------
# 3B. Build & Save Graphs Faceted by Barrier (Color = Race)
# -------------------------------------------------------------------------
p_orig_by_barrier <- plot_barrier_by_category(
  summary_orig,
  "Barriers by Race",
  n_valid_orig,
  x_max = max_x_limit
)

p_writein_by_barrier <- plot_barrier_by_category(
  summary_writein,
  "Barriers by Race: Write-Ins",
  n_valid_writein,
  x_max = max_x_limit
)

print(p_orig_by_barrier)
print(p_writein_by_barrier)

ggsave(
  "./doc/mwis_graph_mvar_barriers_race3.png",
  plot = p_orig_by_barrier,
  width = 15,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "./doc/mwis_graph_mvar_barriers_race4.png",
  plot = p_writein_by_barrier,
  width = 15,
  height = 9.5,
  dpi = 300,
  bg = "white"
)

# -------------------------------------------------------------------------
# 4. Save Summary Table
# -------------------------------------------------------------------------
write_csv(barrier_race_summary, "./doc/tbl_barrier_by_race.csv")