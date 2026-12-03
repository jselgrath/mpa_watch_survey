# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: graph two separate versions of barriers/difficulties
#       (q6_difficulties2 and q6_barriers) faceted by race
# ------------------

library(tidyverse)
library(scales)
library(viridis)

# ----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

dir.create("./doc", showWarnings = FALSE, recursive = TRUE)

# survey data ------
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

# Helper to reshape one barrier column into distinct respondent-category pairs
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

# Helper to summarize one barrier version by collapsed race group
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
      barrier_category = factor(barrier_category, levels = category_order)
    )
}

# Helper to build a single-version race-faceted bar chart
plot_barrier_version <- function(summary_df, title_text, n_valid_respondents) {
  ggplot(
    summary_df,
    aes(x = count, y = barrier_category, fill = race_collapsed)
  ) +
    geom_col(width = 0.68, show.legend = FALSE) +
    geom_text(
      aes(label = label),
      hjust = -0.08,
      size = 3.0,
      color = "black"
    ) +
    facet_wrap(~ race_facet_label, scales = "free_x") +
    viridis::scale_fill_viridis(
      discrete = TRUE,
      option = "D",
      begin = 0.15,
      end = 0.85
    ) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.28))) +
    labs(
      title = title_text,
      subtitle = paste0(
        "Respondents with race and barrier data: N = ",
        n_valid_respondents,
        " (barriers are not mutually exclusive; % within race)"
      ),
      x = "Number of Respondents",
      y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", margin = margin(b = 12)),
      strip.text = element_text(face = "bold"),
      panel.border = element_rect(color = "grey80", fill = NA),
      axis.text = element_text(color = "black"),
      axis.title.x = element_text(margin = margin(t = 10)),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank()
    )
}

# 1. Reshape both barrier columns separately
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

# 2. Summarize each version
summary_orig <- summarize_barrier_version(v_orig_long)
summary_writein <- summarize_barrier_version(v_writein_long)
barrier_race_summary <- dplyr::bind_rows(summary_orig, summary_writein)

print(barrier_race_summary, n = Inf)

n_valid_orig <- v_orig_long %>%
  dplyr::pull(respondent_id) %>%
  dplyr::n_distinct()

n_valid_writein <- v_writein_long %>%
  dplyr::pull(respondent_id) %>%
  dplyr::n_distinct()

# 3. Build & save separate graphs ------
p_orig <- plot_barrier_version(
  summary_orig,
  "Reported Barriers/Difficulties by Race: Original Categories",
  n_valid_orig
)

p_writein <- plot_barrier_version(
  summary_writein,
  "Reported Barriers/Difficulties by Race: Including Write-Ins",
  n_valid_writein
)

print(p_orig)
print(p_writein)

ggsave(
  "./doc/mwis_graph_mvar_barriers_orig_race.png",
  plot = p_orig,
  width = 15,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

ggsave(
  "./doc/mwis_graph_mvar_barriers_writein_race.png",
  plot = p_writein,
  width = 15,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

# save -----
write_csv(barrier_race_summary, "./doc/tbl_barrier_by_race.csv")