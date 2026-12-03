# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: create two separate graphs (barrier version 1 and barrier version 2),
#       faceted by race_group with (n=X) in each facet header,
#       standardized by proportion within race, with updated combined label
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
      q_demographic_race2_minority2 %in% c("Multiracial", "Another race") ~ "Multiracial / Another race",
      q_demographic_race2_minority2 %in% c("Choose not to answer", "White") ~ "White / Unspecified",
      TRUE ~ as.character(q_demographic_race2_minority2)
    )
  )

race_levels <- d_race %>%
  dplyr::count(race_group, sort = TRUE) %>%
  dplyr::pull(race_group)

d_race <- d_race %>%
  dplyr::mutate(race_group = factor(race_group, levels = race_levels))

# 2. Helper function to summarize and plot one barrier column faceted by race_group (n=X)
make_barrier_race_graph <- function(data, barrier_col, version_title, file_stem) {
  long_df <- data %>%
    dplyr::select(respondent_id, race_group, barrier_raw = {{ barrier_col }}) %>%
    dplyr::filter(!is.na(barrier_raw), stringr::str_trim(barrier_raw) != "") %>%
    tidyr::separate_longer_delim(barrier_raw, delim = ";") %>%
    dplyr::mutate(barrier_category = stringr::str_trim(barrier_raw)) %>%
    dplyr::filter(!is.na(barrier_category), barrier_category != "")

  race_totals <- long_df %>%
    dplyr::group_by(race_group) %>%
    dplyr::summarise(
      n_respondents = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  raw_counts <- long_df %>%
    dplyr::group_by(race_group, barrier_category) %>%
    dplyr::summarise(
      count = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  summary_df <- raw_counts %>%
    tidyr::complete(
      race_group,
      barrier_category,
      fill = list(count = 0)
    ) %>%
    dplyr::left_join(race_totals, by = "race_group") %>%
    dplyr::mutate(
      n_respondents = dplyr::coalesce(n_respondents, 0L),
      pct = dplyr::if_else(n_respondents > 0, count / n_respondents, 0),
      label = dplyr::if_else(
        count > 0,
        paste0(scales::percent(pct, accuracy = 0.1), "\n(n=", count, ")"),
        ""
      ),
      race_facet_label = paste0(as.character(race_group), " (n=", n_respondents, ")")
    )

  facet_levels <- summary_df %>%
    dplyr::distinct(race_group, race_facet_label) %>%
    dplyr::arrange(race_group) %>%
    dplyr::pull(race_facet_label)

  summary_df <- summary_df %>%
    dplyr::mutate(race_facet_label = factor(race_facet_label, levels = facet_levels))

  category_order <- summary_df %>%
    dplyr::group_by(barrier_category) %>%
    dplyr::summarise(
      total_count = sum(count),
      mean_pct = mean(pct),
      .groups = "drop"
    ) %>%
    dplyr::filter(total_count > 0) %>%
    dplyr::arrange(dplyr::desc(mean_pct)) %>%
    dplyr::pull(barrier_category)

  summary_df <- summary_df %>%
    dplyr::filter(barrier_category %in% category_order) %>%
    dplyr::mutate(barrier_category = factor(barrier_category, levels = category_order))

  n_valid <- dplyr::n_distinct(long_df$respondent_id)

  p <- ggplot(
    summary_df,
    aes(x = barrier_category, y = pct, fill = race_group)
  ) +
    geom_col(
      position = position_dodge(width = 0.8, preserve = "single"),
      width = 0.72,
      show.legend = FALSE
    ) +
    geom_text(
      aes(label = label),
      position = position_dodge(width = 0.8, preserve = "single"),
      vjust = -0.25,
      lineheight = 0.95,
      size = 2.4
    ) +
    facet_wrap(~ race_facet_label, ncol = 2, scales = "free_y") +
    scale_x_discrete(labels = scales::label_wrap(24)) +
    scale_fill_viridis(discrete = TRUE, option = "D", begin = 0.15, end = 0.85) +
    scale_y_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.25))
    ) +
    labs(
      title = paste0("Reported Barriers by Race Group (", version_title, ")"),
      subtitle = paste0(
        "Respondents with race and barrier data: N = ",
        n_valid,
        " (bars show % of respondents within each race group; categories not mutually exclusive)"
      ),
      x = NULL,
      y = "Percent of Respondents in Race Group"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", margin = margin(b = 4)),
      plot.subtitle = element_text(color = "grey35", margin = margin(b = 12)),
      strip.text = element_text(face = "bold"),
      panel.border = element_rect(color = "grey80", fill = NA),
      axis.text.x = element_text(angle = 90, hjust = 1, color = "black", size = 9.5),
      axis.text.y = element_text(color = "black"),
      axis.title.y = element_text(margin = margin(r = 10)),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank()
    )

  ggsave(
    filename = paste0("./doc/", file_stem, ".png"),
    plot = p,
    width = 16,
    height = 11,
    dpi = 300,
    bg = "white"
  )

  write_csv(summary_df, paste0("./doc/", file_stem, ".csv"))

  return(list(summary = summary_df, plot = p))
}

# 3. Generate both graphs ------
res_v1 <- make_barrier_race_graph(
  data = d_race,
  barrier_col = q6_difficulties2,
  version_title = "Barriers: Original",
  file_stem = "mwis_graph_mvar_race_barrier_v1_pct"
)

res_v2 <- make_barrier_race_graph(
  data = d_race,
  barrier_col = q6_barriers,
  version_title = "Barriers: Including Write-Ins",
  file_stem = "mwis_graph_mvar_race_barrier_v2_pct"
)

print(res_v1$plot)
print(res_v2$plot)