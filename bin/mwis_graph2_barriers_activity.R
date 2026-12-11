# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: diverging heatmaps for multi-select survey variables
#       across grouping variables (barriers, purpose, MPA, frequency)

# Note: uses alone or in combination for barrier and activity both so respondents are counted for every valid response combination
# ----------------------------------------------------------

library(tidyverse)
library(scales)
library(colorspace)
# --------------------------

rm(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")
dir.create("./doc", showWarnings = FALSE, recursive = TRUE)

# 1. Load and prepare survey data -----------------------------------------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::mutate(
    respondent_id = dplyr::row_number(),
    race_collapsed = dplyr::case_when(
      q_demographic_race2_minority2 == "Choose not to answer" ~ "White",
      q_demographic_race2_minority2 == "Another race" ~ "White",
      TRUE ~ as.character(q_demographic_race2_minority2)
    ),
    all_respondents = "All Respondents"
  ) %>%
  dplyr::glimpse()

# 2a. Helper: explode a delimited column into one row per respondent x item
#     without tagging alone vs. in combination
explode_group_items <- function(df, col_name, sep = ",") {
  df %>%
    dplyr::mutate(
      .raw_items = dplyr::if_else(
        is.na(.data[[col_name]]),
        NA_character_,
        stringr::str_trim(as.character(.data[[col_name]]))
      )
    ) %>%
    dplyr::filter(!is.na(.raw_items), .raw_items != "") %>%
    tidyr::separate_longer_delim(.raw_items, delim = sep) %>%
    dplyr::mutate(.activity = stringr::str_trim(.raw_items)) %>%
    dplyr::filter(!is.na(.activity), .activity != "") %>%
    dplyr::distinct(respondent_id, .activity, .keep_all = TRUE) %>%
    dplyr::mutate(!!col_name := .activity) %>%
    dplyr::select(-.raw_items, -.activity)
}

# 2b. Helper: reshape multi-select column by group_var into distinct pairs --
prep_mvar_long <- function(df, mvar_col, group_var) {
  df %>%
    dplyr::filter(
      !is.na(.data[[group_var]]),
      stringr::str_trim(as.character(.data[[group_var]])) != "",
      !is.na(.data[[mvar_col]]),
      stringr::str_trim(as.character(.data[[mvar_col]])) != ""
    ) %>%
    dplyr::mutate(
      group_val = stringr::str_trim(as.character(.data[[group_var]])),
      mvar_raw = as.character(.data[[mvar_col]])
    ) %>%
    tidyr::separate_longer_delim(mvar_raw, delim = ";") %>%
    dplyr::mutate(mvar_category = stringr::str_trim(mvar_raw)) %>%
    dplyr::filter(!is.na(mvar_category), mvar_category != "") %>%
    dplyr::distinct(respondent_id, group_val, mvar_category)%>%
    dplyr::filter(mvar_category != "Other")
}

# Helper: two-proportion test comparing group_val vs. rest of valid sample
calc_cell_p_value <- function(x1, n1, x_total, n_total) {
  x2 <- x_total - x1
  n2 <- n_total - n1
  if (n1 <= 0 || n2 <= 0 || (x1 + x2) <= 0 || (x1 + x2) >= (n1 + n2)) {
    return(NA_real_)
  }
  suppressWarnings(stats::prop.test(x = c(x1, x2), n = c(n1, n2))$p.value)
}

# 3. Helper: summarize within-group pct, baseline pct, diff_pp, and p-val -
summarize_mvar_heatmap <- function(df_long, x_order_df = NULL, x_order = c("desc", "asc")) {
  x_order <- match.arg(x_order)
  total_n_valid <- dplyr::n_distinct(df_long$respondent_id)

  group_n <- df_long %>%
    dplyr::group_by(group_val) %>%
    dplyr::summarise(
      n_respondents = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  if (!is.null(x_order_df)) {
    group_n <- group_n %>%
      dplyr::left_join(x_order_df, by = c("group_val" = ".activity")) %>%
      dplyr::mutate(order_metric = dplyr::coalesce(activity_n, n_respondents))
  } else {
    group_n <- group_n %>%
      dplyr::mutate(order_metric = n_respondents)
  }

  if (x_order == "desc") {
    group_n <- group_n %>% dplyr::arrange(dplyr::desc(order_metric), group_val)
  } else {
    group_n <- group_n %>% dplyr::arrange(order_metric, group_val)
  }

  cat_baseline <- df_long %>%
    dplyr::group_by(mvar_category) %>%
    dplyr::summarise(
      total_count = dplyr::n_distinct(respondent_id),
      baseline_pct = total_count / total_n_valid,
      .groups = "drop"
    ) %>%
    dplyr::arrange(total_count, mvar_category)

  df_long %>%
    dplyr::group_by(group_val, mvar_category) %>%
    dplyr::summarise(
      count = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    ) %>%
    tidyr::complete(
      group_val = group_n$group_val,
      mvar_category = cat_baseline$mvar_category,
      fill = list(count = 0L)
    ) %>%
    dplyr::left_join(group_n, by = "group_val") %>%
    dplyr::left_join(cat_baseline, by = "mvar_category") %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      p_value = calc_cell_p_value(count, n_respondents, total_count, total_n_valid)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      pct = dplyr::if_else(n_respondents > 0, count / n_respondents, 0),
      diff_pp = (pct - baseline_pct) * 100,
      label = scales::percent(pct, accuracy = 1),
      group_val = factor(group_val, levels = unique(group_n$group_val)),
      mvar_category = factor(mvar_category, levels = unique(cat_baseline$mvar_category))
    )
}

# 4. Main wrapper: prepare, summarize, plot heatmap, save CSV & PNG ------
plot_mvar_heatmap <- function(
  df,
  mvar_col,
  group_var,
  title_text,
  item_noun = "selections",
  explode_group_items = FALSE,
  group_sep = ",",
  x_order = c("desc", "asc"),
  png_path = NULL,
  csv_path = NULL,
  width = 14,
  height = 8.5,
  text_size = 3,
  max_abs_pp = NULL,
  min_label_pp = 10,
  only_significant = FALSE,
  p_threshold = 0.05
) {
  x_order <- match.arg(x_order)

  x_order_df <- if (explode_group_items) {
    count_exploded_group_n(df, col_name = group_var, sep = group_sep)
  } else {
    NULL
  }

  df_prepared <- if (explode_group_items) {
    explode_group_items(df, col_name = group_var, sep = group_sep) %>%
      dplyr::filter(.data[[group_var]] != "Another Activity")
  } else {
    df
  }

  df_long <- prep_mvar_long(df_prepared, mvar_col = mvar_col, group_var = group_var)
  summary_df <- summarize_mvar_heatmap(df_long, x_order_df = x_order_df, x_order = x_order)

  n_valid <- dplyr::n_distinct(df_long$respondent_id)
  limit_val <- if (is.null(max_abs_pp)) {
    max(10, ceiling(max(abs(summary_df$diff_pp), na.rm = TRUE) / 5) * 5)
  } else {
    max_abs_pp
  }

  label_df <- summary_df %>%
    dplyr::filter(
      !is.na(diff_pp),
      abs(diff_pp) >= min_label_pp,
      if (only_significant) !is.na(p_value) & p_value < p_threshold else TRUE
    ) %>%
    dplyr::mutate(
      label_color = "black"
    )

  label_rule_note <- if (is.infinite(min_label_pp)) {
    "Labels hidden"
  } else if (only_significant) {
    paste0("Labels shown if |diff| >= ", min_label_pp, " pp and p < ", p_threshold)
  } else {
    paste0("Labels shown if |diff| >= ", min_label_pp, " pp")
  }

  p <- ggplot(
    summary_df,
    aes(x = group_val, y = mvar_category, fill = diff_pp)
  ) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(
      data = label_df,
      aes(
        label = label,
        color = I(label_color)
      ),
      size = text_size,
      fontface = "bold",
      lineheight = 0.95,
      show.legend = FALSE
    ) +
    colorspace::scale_fill_continuous_diverging(
      palette = "Blue-Red 3",
      mid = 0,
      limits = c(-limit_val, limit_val),
      oob = scales::squish,
      name = "Diff vs. Overall\nMean (pp)"
    ) +
    labs(
      title = title_text,
      subtitle = paste0(
        "Respondents: n = ", n_valid,
        " | ", label_rule_note,
        "\n(", item_noun, " not mutually exclusive)"
      ),
      x = NULL,
      y = NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      text = element_text(color = "black"),
      plot.title = element_text(face = "bold", color = "black", margin = margin(b = 4)),
      plot.subtitle = element_text(size = 11, color = "black", margin = margin(b = 12)),
      axis.text = element_text(color = "black"),
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 10, color = "black"),
      axis.text.y = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      legend.text = element_text(size = 11, color = "black"),
      legend.title = element_text(size = 12, face = "bold", color = "black"),
      panel.grid = element_blank()
    )

  print(p)

  if (!is.null(png_path)) {
    ggsave(png_path, plot = p, width = width, height = height, dpi = 300, bg = "white")
  }
  if (!is.null(csv_path)) {
    write_csv(summary_df, csv_path)
  }

  invisible(list(long = df_long, summary = summary_df, plot = p))
}

# Helper for single-group overall summary (no diverging comparison) --------
plot_mvar_overall <- function(
  df,
  mvar_col,
  title_text,
  item_noun = "selections",
  png_path = NULL,
  csv_path = NULL,
  width = 8,
  height = 7
) {
  df_long <- prep_mvar_long(df, mvar_col = mvar_col, group_var = "all_respondents")
  n_valid <- dplyr::n_distinct(df_long$respondent_id)

  overall_df <- df_long %>%
    dplyr::group_by(mvar_category) %>%
    dplyr::summarise(
      count = dplyr::n_distinct(respondent_id),
      pct = count / n_valid,
      .groups = "drop"
    ) %>%
    dplyr::arrange(count, mvar_category) %>%
    dplyr::mutate(
      mvar_category = factor(mvar_category, levels = unique(mvar_category)),
      label = paste0(count, " (", scales::percent(pct, accuracy = 1), ")")
    )

  p <- ggplot(overall_df, aes(x = pct, y = mvar_category)) +
    geom_col(fill = "#002F70", width = 0.65) +
    geom_text(aes(label = label), hjust = -0.08, size = 3.6, color = "black") +
    scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = expansion(mult = c(0, 0.25))
    ) +
    labs(
      title = title_text,
      subtitle = paste0(
        "Respondents: n = ", n_valid,
        "\n(", item_noun, " not mutually exclusive)"
      ),
      x = "% of Valid Respondents",
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      text = element_text(color = "black"),
      plot.title = element_text(face = "bold", color = "black", margin = margin(b = 4)),
      plot.subtitle = element_text(size = 10.5, color = "black", margin = margin(b = 12)),
      axis.text = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      legend.text = element_text(color = "black"),
      legend.title = element_text(color = "black"),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank()
    )

  print(p)

  if (!is.null(png_path)) {
    ggsave(png_path, plot = p, width = width, height = height, dpi = 300, bg = "white")
  }
  if (!is.null(csv_path)) {
    write_csv(overall_df, csv_path)
  }

  invisible(list(long = df_long, summary = overall_df, plot = p))
}

# Helper: count distinct respondents who did each exploded activity in df. drop Another activity -------
count_exploded_group_n <- function(df, col_name, sep = ",") {
  df %>%
    dplyr::mutate(
      .raw_items = dplyr::if_else(
        is.na(.data[[col_name]]),
        NA_character_,
        stringr::str_trim(as.character(.data[[col_name]]))
      )
    ) %>%
    dplyr::filter(!is.na(.raw_items), .raw_items != "") %>%
    tidyr::separate_longer_delim(.raw_items, delim = sep) %>%
    dplyr::mutate(.activity = stringr::str_trim(.raw_items)) %>%
    dplyr::filter(!is.na(.activity), .activity != "", .activity != "Another Activity") %>%
    dplyr::distinct(respondent_id, .activity) %>%
    dplyr::group_by(.activity) %>%
    dplyr::summarise(activity_n = dplyr::n_distinct(respondent_id), .groups = "drop")
}

# 5. Run combinations -----------------------------------------------------

# 1. q6_barriers by q4_purpose_most_important2 ----
# remove other values
d2 <- d1 %>%
  dplyr::filter(!is.na(q4_purpose_most_important2))%>%
  dplyr::filter(q6_barriers!="Other")

res_barriers_purpose <- plot_mvar_heatmap(
  df = d2,
  mvar_col = "q6_barriers",
  group_var = "q4_purpose_most_important2",
  title_text = "Barriers by Most Important Purpose",
  item_noun = "barriers",
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05,
  png_path = "./doc/mwis_graph2_barriers_purpose_most.png",
  csv_path = "./doc/tbl_mvar_barriers_purpose_most.csv"
)

# 2. q6_barriers by q3_purpose2 -----

# remove other values
d3 <- d1 %>%
  dplyr::filter(!is.na(q3_purpose2))%>%
  dplyr::filter(q6_barriers!="Other")

res_barriers_by_purpose_exploded <- plot_mvar_heatmap(
  df = d3,
  mvar_col = "q6_barriers",
  group_var = "q3_purpose2",
  title_text = "Barriers by Purpose",
  item_noun = "barriers",
  explode_group_items = TRUE,
  group_sep = ",",
  x_order = "desc",
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05,
  width = 16,
  height = 9.5,
  text_size = 3.0,
  png_path = "./doc/mwis_graph2_barriers_by_purpose.png",
  csv_path = "./doc/tbl2_barriers_by_purpose.csv"
)
