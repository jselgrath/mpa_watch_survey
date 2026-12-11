# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: diverging heatmaps for multi-select barriers across
#       exploded activities, faceted by mpa_b2 with sample sizes
# ----------------------------------------------------------

library(tidyverse)
library(scales)
library(colorspace)

rm(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")
dir.create("./doc", showWarnings = FALSE, recursive = TRUE)

# 1. Load data ------------------------------------------------------------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::mutate(
    respondent_id = dplyr::row_number()
  )

# 2. Explode comma-separated group column into one row per respondent x item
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
    dplyr::filter(!is.na(.activity), .activity != "", .activity != "Another Activity") %>%
    dplyr::distinct(respondent_id, .activity, .keep_all = TRUE) %>%
    dplyr::mutate(!!col_name := .activity) %>%
    dplyr::select(-.raw_items, -.activity)
}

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

# 3. Reshape multi-select mvar_col by group_var and facet_var -----------
prep_mvar_long <- function(df, mvar_col, group_var, facet_var = "mpa_b2") {
  df %>%
    dplyr::filter(
      !is.na(.data[[facet_var]]),
      stringr::str_trim(as.character(.data[[facet_var]])) != "",
      !is.na(.data[[group_var]]),
      stringr::str_trim(as.character(.data[[group_var]])) != "",
      !is.na(.data[[mvar_col]]),
      stringr::str_trim(as.character(.data[[mvar_col]])) != ""
    ) %>%
    dplyr::mutate(
      facet_val = stringr::str_trim(as.character(.data[[facet_var]])),
      group_val = stringr::str_trim(as.character(.data[[group_var]])),
      mvar_raw = as.character(.data[[mvar_col]])
    ) %>%
    tidyr::separate_longer_delim(mvar_raw, delim = ";") %>%
    dplyr::mutate(mvar_category = stringr::str_trim(mvar_raw)) %>%
    dplyr::filter(!is.na(mvar_category), mvar_category != "") %>%
    dplyr::distinct(respondent_id, facet_val, group_val, mvar_category)
}

calc_cell_p_value <- function(x1, n1, x_total, n_total) {
  x2 <- x_total - x1
  n2 <- n_total - n1
  if (n1 <= 0 || n2 <= 0 || (x1 + x2) <= 0 || (x1 + x2) >= (n1 + n2)) {
    return(NA_real_)
  }
  suppressWarnings(stats::prop.test(x = c(x1, x2), n = c(n1, n2))$p.value)
}

# 4. Summarize within each facet_val --------------------------------------
summarize_mvar_faceted <- function(df_long, x_order_df = NULL, x_order = c("desc", "asc")) {
  x_order <- match.arg(x_order)

  facet_totals <- df_long %>%
    dplyr::group_by(facet_val) %>%
    dplyr::summarise(
      total_n_valid = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  group_n <- df_long %>%
    dplyr::group_by(facet_val, group_val) %>%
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

  x_levels_df <- group_n %>%
    dplyr::group_by(group_val) %>%
    dplyr::summarise(total_metric = sum(order_metric, na.rm = TRUE), .groups = "drop")

  x_levels <- if (x_order == "desc") {
    x_levels_df %>%
      dplyr::arrange(dplyr::desc(total_metric), group_val) %>%
      dplyr::pull(group_val) %>%
      unique()
  } else {
    x_levels_df %>%
      dplyr::arrange(total_metric, group_val) %>%
      dplyr::pull(group_val) %>%
      unique()
  }

  cat_baseline <- df_long %>%
    dplyr::group_by(facet_val, mvar_category) %>%
    dplyr::summarise(
      total_count = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  y_levels <- cat_baseline %>%
    dplyr::group_by(mvar_category) %>%
    dplyr::summarise(overall_cat_count = sum(total_count, na.rm = TRUE), .groups = "drop") %>%
    dplyr::arrange(overall_cat_count, mvar_category) %>%
    dplyr::pull(mvar_category) %>%
    unique()

  df_long %>%
    dplyr::group_by(facet_val, group_val, mvar_category) %>%
    dplyr::summarise(
      count = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    ) %>%
    tidyr::complete(
      facet_val = unique(df_long$facet_val),
      group_val = x_levels,
      mvar_category = y_levels,
      fill = list(count = 0L)
    ) %>%
    dplyr::left_join(group_n, by = c("facet_val", "group_val")) %>%
    dplyr::mutate(n_respondents = dplyr::coalesce(n_respondents, 0L)) %>%
    dplyr::left_join(cat_baseline, by = c("facet_val", "mvar_category")) %>%
    dplyr::mutate(total_count = dplyr::coalesce(total_count, 0L)) %>%
    dplyr::left_join(facet_totals, by = "facet_val") %>%
    dplyr::mutate(
      total_n_valid = dplyr::coalesce(total_n_valid, 0L),
      baseline_pct = dplyr::if_else(total_n_valid > 0, total_count / total_n_valid, 0)
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      p_value = calc_cell_p_value(count, n_respondents, total_count, total_n_valid)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      pct = dplyr::if_else(n_respondents > 0, count / n_respondents, 0),
      diff_pp = (pct - baseline_pct) * 100,
      label = scales::percent(pct, accuracy = 1),
      group_val = factor(group_val, levels = x_levels),
      mvar_category = factor(mvar_category, levels = y_levels)
    )
}

# 5. Plot faceted diverging heatmap ---------------------------------------
plot_mvar_faceted_heatmap <- function(
  df,
  mvar_col = "q6_barriers",
  group_var = "q3_purpose2",
  facet_var = "mpa_b2",
  facet_ncol = NULL,
  title_text = "Barriers by Purpose Across MPA Status",
  item_noun = "barriers",
  explode_group_items = TRUE,
  group_sep = ",",
  x_order = c("desc", "asc"),
  png_path = NULL,
  csv_path = NULL,
  width = 20,
  height = 11,
  text_size = 2.8,
  max_abs_pp = NULL,
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05
) {
  x_order <- match.arg(x_order)

  x_order_df <- if (explode_group_items) {
    count_exploded_group_n(df, col_name = group_var, sep = group_sep)
  } else {
    NULL
  }

  df_prepared <- if (explode_group_items) {
    explode_group_items(df, col_name = group_var, sep = group_sep)
  } else {
    df
  }

  df_long <- prep_mvar_long(
    df_prepared,
    mvar_col = mvar_col,
    group_var = group_var,
    facet_var = facet_var
  )
  summary_df <- summarize_mvar_faceted(df_long, x_order_df = x_order_df, x_order = x_order)

  # Distinct respondent n per mpa_b2 facet group
  facet_n_df <- df_long %>%
    dplyr::group_by(facet_val) %>%
    dplyr::summarise(n_facet = dplyr::n_distinct(respondent_id), .groups = "drop")

  facet_n_summary <- paste(
    paste0(facet_n_df$facet_val, ": n = ", scales::comma(facet_n_df$n_facet)),
    collapse = ", "
  )
  full_title <- paste0(title_text, " (", facet_n_summary, ")")

  strip_lookup <- stats::setNames(
    paste0(facet_n_df$facet_val, " (n = ", scales::comma(facet_n_df$n_facet), ")"),
    facet_n_df$facet_val
  )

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
    )

  label_rule_note <- if (is.infinite(min_label_pp)) {
    "Labels hidden"
  } else if (only_significant) {
    paste0("Labels shown if |diff| >= ", min_label_pp, " pp and p < ", p_threshold)
  } else {
    paste0("Labels shown if |diff| >= ", min_label_pp, " pp")
  }

  p <- ggplot(summary_df, aes(x = group_val, y = mvar_category, fill = diff_pp)) +
    geom_tile(color = "white", linewidth = 0.6) +
    geom_text(
      data = label_df,
      aes(label = label),
      color = "black",
      size = text_size,
      fontface = "bold",
      show.legend = FALSE
    ) +
    colorspace::scale_fill_continuous_diverging(
      palette = "Blue-Red 3",
      mid = 0,
      limits = c(-limit_val, limit_val),
      oob = scales::squish,
      name = "Diff vs. Overall\nMean (pp)"
    ) +
    facet_wrap(
      ~ facet_val,
      ncol = facet_ncol,
      labeller = ggplot2::as_labeller(strip_lookup)
    ) +
    labs(
      title = full_title,
      subtitle = paste0(
        "Total respondents: n = ", scales::comma(n_valid),
        " | ", label_rule_note,
        "\n(", item_noun, " not mutually exclusive)"
      ),
      x = NULL,
      y = NULL
    ) +
    theme_minimal(base_size = 13) +
    theme(
      text = element_text(color = "black"),
      plot.title = element_text(face = "bold", color = "black", margin = margin(b = 4)),
      plot.subtitle = element_text(size = 10.5, color = "black", margin = margin(b = 12)),
      axis.text = element_text(color = "black"),
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 9.5, color = "black"),
      axis.text.y = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      legend.text = element_text(size = 10.5, color = "black"),
      legend.title = element_text(size = 11.5, face = "bold", color = "black"),
      strip.text = element_text(face = "bold", color = "black"),
      panel.border = element_rect(color = "grey80", fill = NA),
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

# 6. Run faceted heatmap --------------------------------------------------
d_mpa <- d1 %>%
  dplyr::filter(!is.na(q3_purpose2), !is.na(mpa_b), q6_barriers != "Other")

res_mpa_b <- plot_mvar_faceted_heatmap(
  df = d_mpa,
  mvar_col = "q6_barriers",
  group_var = "q3_purpose2",
  facet_var = "mpa_b2",
  title_text = "Barriers by Purpose Across MPA Status",
  item_noun = "barriers",
  explode_group_items = TRUE,
  group_sep = ",",
  x_order = "desc",
  min_label_pp = 10,
  only_significant = TRUE,
  p_threshold = 0.05,
  width = 20,
  height = 11,
  text_size = 2.8,
  png_path = "./doc/mwis_graph2_barriers_purpose_mpa_b.png",
  csv_path = "./doc/tbl2_barriers_purpose_mpa_b.csv"
)