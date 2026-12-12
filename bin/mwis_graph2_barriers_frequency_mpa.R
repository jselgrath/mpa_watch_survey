# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey
#
# Goal: diverging heatmaps of coastal visitation frequency (q5_frequency)
#       by access limitations (q6_difficulties2) - overall & faceted by mpa_b2
# ----------------------------------------------------------

library(tidyverse)
library(scales)
library(colorspace)

rm(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# 1. Load and prepare survey data -----------------------------------------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::mutate(
    respondent_id = dplyr::row_number())%>%
  dplyr::filter(!is.na(q5_frequency), !is.na(q6_difficulties2)) %>%
  dplyr::glimpse()

# Order from least frequent (left) to most frequent (right)
freq_order_asc <- c(
  "Less than once a year (i.e., rarely or never)",
  "Once a year",
  "Once every couple months",
  "Several times per month",
  "Several times per week or more",
  "Decline to respond"
)

# 2. Reshape multi-select mvar_col by group_var (and optional facet_var) -
prep_mvar_long <- function(df, mvar_col, group_var, facet_var = NULL) {
  has_facet <- !is.null(facet_var)

  out <- df %>%
    dplyr::filter(
      !is.na(.data[[group_var]]),
      stringr::str_trim(as.character(.data[[group_var]])) != "",
      !is.na(.data[[mvar_col]]),
      stringr::str_trim(as.character(.data[[mvar_col]])) != ""
    )

  if (has_facet) {
    out <- out %>%
      dplyr::filter(
        !is.na(.data[[facet_var]]),
        stringr::str_trim(as.character(.data[[facet_var]])) != ""
      ) %>%
      dplyr::mutate(facet_val = stringr::str_trim(as.character(.data[[facet_var]])))
  } else {
    out <- out %>%
      dplyr::mutate(facet_val = "__all__")
  }

  out %>%
    dplyr::mutate(
      group_val = stringr::str_trim(as.character(.data[[group_var]])),
      mvar_raw = as.character(.data[[mvar_col]])
    ) %>%
    tidyr::separate_longer_delim(mvar_raw, delim = ";") %>%
    dplyr::mutate(mvar_category = stringr::str_trim(mvar_raw)) %>%
    dplyr::filter(!is.na(mvar_category), mvar_category != "") %>%
    dplyr::distinct(respondent_id, facet_val, group_val, mvar_category) %>%
    dplyr::filter(mvar_category != "Other")
}

# Two-proportion test comparing group_val vs. rest of valid sample
calc_cell_p_value <- function(x1, n1, x_total, n_total) {
  x2 <- x_total - x1
  n2 <- n_total - n1
  if (n1 <= 0 || n2 <= 0 || (x1 + x2) <= 0 || (x1 + x2) >= (n1 + n2)) {
    return(NA_real_)
  }
  suppressWarnings(stats::prop.test(x = c(x1, x2), n = c(n1, n2))$p.value)
}

# 3. Summarize within each facet_val --------------------------------------
summarize_mvar_heatmap <- function(df_long, x_levels = NULL, x_order = c("desc", "asc")) {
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
      order_metric = dplyr::n_distinct(respondent_id),
      .groups = "drop"
    )

  present_levels <- unique(group_n$group_val)
  if (!is.null(x_levels)) {
    ordered_x <- c(
      intersect(x_levels, present_levels),
      setdiff(present_levels, x_levels)
    )
  } else {
    x_rank_df <- group_n %>%
      dplyr::group_by(group_val) %>%
      dplyr::summarise(total_metric = sum(order_metric, na.rm = TRUE), .groups = "drop")
    if (x_order == "desc") {
      ordered_x <- x_rank_df %>%
        dplyr::arrange(dplyr::desc(total_metric), group_val) %>%
        dplyr::pull(group_val) %>%
        unique()
    } else {
      ordered_x <- x_rank_df %>%
        dplyr::arrange(total_metric, group_val) %>%
        dplyr::pull(group_val) %>%
        unique()
    }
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
      group_val = ordered_x,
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
      diff_round = ifelse(round(diff_pp, 0) == 0, 0, round(diff_pp, 0)),
      label = sprintf("%+.0f%%", diff_round),
      group_val = factor(group_val, levels = ordered_x),
      mvar_category = factor(mvar_category, levels = y_levels)
    )
}

# 4. Main wrapper: supports optional facet_var ---------------------------
plot_mvar_heatmap <- function(
  df,
  mvar_col,
  group_var,
  title_text,
  facet_var = NULL,
  facet_ncol = NULL,
  item_noun = "access limitations",
  x_levels = NULL,
  x_order = c("desc", "asc"),
  png_path = NULL,
  csv_path = NULL,
  width = 14,
  height = 8.5,
  text_size = 3,
  max_abs_pp = NULL,
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05
) {
  x_order <- match.arg(x_order)

  df_long <- prep_mvar_long(
    df,
    mvar_col = mvar_col,
    group_var = group_var,
    facet_var = facet_var
  )
  summary_df <- summarize_mvar_heatmap(df_long, x_levels = x_levels, x_order = x_order)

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
    dplyr::mutate(label_color = "black")

  label_rule_note <- if (is.infinite(min_label_pp)) {
    "Labels hidden"
  } else if (only_significant) {
    paste0("Labels show diff vs. baseline if |diff| >= ", min_label_pp, " pp and p < ", p_threshold)
  } else {
    paste0("Labels show diff vs. baseline if |diff| >= ", min_label_pp, " pp")
  }

  facet_n_df <- df_long %>%
    dplyr::group_by(facet_val) %>%
    dplyr::summarise(n_facet = dplyr::n_distinct(respondent_id), .groups = "drop")

  strip_lookup <- stats::setNames(
    paste0(facet_n_df$facet_val, " (n = ", scales::comma(facet_n_df$n_facet), ")"),
    facet_n_df$facet_val
  )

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
        "Respondents: n = ", scales::comma(n_valid),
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
      strip.text = element_text(face = "bold", color = "black"),
      panel.border = element_rect(color = "grey80", fill = NA),
      panel.grid = element_blank()
    )

  if (!is.null(facet_var)) {
    p <- p + ggplot2::facet_wrap(~ facet_val, ncol = facet_ncol, labeller = ggplot2::as_labeller(strip_lookup))
  }

  print(p)

  if (!is.null(png_path)) {
    ggsave(png_path, plot = p, width = width, height = height, dpi = 300, bg = "white")
  }
  if (!is.null(csv_path)) {
    write_csv(summary_df, csv_path)
  }

  invisible(list(long = df_long, summary = summary_df, plot = p))
}

# 5. Run overall and mpa_b2-faceted heatmaps ----------------------------
# 1) Unfaceted heatmap
res_freq_difficulties <- plot_mvar_heatmap(
  df = d1,
  mvar_col = "q6_difficulties2",
  group_var = "q5_frequency",
  title_text = "Barriers by Coastal Visitation",
  item_noun = "barriers",
  x_levels = freq_order_asc,
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05,
  png_path = "./doc/mwis_graph2_difficulties_frequency.png",
  csv_path = "./doc/tbl2_difficulties_frequency.csv"
)

# 2) Faceted by mpa_b2
d_freq_mpa <- d1 %>%
  dplyr::filter(!is.na(mpa_b2))

res_freq_difficulties_mpa_b2 <- plot_mvar_heatmap(
  df = d_freq_mpa,
  mvar_col = "q6_difficulties2",
  group_var = "q5_frequency",
  facet_var = "mpa_b2",
  title_text = "Barriers by MPA Visitation",
  item_noun = "barriers",
  x_levels = freq_order_asc,
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05,
  width = 20,
  height = 10,
  text_size = 2.8,
  png_path = "./doc/mwis_graph2_difficulties_frequency_mpa.png",
  csv_path = "./doc/tbl2_difficulties_frequency_mpa.csv"
)

# 2) Faceted by mpa_b2, no decline barrier question
d_freq_mpa2 <- d1 %>%
  dplyr::filter(!is.na(mpa_b2))%>%
  dplyr::filter(q5_frequency!="Decline to respond")

res_freq_difficulties_mpa_b2b <- plot_mvar_heatmap(
  df = d_freq_mpa2,
  mvar_col = "q6_difficulties2",
  group_var = "q5_frequency",
  facet_var = "mpa_b2",
  title_text = "Barriers by MPA Visitation",
  item_noun = "barriers",
  x_levels = freq_order_asc,
  min_label_pp = 5,
  only_significant = TRUE,
  p_threshold = 0.05,
  width = 20,
  height = 10,
  text_size = 2.8,
  png_path = "./doc/mwis_graph2_difficulties_frequency_mpa2.png",
  csv_path = "./doc/tbl2_difficulties_frequency_mpa2.csv"
)
