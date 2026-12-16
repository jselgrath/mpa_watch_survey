# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: MPA info sources (q9_info_sources and q9_information_source2)
# -------------------------------------------------------------------------

library(tidyverse)
library(scales)
library(viridis)
library(ggplot2)
library(ggtext)

# -------------------------------------------------------------------------
# Setup & Load Data
# -------------------------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

caption_text <- "Question Text: *Please share how you came to know whether or not you are at an MPA?*"

d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  glimpse()

# Quick check of unique values & delimiters
unique(d1$q9_info_sources)
unique(d1$q9_information_source2)

# -------------------------------------------------------------------------
# Helper Function: Summarize & Plot MPA Info Sources
# -------------------------------------------------------------------------
plot_info_sources <- function(df, col_name, out_file,
                              title_text = "Sources of Information Regarding Marine Protected Areas",
                              delim_pattern = regex("[;,]\\s*"),
                              caption = caption_text) {
  
  # Total respondents answering this column
  total_respondents <- df %>%
    filter(!is.na(.data[[col_name]]), str_trim(as.character(.data[[col_name]])) != "") %>%
    nrow()
  
  # 1. Unnest multi-select items, trim whitespace, and tally counts
  info_summary <- df %>%
    filter(!is.na(.data[[col_name]]), str_trim(as.character(.data[[col_name]])) != "") %>%
    select(source = all_of(col_name)) %>%
    separate_longer_delim(source, delim = delim_pattern) %>%
    mutate(source = str_trim(source)) %>%
    filter(source != "") %>%
    dplyr::count(source, name = "count", sort = TRUE) %>%
    mutate(
      pct   = count / total_respondents,
      label = paste0(comma(count), " (", percent(pct, accuracy = 0.1), ")")
    )
  
  # Verification printout
  cat(paste0("\n=== INFO SOURCES BREAKDOWN: ", col_name, " (n = ", total_respondents, ") ===\n"))
  print(info_summary, n = Inf)
  
  # 2. Horizontal bar chart with Viridis palette
  subtitle_text <- paste0(
    "Total respondents: n = ", comma(total_respondents),
    " (multiple responses allowed)<br>"
  )
  
  plt <- ggplot(info_summary, aes(x = count, y = fct_reorder(source, count), fill = count)) +
    geom_col(width = 0.7, show.legend = FALSE) +
    geom_text(
      aes(label = label),
      hjust = -0.1,
      size = 4,
      color = "black"
    ) +
    scale_fill_viridis(
      option = "viridis",
      begin = 0.25,
      end = 0.85,
      direction = 1
    ) +
    scale_x_continuous(
      expand = expansion(mult = c(0, 0.18)),
      labels = comma
    ) +
    labs(
      title    = title_text,
      subtitle = subtitle_text,
      x        = "Number of Respondents",
      y        = NULL,
      caption  = caption
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title         = element_text(face = "bold", margin = margin(b = 4)),
      plot.subtitle      = element_markdown(color = "grey35", margin = margin(b = 12)),
      axis.text          = element_text(color = "black", size = 11),
      axis.title.x       = element_text(margin = margin(t = 10)),
      plot.caption       = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_blank()
    )
  
  print(plt)
  ggsave(filename = out_file, plot = plt, width = 11, height = 5.5, dpi = 300, bg = "white")
  
  invisible(list(summary = info_summary, plot = plt))
}

# =========================================================================
# PART 1: q9_information_source2 - original question
# =========================================================================
res_q9_2 <- plot_info_sources(
  df            = d1,
  col_name      = "q9_information_source2",
  delim_pattern = regex("[;,]\\s*"), # Handles semicolon or comma separation; swap to regex(";\\s*") if labels contain commas
  out_file      = "./doc/mwis_graph_q9_info_source.png")
  
# =========================================================================
# PART 2: q9_info_sources - with write ins
# =========================================================================
res_q9_1 <- plot_info_sources(
  df            = d1,
  col_name      = "q9_info_sources",
  delim_pattern = regex(";\\s*"),
  out_file      = "./doc/mwis_graph_q9_info_source2.png"
)