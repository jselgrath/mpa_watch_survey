# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: Graph activities (with write-ins vs. cleaned menu-only without write-ins)
# -------------------------------------------------------------------------

library(tidyverse)
library(viridis)
library(scales)

# -------------------------------------------------------------------------
# Setup & Load Data
# -------------------------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  glimpse()

unique(d1$q3_purpose)
unique(d1$q3_purpose2) # cleaned, with write-ins
unique(d1$q4_purpose_most_important2)
unique(d1$q3_purpose3) # cleaned, no write-ins
unique(d1$q4_purpose_most_important3)

# -------------------------------------------------------------------------
# Helper Function: Summarize & Plot Activity Column
# -------------------------------------------------------------------------
plot_mpa_activities <- function(df, col_name, title_prefix, subtitle_text, out_file,
                                x_text_size = 9, y_text_size = 11, axis_title_size = 12) {
  
  # 1. Reshape to long format: one row per respondent per activity
  activities_long <- df %>%
    filter(!is.na(.data[[col_name]]), .data[[col_name]] != "") %>%
    dplyr::select(response_id, m3_program, activity_raw = all_of(col_name)) %>%
    separate_longer_delim(activity_raw, delim = ",") %>%
    mutate(activity = str_trim(activity_raw)) %>%
    filter(activity != "")
  
  # Verification printout
  cat(paste0("\n=== BREAKDOWN: ", col_name, " ===\n"))
  activities_long %>%
    dplyr::count(activity, sort = TRUE) %>%
    print(n = 25)
  
  # 2. Total unique respondents answering this question
  n_respondents <- df %>%
    filter(!is.na(.data[[col_name]]), .data[[col_name]] != "") %>%
    pull(response_id) %>%
    n_distinct()
  
  # 3. Summarize counts and percentages
  summary_df <- activities_long %>%
    dplyr::count(activity, name = "Count") %>%
    mutate(
      pct = Count / n_respondents,
      label = paste0(comma(Count), "\n(", percent(pct, accuracy = 0.1), ")"),
      activity = fct_reorder(activity, Count, .desc = TRUE)
    )
  
  # 4. Build ggplot
  plt <- ggplot(summary_df, aes(x = activity, y = Count, fill = Count)) +
    geom_bar(stat = "identity", width = 0.65) +
    geom_text(
      aes(label = label),
      vjust = -0.25,
      size = 2.8,
      lineheight = 0.85,
      color = "grey20"
    ) +
    scale_y_continuous(
      expand = expansion(mult = c(0, 0.18)),
      labels = comma
    ) +
    scale_fill_viridis_c(option = "mako", begin = 0.35, end = 0.85, direction = 1) +
    coord_cartesian(clip = "off") +
    labs(
      title = paste0(title_prefix, " (n = ", comma(n_respondents), ")"),
      subtitle = subtitle_text,
      x = "Activity",
      y = "No. Respondents"
    ) +
    theme_minimal() +
    theme(
      legend.position = "none",
      plot.title = element_text(size = 12, face = "bold", margin = margin(b = 4)),
      plot.subtitle = element_text(size = 9, color = "grey40", margin = margin(b = 14)),
      axis.text.x = element_text(
        size = x_text_size,
        face = "bold",
        color = "black",
        angle = 90,
        hjust = 1,
        vjust = 0.5
      ),
      axis.text.y = element_text(size = y_text_size, color = "grey30"),
      axis.title.x = element_text(size = axis_title_size, face = "bold", margin = margin(t = 10)),
      axis.title.y = element_text(size = axis_title_size, face = "bold", color = "grey30", margin = margin(r = 8)),
      axis.ticks.y = element_line(color = "grey80"),
      axis.ticks.x = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(15, 15, 10, 15)
    )
  
  print(plt)
  ggsave(filename = out_file, plot = plt, width = 11, height = 5.5, dpi = 300)
  
  invisible(list(summary = summary_df, plot = plt))
}

# =========================================================================
# PART 1: ALL ACTIVITIES ENGAGED IN — WITH WRITE-INS (q3_purpose2)
# =========================================================================
res_q3_with_writeins <- plot_mpa_activities(
  df            = d1,
  col_name      = "q3_purpose2",
  title_prefix  = "Purpose of this Ocean Visit",
  subtitle_text = "Including write in responses",
  out_file      = "./doc/mwis_graph_q3_activities_writein.png"
)

# =========================================================================
# PART 2: MOST IMPORTANT ACTIVITY — WITH WRITE-INS (q4_purpose_most_important2)
# =========================================================================
res_q4_with_writeins <- plot_mpa_activities(
  df            = d1,
  col_name      = "q4_purpose_most_important2",
  title_prefix  = "Most Important Activity of this Ocean Visit",
  subtitle_text = "Including write in responses",
  out_file      = "./doc/mwis_graph_q4_activities_most_writein.png"
)

# =========================================================================
# PART 3: ALL ACTIVITIES ENGAGED IN — NO WRITE-INS (q3_purpose3)
# =========================================================================
res_q3_no_writeins <- plot_mpa_activities(
  df            = d1,
  col_name      = "q3_purpose3",
  title_prefix  = "Purpose of Ocean Visit",
  subtitle_text = "", #Not including write in responses
  out_file      = "./doc/mwis_graph_q3_activities.png"
)

# =========================================================================
# PART 4: MOST IMPORTANT ACTIVITY — NO WRITE-INS (q4_purpose_most_important3)
# =========================================================================
res_q4_no_writeins <- plot_mpa_activities(
  df            = d1,
  col_name      = "q4_purpose_most_important3",
  title_prefix  = "Most Important Activity of this Ocean Visit",
  subtitle_text = "", #Not including write in responses
  out_file      = "./doc/mwis_graph_q4_activities_most.png"
)