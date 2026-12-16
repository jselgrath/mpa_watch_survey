# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: mpa awareness

# Question: Prior to this survey, were you aware that California has Marine Protected Areas?

# ------------------

library(tidyverse)
library(scales)
library(viridis)
library(ggplot2)

#----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")
dir.create("./doc", showWarnings = FALSE, recursive = TRUE)

caption_text <- "Question Text: *Prior to this survey, were you aware that California has Marine Protected Areas?*"

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  glimpse()

unique(d1$q7_mpa_awareness)
unique(d1$mpa_b2)

table(d1$q7_mpa_awareness, useNA = "always")

# 2. Filter valid responses -----------------------------
d2 <- d1 %>%
  dplyr::filter(
    !is.na(q7_mpa_awareness),
    stringr::str_trim(as.character(q7_mpa_awareness)) != "",
    q7_mpa_awareness != "Decline to respond"
  )

total_valid <- nrow(d2)

# Summarize and plot (% y-axis) --------------------------
p_q7_overall <- d2 %>%
  dplyr::count(q7_mpa_awareness, name = "count") %>%
  dplyr::mutate(
    pct = if (total_valid > 0) count / total_valid else rep(0, dplyr::n()),
    label = paste0(scales::comma(count), "\n(", scales::percent(pct, accuracy = 0.1), ")")
  ) %>%
  ggplot(aes(x = q7_mpa_awareness, y = pct)) +
  geom_col(fill = "#1b7837", width = 0.55) +
  geom_text(
    aes(label = label),
    vjust = -0.3,
    size = 4,
    lineheight = 0.9,
    color = "black"
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.18))
  ) +
  labs(
    title = "Awareness of Marine Protected Areas (MPAs)",
    subtitle = paste0("Respondents: n = ", scales::comma(total_valid)),
    x = "Aware of MPAs",
    y = "% of Respondents",
    caption = caption_text
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey35", hjust = 0.5, margin = margin(b = 12)),
    axis.text = element_text(color = "black", size = 11),
    axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
    plot.caption = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(p_q7_overall)
ggsave("./doc/mwis_graph_q7_mpa_awareness.png", plot = p_q7_overall, width = 11, height = 5.5, dpi = 300, bg = "white")

# faceted by MPA --------------
# Faceted version by mpa_b2 ----------------------------------------------
d2_mpa <- d2 %>%
  dplyr::filter(!is.na(mpa_b2), stringr::str_trim(as.character(mpa_b2)) != "") %>%
  dplyr::mutate(
    mpa_b2 = factor(
      stringr::str_trim(as.character(mpa_b2)),
      levels = c("MPA Site", "Non-MPA Site")
    )
  )

q7_levels <- unique(as.character(d2_mpa$q7_mpa_awareness))

q7_facet <- d2_mpa %>%
  dplyr::count(mpa_b2, q7_mpa_awareness, name = "count") %>%
  tidyr::complete(
    mpa_b2 = levels(d2_mpa$mpa_b2),
    q7_mpa_awareness = q7_levels,
    fill = list(count = 0L)
  ) %>%
  dplyr::group_by(mpa_b2) %>%
  dplyr::mutate(
    facet_total = sum(count),
    pct = dplyr::case_when(
      facet_total > 0 ~ count / facet_total,
      TRUE ~ 0
    ),
    label = paste0(scales::comma(count))
  ) %>%
  dplyr::ungroup()

facet_n_df <- q7_facet %>%
  dplyr::distinct(mpa_b2, facet_total)

strip_labels <- stats::setNames(
  paste0(as.character(facet_n_df$mpa_b2)),
  as.character(facet_n_df$mpa_b2)
)

p_q7_facet <- ggplot(q7_facet, aes(x = q7_mpa_awareness, y = pct, fill = q7_mpa_awareness)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = label),
    vjust = -0.3,
    size = 3.8,
    lineheight = 0.9,
    color = "black"
  ) +
  scale_fill_viridis_d(
    option = "viridis",
    begin = 0.2,
    end = 0.85,
    direction = 1
  ) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.18))
  ) +
  facet_wrap(~ mpa_b2, labeller = ggplot2::as_labeller(strip_labels)) +
  labs(
    title = "Awareness of Marine Protected Areas (MPAs)",
    subtitle = paste0("Respondents: n = ", scales::comma(sum(facet_n_df$facet_total))),
    x = "Aware of MPAs",
    y = "% of Respondents",
    caption = caption_text
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = element_text(color = "grey35", hjust = 0.5, margin = margin(b = 12)),
    strip.text = element_text(face = "bold", size = 12, color = "black"),
    panel.border = element_rect(color = "grey80", fill = NA),
    axis.text = element_text(color = "black", size = 11),
    axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
    plot.caption = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(p_q7_facet)
ggsave("./doc/mwis_graph_q7_mpa_awareness2.png", plot = p_q7_facet, width = 12, height = 6, dpi = 300, bg = "white")