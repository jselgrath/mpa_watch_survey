# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# goal: graph awareness of location being within a MPA (% y-axis, overall + faceted)

# ---------------------------------------------------------
library(tidyverse)
library(scales)
library(viridis)
library(ggplot2)
library(ggtext)

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::glimpse()

unique(d1$q8_mpa_location)

d2 <- d1 %>%
  dplyr::filter(!is.na(mpa_b2), stringr::str_trim(as.character(mpa_b2)) != "") %>%
  dplyr::mutate(
    mpa_b2 = factor(
      stringr::str_trim(as.character(mpa_b2)),
      levels = c("MPA", "Non-MPA")
    ),
    q8_mpa_location2 = dplyr::case_when(
      q8_mpa_location == "Yes, I am at an MPA"    ~ "At MPA",
      q8_mpa_location == "I am not sure"          ~ "Not sure",
      q8_mpa_location == "No, I am not at an MPA" ~ "Not at MPA",
      TRUE                                        ~ NA_character_
    ),
    q8_mpa_location2 = factor(
      q8_mpa_location2,
      levels = c("At MPA", "Not sure", "Not at MPA")
    )
  ) %>%
  dplyr::filter(!is.na(q8_mpa_location2))

table(d2$mpa_b2, d2$q8_mpa_location2, useNA = "always")

total_valid <- d2 %>%
  dplyr::distinct(dplyr::across(dplyr::any_of(c("response_id", "respondent_id")))) %>%
  nrow()
if (total_valid == 0) total_valid <- nrow(d2)

caption_text <- "Question Text: *Based on your knowledge, do you know whether or not you are at an MPA?*"

# 1. Unfaceted graph (% of total valid respondents) -----------------------
overall_df <- d2 %>%
  dplyr::count(q8_mpa_location2, name = "count") %>%
  tidyr::complete(
    q8_mpa_location2 = levels(d2$q8_mpa_location2),
    fill = list(count = 0L)
  ) %>%
  dplyr::mutate(
    pct = if (total_valid > 0) count / total_valid else rep(0, dplyr::n()),
    label = paste0(scales::comma(count))
  )

p_overall <- ggplot(overall_df, aes(x = q8_mpa_location2, y = pct, fill = q8_mpa_location2)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = label),
    vjust = -0.3,
    size = 4.2,
    lineheight = 0.9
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
  labs(
    title = "Awareness of MPA Designation",
    subtitle = paste0("Total Respondents: n = ", scales::comma(total_valid)),
    caption = caption_text,
    x = "Designation of Location",
    y = "% of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = ggtext::element_markdown(color = "grey35", margin = margin(b = 12), hjust = 0.5),
    plot.caption = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
    axis.text = element_text(color = "black", size = 12),
    axis.title.x = element_text(size = 14, margin = margin(t = 10)),
    axis.title.y = element_text(size = 14, margin = margin(r = 10)),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(p_overall)
ggsave("./doc/mwis_graph_q8_mpa_location.png", plot = p_overall, width = 11, height = 5.5, dpi = 300, bg = "white")

# 2. Faceted graph by mpa_b2 (% within each panel) ----------------------
facet_df <- d2 %>%
  dplyr::count(mpa_b2, q8_mpa_location2, name = "count") %>%
  tidyr::complete(
    mpa_b2 = levels(d2$mpa_b2),
    q8_mpa_location2 = levels(d2$q8_mpa_location2),
    fill = list(count = 0L)
  ) %>%
  dplyr::group_by(mpa_b2) %>%
  dplyr::mutate(
    facet_total = sum(count),
    pct = dplyr::if_else(facet_total > 0, count / facet_total, 0),
    label = paste0(scales::comma(count))
  ) %>%
  dplyr::ungroup()

facet_n_df <- facet_df %>%
  dplyr::distinct(mpa_b2, facet_total)

strip_labels <- stats::setNames(
  paste0(as.character(facet_n_df$mpa_b2), " (n = ", scales::comma(facet_n_df$facet_total), ")"),
  as.character(facet_n_df$mpa_b2)
)

p_facet <- ggplot(facet_df, aes(x = q8_mpa_location2, y = pct, fill = q8_mpa_location2)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = label),
    vjust = -0.3,
    size = 4.2,
    lineheight = 0.9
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
    title = "Awareness of Current Location Being in a MPA",
    subtitle = paste0("Total Respondents: n = ", scales::comma(total_valid)),
    caption = caption_text,
    x = "Designation of Location",
    y = "% of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, margin = margin(b = 4)),
    plot.subtitle = ggtext::element_markdown(color = "grey35", margin = margin(b = 12), hjust = 0.5),
    plot.caption = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
    strip.text = element_text(face = "bold", size = 12, color = "black"),
    panel.border = element_rect(color = "grey80", fill = NA),
    axis.text = element_text(color = "black", size = 12),
    axis.title.x = element_text(size = 14, margin = margin(t = 10)),
    axis.title.y = element_text(size = 14, margin = margin(r = 10)),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

print(p_facet)
ggsave("./doc/mwis_graph_q8_mpa_location_mpa_b2.png", plot = p_facet, width = 12, height = 6, dpi = 300, bg = "white")