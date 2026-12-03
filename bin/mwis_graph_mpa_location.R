library(tidyverse)
library(scales)
library(viridis)
library(ggplot2)
library(ggtext)

# ----------------------------------------------------------
remove(list = ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

dir.create("./doc", showWarnings = FALSE, recursive = TRUE)

# survey data ------
d1 <- read_csv("./results/mwis_p2_clean_final.csv", show_col_types = FALSE) %>%
  dplyr::glimpse()

unique(d1$q8_mpa_location)

d2 <- d1 %>%
  dplyr::mutate(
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
  )

table(d2$q8_mpa_location2, useNA = "always") # 1 NA

# graph ---------------------
# Total valid responses (excluding NA)
total_valid <- d2 %>%
  dplyr::filter(!is.na(q8_mpa_location2)) %>%
  nrow()

subtitle_text <- paste0("Total Respondents: n = ", total_valid)
caption_text <- "Question Text: *Based on your knowledge, do you know whether or not you are at an MPA?*"

d2 %>%
  dplyr::filter(!is.na(q8_mpa_location2)) %>%
  dplyr::count(q8_mpa_location2, name = "count") %>%
  dplyr::mutate(
    pct = count / total_valid,
    label = paste0(count, "\n(", scales::percent(pct, accuracy = 0.1), ")")
  ) %>%
  ggplot(aes(x = q8_mpa_location2, y = count, fill = q8_mpa_location2)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(
    aes(label = label),
    vjust = -0.3,
    size = 4.2,
    lineheight = 0.9
  ) +
  scale_fill_viridis_d(
    option = "viridis",
    begin = 0.2,   # avoids extreme dark purple for better contrast
    end = 0.85,    # avoids ultra-pale yellow on white backgrounds
    direction = 1  # use -1 to reverse the gradient
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Awareness of Current Location Being within an MPA",
    subtitle = subtitle_text,
    caption = caption_text,
    x = "Awareness Location is at a MPA",
    y = "No. Respondents"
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

ggsave("./doc/mwis_graph_mpa_location_q8.png", width = 11, height = 5.5, dpi = 300, bg = "white")