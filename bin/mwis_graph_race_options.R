# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch Survey

# Goal: Graph how the race/ethnicity classification schemes influence results
#        1. Minority Priority OMB 00-02 v2 (Indigenous Aware)
#        2. Minority Priority OMB 00-02 v1
#        3. Co-Equal Multirace (OMB 2024)
#        4. Hispanic Priority
#        5. Alone or in Combination (OMB 2024)

# ----------------------------------------------------------
# Load libraries -------------------------------------------
library(tidyverse)
library(scales)
library(viridis)

# --------------------------------------------------------------------------
# Configuration & Load Data ------------------------------------------------
rm(list = ls(all = TRUE))
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

# Input file & geography label
input_file   <- "./results/mwis_p2_clean_final.csv"
region_label <- "MPA Watch Survey"

# Column names in your MPA Watch dataset
id_col        <- "response_id"
col_minority2 <- "q_demographic_race2_minority2"
col_minority1 <- "q_demographic_race1_minority1"
col_equal     <- "q_demographic_race3_equal"
col_hispanic  <- "q_demographic_race4_hispanic"
col_raw_multi <- "q_demographic_race" # Comma-separated multi-select column for Method 5

d1 <- read_csv(input_file, guess_max = Inf) %>%
  distinct(.data[[id_col]], .keep_all = TRUE) %>%
  glimpse()

# Shared scheme factor levels (1 -> 4 and 1 -> 5)
levels_4 <- c(
  "1. Indigenous Aware + OMB 00-02",
  "2. Minority Priority (OMB 00-02)",
  "3. Co-Equal Multirace (OMB 2024)",
  "4. Hispanic Priority (Benchmark)"
)

levels_5 <- c(
  levels_4,
  "5. Alone or in Combination (Exploded)"
)

# Set locked 5-level Viridis colors across all graphs -----------
scheme_colors_5 <- setNames(
  viridis::viridis(5, option = "D", end = 0.92),
  levels_5
)

# Ensure output directory exists
# if (!dir.exists("./doc")) dir.create("./doc", recursive = TRUE)

# ----------------------------------------------------------
# 1. Reshape & Summarize the 4 Race Classification Schemes -
race_summary <- d1 %>%
  select(
    response_id = all_of(id_col),
    `1. Indigenous Aware + OMB 00-02`  = all_of(col_minority2),
    `2. Minority Priority (OMB 00-02)` = all_of(col_minority1),
    `3. Co-Equal Multirace (OMB 2024)` = all_of(col_equal),
    `4. Hispanic Priority (Benchmark)` = all_of(col_hispanic)
  ) %>%
  pivot_longer(
    cols = starts_with(c("1.", "2.", "3.", "4.")),
    names_to = "Scheme",
    values_to = "Category"
  ) %>%
  mutate(
    Scheme   = factor(Scheme, levels = levels_4),
    Category = if_else(is.na(Category) | Category == "", "Missing / Unknown", as.character(Category))
  ) %>%
  group_by(Scheme, Category) %>%
  dplyr::summarise(
    n       = n(),
    .groups = "drop"
  ) %>%
  group_by(Scheme) %>%
  mutate(
    pct_raw        = round(100 * n / sum(n), 1),
    label_text_raw = sprintf("%s (%.1f%%)", scales::comma(n), pct_raw)
  ) %>%
  ungroup()

# ----------------------------------------------------------
# 2. Print & Save Comparison Table (Counts & Sample %) -----
comparison_table_raw <- race_summary %>%
  select(Category, Scheme, label_text_raw) %>%
  pivot_wider(
    names_from = Scheme,
    values_from = label_text_raw,
    values_fill = "0 (0.0%)"
  ) %>%
  arrange(desc(parse_number(`1. Indigenous Aware + OMB 00-02`)))

message("=== MPA WATCH: RAW COUNTS & PERCENTAGES ===")
print(comparison_table_raw, n = Inf)

write_csv(comparison_table_raw, "./doc/mwis_race_comparison_table_raw.csv")

# Order categories by total frequency so largest groups appear at the top after coord_flip()
category_order <- race_summary %>%
  group_by(Category) %>%
  dplyr::summarise(total_n = sum(n), .groups = "drop") %>%
  arrange(total_n) %>%
  pull(Category)

race_plot_df <- race_summary %>%
  mutate(Category = factor(Category, levels = category_order))

# ----------------------------------------------------------
# 3. Graph 1: Side-by-Side Grouped Bar Chart (Raw Counts) --
# reverse = TRUE puts 1 (purple) on top and 4 (green) on bottom
p1 <- ggplot(race_plot_df, aes(x = Category, y = n, fill = Scheme, group = Scheme)) +
  geom_col(position = position_dodge2(preserve = "single", reverse = TRUE, width = 0.8), width = 0.72) +
  geom_text(
    aes(label = scales::comma(n)),
    position = position_dodge2(preserve = "single", reverse = TRUE, width = 0.8),
    hjust = -0.15,
    size = 3.1
  ) +
  coord_flip() +
  scale_fill_manual(values = scheme_colors_5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "MPA Watch Survey: Race Distributions by Classification Method",
    subtitle = paste0(region_label, " (n = ", scales::comma(nrow(d1)), " total respondents)"),
    x = NULL,
    y = "Number of Respondents",
    fill = "Classification Rule"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE))

p1
ggsave("./doc/mwis_graph_race_comparison1_raw.png", p1, width = 12, height = 7, dpi = 300, bg = "white")

# ----------------------------------------------------------
# 4. Graph 2: Faceted Bar Chart (Raw Counts & Percentages) -
p2 <- ggplot(race_plot_df, aes(x = Category, y = n, fill = Category)) +
  geom_col(show.legend = FALSE, width = 0.72) +
  geom_text(
    aes(label = label_text_raw),
    hjust = -0.1,
    size = 3.2
  ) +
  coord_flip() +
  facet_wrap(~ Scheme, ncol = 2, scales = "free_y") +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(
    title = "MPA Watch Survey:\nRace Distributions by Classification Method",
    subtitle = paste0(region_label, " (n = ", scales::comma(nrow(d1)), " respondents)"),
    x = NULL,
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold")
  )

p2
ggsave("./doc/mwis_graph_race_comparison2_raw.png", p2, width = 12, height = 7, dpi = 300, bg = "white")


# ----------------------------------------------------------
# 5. Graph 3: Indigenous Aware Only (Raw Counts) -----------
race_indig_df <- race_summary %>%
  filter(Scheme == "1. Indigenous Aware + OMB 00-02") %>%
  mutate(
    Category = fct_reorder(Category, n)
  )

p3 <- ggplot(race_indig_df, aes(x = Category, y = n, fill = Category)) +
  geom_col(show.legend = FALSE, width = 0.68) +
  geom_text(
    aes(label = label_text_raw),
    hjust = -0.1,
    size = 3.6
  ) +
  coord_flip() +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "MPA Watch Survey: Respondent Race",
    subtitle = paste0("1. Indigenous Aware + OMB 00-02 classification (n = ", scales::comma(sum(race_indig_df$n)), " respondents)"),
    x = NULL,
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold")
  )

p3
ggsave("./doc/mwis_graph_race_indigenous_aware_raw.png", p3, width = 10, height = 6, dpi = 300, bg = "white")

# ----------------------------------------------------------
# 6. Graph 4: Alone or in Combination (All 5 Methods - Raw Counts)
# ----------------------------------------------------------
n_total <- nrow(d1)

exclusive_counts <- d1 %>%
  select(
    `1. Indigenous Aware + OMB 00-02`  = all_of(col_minority2),
    `2. Minority Priority (OMB 00-02)` = all_of(col_minority1),
    `3. Co-Equal Multirace (OMB 2024)` = all_of(col_equal),
    `4. Hispanic Priority (Benchmark)` = all_of(col_hispanic)
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Scheme",
    values_to = "Category"
  ) %>%
  mutate(Category = if_else(is.na(Category) | Category == "", "Missing / Unknown", as.character(Category))) %>%
  dplyr::count(Scheme, Category, name = "n") %>%
  mutate(pct_respondents = round(100 * n / n_total, 1))

exploded_counts <- d1 %>%
  select(raw_race = all_of(col_raw_multi)) %>%
  mutate(raw_race = if_else(is.na(raw_race) | raw_race == "", "Missing / Unknown", as.character(raw_race))) %>%
  separate_longer_delim(raw_race, delim = ", ") %>%
  mutate(raw_race = str_trim(raw_race)) %>%
  dplyr::count(Category = raw_race, name = "n") %>%
  mutate(
    Scheme = "5. Alone or in Combination (Exploded)",
    pct_respondents = round(100 * n / n_total, 1)
  )

all_5_schemes <- bind_rows(exclusive_counts, exploded_counts) %>%
  mutate(
    label_text = sprintf("%s (%.1f%%)", scales::comma(n), pct_respondents),
    Scheme = factor(Scheme, levels = levels_5)
  )

comparison_table_5 <- all_5_schemes %>%
  select(Category, Scheme, label_text) %>%
  pivot_wider(
    names_from = Scheme,
    values_from = label_text,
    values_fill = "0 (0.0%)"
  ) %>%
  arrange(desc(parse_number(`1. Indigenous Aware + OMB 00-02`)))

message("=== MPA WATCH: ALL 5 METHODS (COUNTS & % OF RESPONDENTS) ===")
print(comparison_table_5, n = Inf)
write_csv(comparison_table_5, "./doc/mwis_race_comparison_table_5_options_raw.csv")

category_order_5 <- all_5_schemes %>%
  group_by(Category) %>%
  dplyr::summarise(max_n = max(n), .groups = "drop") %>%
  arrange(max_n) %>%
  pull(Category)

# reverse = TRUE puts 1 (purple) on top and 5 (bright green) on bottom
p5_count <- ggplot(
  all_5_schemes %>% mutate(Category = factor(Category, levels = category_order_5)),
  aes(x = Category, y = n, fill = Scheme, group = Scheme)
) +
  geom_col(position = position_dodge2(preserve = "single", reverse = TRUE, width = 0.82), width = 0.75) +
  geom_text(
    aes(label = scales::comma(n)),
    position = position_dodge2(preserve = "single", reverse = TRUE, width = 0.82),
    hjust = -0.15,
    size = 2.9
  ) +
  coord_flip() +
  scale_fill_manual(values = scheme_colors_5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "MPA Watch Survey: Race/Ethnicity Across 5 Classification Methods",
    subtitle = paste0(region_label, " (n = ", scales::comma(n_total), " respondents; Method 5 explodes multiracial responses; sums > 100%)"),
    x = NULL,
    y = "Number of Selections / Respondents",
    fill = "Classification Rule"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold")
  ) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE))

p5_count
ggsave("./doc/mwis_graph_race_comparison_5_options_count.png", p5_count, width = 13, height = 8, dpi = 300, bg = "white")