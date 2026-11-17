# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: graph race options
# -----------------

library(tidyverse)
library(scales)
library(viridis)


#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean_final.csv")%>%
   glimpse()

# race summary ----
# Reshape the 4 race columns into long format and calculate counts + percentages
race_summary <- d1 %>%
  select(
    `1. Minority Priority (OMB 00-02)`   = q_demographic_race1_minority,
    `2. Indigenous First + OMB 00-02`    = q_demographic_race2_indig,
    `3. Co-Equal Multirace (OMB 2024)`   = q_demographic_race3_equal,
    `4. Hispanic Priority (Benchmark)`   = q_demographic_race4_hispanic 
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Scheme",
    values_to = "Category"
  ) %>%
  dplyr::count(Scheme, Category, name = "n") %>%
  group_by(Scheme) %>%
  mutate(
    pct = round(100 * n / sum(n), 1),
    label_text = paste0(n, " (", pct, "%)")
  ) %>%
  ungroup()

# race comparison table --------
comparison_table <- race_summary %>%
  select(Category, Scheme, label_text) %>%
  pivot_wider(
    names_from = Scheme,
    values_from = label_text,
    values_fill = "0 (0.0%)"
  ) %>%
  arrange(desc(parse_number(`1. Minority Priority (OMB 00-02)`)))

print(comparison_table, n = Inf)


# 2. Side-by-Side Grouped Bar Chart (viridis)
# A dodged horizontal bar chart makes it easy to see how specific categories (like Hispanic or Latinx, White, and Multiracial) shift across the four classification rules:


# Order categories by total frequency so largest groups appear at the top
category_order <- race_summary %>%
  dplyr::group_by(Category) %>%
  dplyr::summarise(total_n = sum(n), .groups = "drop") %>%
  dplyr::arrange(total_n) %>%
  dplyr::pull(Category)%>%
  glimpse()

race_plot_df <- race_summary %>%
  mutate(Category = factor(Category, levels = category_order))

# graph 1 -----------------
ggplot(race_plot_df, aes(x = Category, y = n, fill = Scheme)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.72) +
  geom_text(
    aes(label = n),
    position = position_dodge(width = 0.8),
    hjust = -0.15,
    size = 3.1
  ) +
  coord_flip() +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
  labs(
    title = "MPA Watch Race Distributions by Classification Method",
    subtitle = paste0("n = ", nrow(d1), " total respondents"),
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

ggsave("./doc/mwis_graph_race_comparison1.png", width = 12, height = 7, dpi = 300, bg = "white") 



# graph 2: Faceted Bar Chart ------------------------------
ggplot(race_plot_df, aes(x = Category, y = n, fill = Category)) +
  geom_col(show.legend = FALSE, width = 0.72) +
  geom_text(
    aes(label = label_text),
    hjust = -0.1,
    size = 3.2
  ) +
  coord_flip() +
  facet_wrap(~ Scheme, ncol = 2, scales = "free_y") +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(
    title = "MPA Watch Race Distributions by Classification Method",
    subtitle = paste0("n = ", nrow(d1), " respondents"),
    x = NULL,
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    strip.text = element_text(face = "bold", size = 11),
    plot.title = element_text(face = "bold")
  )
ggsave("./doc/mpa_graph_race_comparison2.png", width = 12, height = 7, dpi = 300, bg = "white") 


# graph 3: indigenous first only ------------------------------
race_indig_df <- race_summary %>%
  filter(Scheme == "2. Indigenous First + OMB 00-02") %>%
  mutate(
    Category = fct_reorder(Category, n) # Orders largest group at the top after coord_flip()
  )

ggplot(race_indig_df, aes(x = Category, y = n, fill = Category)) +
  geom_col(show.legend = FALSE, width = 0.68) +
  geom_text(
    aes(label = label_text),
    hjust = -0.1,
    size = 3.6
  ) +
  coord_flip() +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "MPA Watch Survey: Respondent Race",
    # subtitle = paste0("Indigenous First + OMB 00-02 classification (n = ", sum(race_indig_df$n), " respondents)"),
    x = NULL,
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("./doc/mwis_graph_race_indigenous_first.png", width = 10, height = 6, dpi = 300, bg = "white")






