# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: graph respondent age
# ------------------

library(tidyverse)
library(viridis)
library(scales)

#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")


# survey data ------
d1<-read_csv("./results/mwis_p2_clean_final.csv")%>%
  glimpse()

# 3. Summarize counts per decade
decade_counts <- d1 %>%
  dplyr::count(birth_decade, name = "n")

age_counts <- d1 %>%
  dplyr::count(age_group, name = "n")%>%
  filter(!is.na(age_group)) %>%
  mutate(
    age_group = factor(
      age_group,
      levels = c("18-24", "25-34", "35-44", "45-54", "55-64", "65+")    )  )

# -------------------------------------------
# graphs -----
# -------------------------------------------

# by decade ------
ggplot(decade_counts, aes(x = birth_decade, y = n, fill = birth_decade)) +
  geom_col(show.legend = FALSE, width = 0.75) +
  geom_text(aes(label = n), vjust = -0.4, size = 3.8) +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "MPA Watch Intercept Survey: Respondent Birth Decades",
    subtitle = paste0("n = ", sum(decade_counts$n), " valid responses (67 non-responses/errors excluded)"),
    x = "Birth Decade",
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("./doc/mwis_graph_age_decade.png",  width = 11,  height = 5.5,  dpi = 300)



# by age group ------
ggplot(age_counts, aes(x = age_group, y = n, fill = age_group)) +
  geom_col(show.legend = FALSE, width = 0.75) +
  geom_text(aes(label = n), vjust = -0.4, size = 3.8) +
  scale_fill_viridis(discrete = TRUE, option = "D") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(
    title = "MPA Watch Intercept Survey: Respondent Age Groups",
    subtitle = paste0("n = ", sum(age_counts$n), " valid responses (67 non-responses/errors excluded)"),
    x = "Age Group",
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

ggsave("./doc/mwis_graph_age_group.png",  width = 11,  height = 5.5,  dpi = 300)
