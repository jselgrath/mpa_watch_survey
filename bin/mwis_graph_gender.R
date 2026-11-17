# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: graph respondent gender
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

# graph ----------
# 2. Summarize counts and plot with viridis
d1 %>%
  dplyr::count(q13_gender2) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ggplot(aes(x = q13_gender2, y = n, fill = q13_gender2)) +
  geom_col(show.legend = FALSE, width = 0.62) +
  geom_text(aes(label = paste0(n, " (", pct, "%)")), vjust = -0.4, size = 3.8) +
  scale_x_discrete(labels = scales::label_wrap(22)) +
  scale_fill_viridis(discrete = TRUE, option = "D", end = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "MPA Watch Intercept Survey: Respondent Gender",
    subtitle = paste0("n = ", nrow(d1), " respondents"),
    x = NULL,
    y = "Number of Respondents"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )


ggsave("./doc/mwis_graph_gender.png",  width = 11,  height = 5.5,  dpi = 300)

