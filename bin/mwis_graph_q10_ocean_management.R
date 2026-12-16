# Jennifer Selgrath
# California Marine Sanctuary Foundation
# MPA Watch: Intercept Survey

# Goal: q10 - ocean management: How important is it to have ocean and/or coastal zones be managed to support conservation for ocean health? 
# ------------------

library(tidyverse)
library(plyr)
library(dplyr)
library(likert)
library(scales)


#----------------------------------------------------------
remove(list=ls())
setwd("C:/Users/jennifer.selgrath/Documents/r_projects/mwis")

caption_text <- "Question Text: *How important is it to have ocean and/or coastal zones be managed to*<br>*support conservation for ocean health?*"

# survey data ------
d1<-read_csv("./results/mwis_p2_clean_final.csv")%>%
   mutate(q10_ocean_management=if_else(q10_ocean_management=="Very Important","Very important",q10_ocean_management))%>%
  filter(!is.na(q10_ocean_management)) %>%
   glimpse()

unique(d1$q10_ocean_management)

# 1. Calculate proportions and create diverging x values (pct2)
d2 <- d1 %>%
  filter(!is.na(q10_ocean_management)) %>%
  dplyr::count(q10_ocean_management) %>%
  dplyr::rename(value = q10_ocean_management) %>%
  mutate(
    pct = n / sum(n),
    pct2 = case_when(
      value == "Very unimportant" ~ -pct,
      value == "Unimportant"      ~ -pct,
      value == "Neutral"          ~ 0,
      value == "Very important"   ~ pct,
      value == "Important"        ~ pct
      
    ),
    opinion2 = "Importance of ocean management"
  ) %>%
  glimpse()



# Set factor levels for stacking order
d2$value <- factor(
  d2$value,
  levels = c(
    "Very unimportant",
    "Unimportant",
    "Neutral",
    "Very important",
    "Important"
    
  )
)

# 2. Diverging Bar Graph
ggplot(d2, aes(y = opinion2, x = pct2, fill = value)) +
  geom_col(width = 0.5) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.8) +
  scale_fill_manual(
    values = c(
      "Very unimportant" = "#5F1415",
      "Unimportant"      = "#DA8A8B",
      "Neutral"          = "grey60",
      "Important"        = "#879FDB",
      "Very important"   = "#002F70"
    ),
    breaks = c(
      "Very unimportant",
      "Unimportant",
      "Neutral",
      "Important",
      "Very important"
    ),
    name = ""
  ) +
  scale_x_continuous(
    limits = c(-1, 1),
    labels = function(x) percent(abs(x))
  ) +
  labs(
    title = "Importance of Ocean Management",
    x = "% of Respondents",
    y = "",
    caption  = caption_text
  ) +
  theme_bw(base_size = 20) +
  theme(
    plot.title = element_text(face = "bold", margin = margin(b = 10)),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "bottom",
    plot.caption       = ggtext::element_markdown(color = "grey35", size = 14, margin = margin(t = 10), hjust = 0),
    panel.grid.minor = element_blank()
  )


ggsave("./doc/mwis_graph_q10_ocean_management.png",  width = 9.5,  height = 4.5,  dpi = 300)
