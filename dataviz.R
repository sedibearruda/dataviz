setwd("C:/R/")

library(tidyverse)
library(dplyr)
library(ggplot2)

co2 <- read.csv("owid-co2-data.csv")

pays <- co2 %>% filter(nchar(iso_code) == 3)
annee <- max(pays$year[!is.na(pays$co2)])

top10 <- function(df, variable, panneau) {
  df %>%
    filter(!is.na(.data[[variable]])) %>%
    slice_max(.data[[variable]], n = 10) %>%
    transmute(country, valeur = .data[[variable]], panneau = panneau,
              cle = paste(country, panneau, sep = "___"))
}

graphique <- function(df, titre, sous_titre, echelles = "free") {
  df$panneau <- factor(df$panneau, levels = unique(df$panneau))
  ggplot(df, aes(valeur, reorder(cle, valeur), fill = country %in% c("China", "United States"))) +
    geom_col() +
    facet_wrap(~panneau, scales = echelles) +
    scale_y_discrete(labels = function(x) sub("___.*", "", x)) +
    scale_fill_manual(values = c("grey65", "#c0392b"), guide = "none") +
    labs(title = titre, subtitle = sous_titre, x = NULL, y = NULL,
         caption = "Source : Our World in Data. CO2 fossile et industriel, hors usage des sols.") +
    theme_minimal(base_size = 12)
}

actuel <- pays %>% filter(year == annee)

d1 <- bind_rows(
  top10(actuel, "co2", "Total (millions de tonnes)"),
  top10(filter(actuel, population >= 1e6), "co2_per_capita", "Par habitant (tonnes)")
)

g1 <- graphique(d1, paste("Qui émet le plus de CO2 en", annee, "?"),
                "Total ou par habitant (pays d'au moins 1 million d'habitants)")


print(g1)
ggsave("graphique1_indicateurs.png", g1, width = 11, height = 6, dpi = 150, bg = "white")
