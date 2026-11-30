# -*- coding: utf-8-unix -*-
library(here)
library(tidyverse)
library(sf)
source(here::here("scripts", "basemap", "functions_map.R"), encoding = "utf-8")


# Data --------------------------------------------------------------------

scenario0 <- "2045_ve0"
scenario1 <- "2045_suunnitelma"

results0 <- readr::read_rds(here::here("results", sprintf("zones_%s.rds", scenario0))) %>%
  dplyr::select(zone, workforce_accessibility) %>%
  dplyr::rename(workforce_accessibility0 = workforce_accessibility)

results1 <- readr::read_rds(here::here("results", sprintf("zones_%s.rds", scenario1))) %>%
  sf::st_drop_geometry() %>%
  dplyr::select(zone, workforce_accessibility) %>%
  dplyr::rename(workforce_accessibility1 = workforce_accessibility)

results <- results0 %>%
  dplyr::left_join(results1, by = "zone") %>%
  dplyr::mutate(diff_workforce_accessibility = workforce_accessibility1 - workforce_accessibility0,
                diff_rel_workforce_accessibility = diff_workforce_accessibility / workforce_accessibility0)


# Plot --------------------------------------------------------------------

breaks <- seq(from = 0, to = 0.40, by = 0.08)
colors <- c("#ffffff", "#3E8606")
limits <- c(0, 0.40)

ggplot() +
  geom_sf(mapping = aes(fill = diff_rel_workforce_accessibility),
          data = results, color = NA) +
  scale_fill_gradientn(
    name = "%",
    breaks = breaks,
    labels = scales::label_percent(accuracy = 1, suffix = ""),
    limits = limits,
    colors = colors,
    oob = scales::squish
  ) +
  geom_basemap(scenario_ids = c(scenario0, scenario1)) +
  coord_sf_mal() +
  annotate_map(
    title = "Suhteellinen muutos työvoimasaavutettavuudessa",
    subtitle = sprintf("%d %s \U2192 %d %s",
                       scenarios$year[scenarios$scenario == scenario0],
                       scenarios$name[scenarios$scenario == scenario0],
                       scenarios$year[scenarios$scenario == scenario1],
                       scenarios$name[scenarios$scenario == scenario1])
  ) +
  theme_mal_map()

ggsave_map(here::here("figures", sprintf("map_diff_rel_workforce-accessibility_%s-%s.png", scenario0, scenario1)))
