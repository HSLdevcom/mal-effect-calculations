# -*- coding: utf-8-unix -*-
library(here)
library(tidyverse)
library(sf)
source(here::here("scripts", "basemap", "functions_map.R"), encoding = "utf-8")


# Data --------------------------------------------------------------------

scenario0 <- "2023"
scenario1 <- "2045_ve0"

results0 <- readr::read_rds(here::here("results", sprintf("zones_%s.rds", scenario0))) %>%
  dplyr::select(zone, mode_share_sustainable) %>%
  dplyr::rename(mode_share_sustainable0 = mode_share_sustainable)

results1 <- readr::read_rds(here::here("results", sprintf("zones_%s.rds", scenario1))) %>%
  sf::st_drop_geometry() %>%
  dplyr::select(zone, mode_share_sustainable) %>%
  dplyr::rename(mode_share_sustainable1 = mode_share_sustainable)

results <- results0 %>%
  dplyr::left_join(results1, by = "zone") %>%
  dplyr::mutate(diff_mode_share_sustainable = mode_share_sustainable1 - mode_share_sustainable0)


# Plot --------------------------------------------------------------------

# Linear scale for the 2023 to 2045 baseline comparison.
# Shares are fractions: 0.25 is a change of 25 percentage points.
# ColourBrewer RdYlBu (9): decreases are red, increases are blue.
colors <- c("#D73027", "#F46D43", "#FDAE61", "#FEE090", "#FFFFBF",
            "#E0F3F8", "#ABD9E9", "#74ADD1", "#4575B4")
limits <- c(-0.25, 0.25)
breaks <- seq(from = -0.25, to = 0.25, by = 0.05)


label_percent_signed <- function(x) {
  y <- scales::label_percent(accuracy = 0.1, suffix = "", decimal.mark = ",")(x)
  without_sign <- !grepl("-", y)
  y[without_sign] <- paste0("+", y[without_sign])
  return(y)
}

ggplot() +
  geom_sf(mapping = aes(fill = diff_mode_share_sustainable),
          data = results, color = NA) +
  scale_fill_gradientn(
    name = "%-yks.",
    breaks = breaks,
    labels = label_percent_signed,
    limits = limits,
    colors = colors,
    oob = scales::squish
  ) +
  geom_basemap(scenario_ids = c(scenario0, scenario1)) +
  coord_sf_mal() +
  annotate_map(
    title = "Muutos kestävillä kulkutavoilla tehtyjen kiertomatkojen osuuksissa\nalueelta alkavista kiertomatkoista",
    subtitle = sprintf("%d %s \U2192 %d %s",
                       scenarios$year[scenarios$scenario == scenario0],
                       scenarios$name[scenarios$scenario == scenario0],
                       scenarios$year[scenarios$scenario == scenario1],
                       scenarios$name[scenarios$scenario == scenario1])
  ) +
  theme_mal_map()

ggsave_map(here::here("figures", sprintf("map_diff_mode-share_sustainable_%s-%s.png", scenario0, scenario1)))
