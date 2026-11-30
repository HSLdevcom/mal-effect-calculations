# -*- coding: utf-8-unix -*-
library(here)
library(tidyverse)
library(sf)

source(here::here("scripts", "figures", "validate_scenarios.R"), encoding = "utf-8")
source(here::here("scripts", "utils.R"), encoding = "utf-8")
source(here::here("scripts", "basemap", "functions_map.R"), encoding = "utf-8")
source(here::here("scripts", "figures", "transfers_helpers.R"), encoding = "utf-8")

# Data --------------------------------------------------------------------

main_scenarios <- scenarios %>%
  dplyr::filter(!sensitivity)
scenario_names <- scenarios$scenario
transfer_modes <- c("transit_work", "transit_leisure")

# Use the same municipal groups as the other impact assessment figures.
zone_polygons <- readr::read_rds(
  here::here("results", "zones_2045_ve0.rds")
) %>%
  dplyr::mutate(zone = as.character(zone)) %>%
  dplyr::select(zone, area, geometry)

if (anyDuplicated(zone_polygons$zone) || anyNA(zone_polygons$area)) {
  rlang::abort("The baseline zones must have unique IDs and municipal groups.")
}
regional_zone_ids <- zone_polygons$zone

read_mode_transfers <- function(scenario, mode) {
  period <- "aht"
  transfer_matrix_name <- paste0("transit_", mode, "_avg_boardings")
  scenario_attributes <- set_scenario(scenario)
  matrices_directory <- file.path(
    config::get("helmet_data"),
    scenario_attributes[["results"]],
    "Matrices"
  )
  boardings <- read_helmet_omx(
    file.path(matrices_directory, paste0("time_", period, ".omx")),
    matrix_name = transfer_matrix_name
  ) %>%
    dplyr::select(
      origin, destination,
      average_boardings = dplyr::all_of(transfer_matrix_name)
    )
  demand <- read_helmet_omx(
    file.path(matrices_directory, paste0("demand_", period, ".omx")),
    matrix_name = mode
  ) %>%
    dplyr::select(origin, destination, transit_demand = dplyr::all_of(mode))

  od_transfers <- demand %>%
    dplyr::left_join(boardings, by = c("origin", "destination"))

  if (anyNA(od_transfers$transit_demand) ||
      any(!is.finite(od_transfers$transit_demand)) ||
      any(od_transfers$transit_demand < 0)) {
    rlang::abort(sprintf("Invalid %s demand in scenario %s (%s).", mode, scenario, period))
  }

  positive_demand <- od_transfers$transit_demand > 0
  single_precision_tolerance <- 2^-22
  invalid_average_boardings <-
    is.na(od_transfers$average_boardings) |
    !is.finite(od_transfers$average_boardings) |
    (
      od_transfers$average_boardings < 1 - single_precision_tolerance &
        !(od_transfers$average_boardings == 0 &
            od_transfers$origin == od_transfers$destination)
    )
  if (any(invalid_average_boardings[positive_demand])) {
    problematic_pair <- which(positive_demand & invalid_average_boardings)[1]
    rlang::abort(
      sprintf(
        paste(
          "Invalid average boardings for transit demand in scenario %s:",
          "value %s for origin %s and destination %s (%s, %s)."
        ),
        scenario,
        od_transfers$average_boardings[problematic_pair],
        od_transfers$origin[problematic_pair],
        od_transfers$destination[problematic_pair],
        mode, period
      )
    )
  }

  # Use morning peak hour demand directly, without expansion factors.
  origin_totals <- summarise_transfer_origins(
    od_transfers, regional_zone_ids
  )

  if (any(!is.finite(origin_totals$transfer_events))) {
    rlang::abort(sprintf("Invalid transfer totals in scenario %s.", scenario))
  }

  origin_totals
}

transfers_by_scenario <- purrr::map_dfr(scenario_names, function(scenario) {
  message(sprintf("Read transfer matrices: %s", scenario))
  purrr::map_dfr(transfer_modes, function(mode) {
    read_mode_transfers(scenario, mode)
  }) %>%
    summarise_transfer_modes() %>%
    dplyr::mutate(scenario = scenario)
})

transfers_by_scenario <- transfers_by_scenario %>%
  dplyr::mutate(origin = as.character(origin))
readr::write_rds(
  transfers_by_scenario, here::here("results", "transfers_origins_all.rds")
)

missing_zone_origins <- setdiff(
  zone_polygons$zone,
  unique(transfers_by_scenario$origin)
)
if (length(missing_zone_origins) > 0) {
  rlang::abort(
    sprintf(
      "Transit OD matrix origins are missing for geometry zones: %s.",
      paste(head(missing_zone_origins, 10), collapse = ", ")
    )
  )
}

scenario_labels <- stats::setNames(
  sprintf("%i %s", main_scenarios$year, main_scenarios$name),
  main_scenarios$scenario
)
scenario_order <- main_scenarios$scenario
scenario_label_levels <- unname(scenario_labels[scenario_order])

zone_results <- zone_polygons %>%
  dplyr::left_join(
    transfers_by_scenario %>%
      dplyr::filter(scenario %in% scenario_order) %>%
      dplyr::mutate(
        scenario_label = factor(
          scenario_labels[scenario],
          levels = scenario_label_levels
        )
      ),
    by = c("zone" = "origin")
  )

if (anyNA(zone_results$transfer_events) ||
    anyNA(zone_results$transit_demand)) {
  rlang::abort("Transit demand or transfer totals are missing for one or more zones.")
}

scenario_totals <- transfers_by_scenario %>%
  dplyr::group_by(scenario) %>%
  dplyr::summarise(
    transit_demand = sum(transit_demand),
    transfer_events = sum(transfer_events),
    .groups = "drop"
  )

# Graph -------------------------------------------------------------------

transfer_figures_directory <- here::here("figures", "transfers")
if (!dir.exists(transfer_figures_directory) &&
    !dir.create(transfer_figures_directory, recursive = TRUE)) {
  rlang::abort(sprintf("Could not create output directory %s.", transfer_figures_directory))
}

graph_data <- scenario_totals %>%
  tidyr::pivot_longer(
    cols = c(transit_demand, transfer_events),
    names_to = "measure",
    values_to = "amount"
  )

# As in sensitivity.R, include the main result in the sensitivity range.
graph_limits <- graph_data %>%
  dplyr::left_join(
    scenarios %>% dplyr::select(scenario, root, present),
    by = "scenario"
  ) %>%
  dplyr::filter(!present) %>%
  dplyr::group_by(root, measure) %>%
  dplyr::summarise(
    amount_lower = min(amount),
    amount_upper = max(amount),
    .groups = "drop"
  )

graph_data <- graph_data %>%
  dplyr::filter(scenario %in% scenario_order) %>%
  dplyr::left_join(graph_limits, by = c("scenario" = "root", "measure")) %>%
  dplyr::mutate(
    scenario_label = factor(scenario_labels[scenario], levels = scenario_label_levels),
    measure = factor(
      measure,
      levels = c("transit_demand", "transfer_events"),
      labels = c("Joukkoliikennematkat", "Vaihtojen määrä")
    )
  )

ggplot(graph_data, aes(x = measure, y = amount, fill = scenario_label)) +
  geom_col(position = position_dodge2()) +
  geom_errorbar(
    mapping = aes(ymin = amount_lower, ymax = amount_upper),
    position = position_dodge2(width = 0.9, padding = 0.66),
    color = "#333333",
    linewidth = 0.35,
    na.rm = TRUE
  ) +
  geom_text(
    aes(
      y = amount / 2,
      label = scales::label_number(
        scale = 1e-3,
        accuracy = 1,
        decimal.mark = ","
      )(amount),
      color = scenario_label
    ),
    position = position_dodge2(width = 0.9),
    size = points2mm(8)
  ) +
  scale_y_continuous(
    labels = scales::label_number(
      scale = 1e-3,
      accuracy = 1,
      decimal.mark = ","
    ),
    expand = expansion(mult = c(0.025, 0.1))
  ) +
  scale_fill_manual(
    name = NULL,
    values = mal_greens_fill
  ) +
  scale_color_manual(
    guide = "none",
    values = mal_color
  ) +
  scale_x_discrete(
    labels = scales::label_wrap(5)
  ) +
  labs(
    title = "Joukkoliikennematkat ja vaihtojen määrä",
    subtitle = "Aamuhuipputunti; work- ja leisure-matkat",
    x = NULL,
    y = "1000 matkaa / vaihtoa / aht"
  ) +
  theme_mal_graph()

ggsave_graph(
  file.path(transfer_figures_directory, "graph_transfers_2045.png")
)

# Municipal groups: internal regional trips, grouped by trip origin.
area_translations <- readr::read_tsv(
  here::here("utilities", "areas.tsv"), col_types = "cc"
) %>%
  dplyr::filter(level != "capital_region")

area_totals <- summarise_transfer_areas(
  transfers_by_scenario,
  sf::st_drop_geometry(zone_polygons) %>% dplyr::select(zone, area)
)
area_limits <- area_totals %>%
  dplyr::left_join(
    scenarios %>% dplyr::select(scenario, root, present), by = "scenario"
  ) %>%
  dplyr::filter(!present) %>%
  dplyr::group_by(root, area) %>%
  dplyr::summarise(
    dplyr::across(
      c(transfer_events, boardings_per_trip),
      list(lower = min, upper = max), .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

area_graph_data <- area_totals %>%
  dplyr::filter(scenario %in% scenario_order) %>%
  dplyr::left_join(area_limits, by = c("scenario" = "root", "area")) %>%
  dplyr::left_join(
    area_totals %>%
      dplyr::filter(scenario == scenarios$scenario[scenarios$baseline]) %>%
      dplyr::select(area, baseline_boardings_per_trip = boardings_per_trip),
    by = "area"
  ) %>%
  dplyr::mutate(
    boardings_per_trip_change = boardings_per_trip - baseline_boardings_per_trip,
    scenario_label = factor(scenario_labels[scenario], levels = scenario_label_levels),
    area_label = factor(area, levels = area_translations$level, labels = area_translations$label)
  ) %>%
  dplyr::arrange(area_label, scenario_label)

readr::write_rds(area_totals, here::here("results", "transfers_areas_all.rds"))
readr::write_tsv(area_graph_data, here::here("results", "transfers_areas.tsv"))

for (measure in c("transfer_events", "boardings_per_trip")) {
  is_ratio <- measure == "boardings_per_trip"
  number_label <- scales::label_number(
    scale = if (is_ratio) 1 else 1e-3,
    accuracy = if (is_ratio) 0.01 else 1,
    decimal.mark = ","
  )
  measure_data <- area_graph_data %>%
    dplyr::mutate(
      small_bar = !is_ratio & .data[[measure]] < max(.data[[measure]]) * 0.1,
      label_y = dplyr::if_else(
        small_bar,
        pmax(.data[[measure]], .data[[paste0(measure, "_upper")]], na.rm = TRUE) +
          max(.data[[measure]]) * 0.03,
        .data[[measure]] / 2
      ),
      label_color = dplyr::if_else(
        small_bar, "#333333", mal_color[as.integer(scenario_label)]
      )
    )
  area_plot <- ggplot(
    measure_data,
    aes(x = area_label, y = .data[[measure]], fill = scenario_label)
  ) +
    geom_col(position = position_dodge2()) +
    geom_errorbar(
      aes(ymin = .data[[paste0(measure, "_lower")]],
          ymax = .data[[paste0(measure, "_upper")]]),
      position = position_dodge2(width = 0.9, padding = 0.66),
      color = "#333333", linewidth = 0.35, na.rm = TRUE
    ) +
    geom_text(
      aes(y = label_y, label = number_label(.data[[measure]]), color = label_color),
      position = position_dodge2(width = 0.9),
      size = points2mm(8)
    ) +
    scale_y_continuous(labels = number_label, expand = expansion(mult = c(0.025, 0.1))) +
    scale_x_discrete(labels = scales::label_wrap(12)) +
    scale_fill_manual(name = NULL, values = mal_greens_fill) +
    scale_color_identity(guide = "none") +
    labs(
      title = if (is_ratio) "Nousuja joukkoliikennematkaa kohden" else "Vaihtojen määrä",
      subtitle = "Aamuhuipputunti, work- ja leisure-matkat; seudun sisäiset matkat",
      x = NULL,
      y = if (is_ratio) "nousua / joukkoliikennematka" else "1000 vaihtoa / aht"
    ) +
    theme_mal_graph() +
    theme(axis.text.x = element_text(size = 8))
  ggsave_graph(
    file.path(transfer_figures_directory, if (is_ratio) {
      "graph_boardings_per_trip_2045.png"
    } else {
      "graph_transfers_by_area_2045.png"
    }),
    plot = area_plot,
    width = 200,
    height = 90
  )
}

# Maps --------------------------------------------------------------------

# MAL plan impact ---------------------------------------------------------

# Compare demand-weighted morning peak hour boardings per trip for each origin.
# A zone with no demand has no defined mean and remains grey on the maps.
transfer_difference <- zone_polygons %>%
  dplyr::left_join(
    zone_results %>%
      sf::st_drop_geometry() %>%
      dplyr::select(zone, scenario, boardings_per_trip) %>%
      tidyr::pivot_wider(names_from = scenario, values_from = boardings_per_trip) %>%
      calculate_boardings_change() %>%
      dplyr::select(zone, diff_boardings_per_trip, relative_diff_boardings_per_trip),
    by = "zone"
  )

# Equal-width discrete classes: 0.04 boardings and 2 percentage points.
# Open end classes include values beyond the displayed linear range.
# ColorBrewer PuOr, reversed so decreases are purple and increases orange.
# https://colorbrewer2.org/#type=diverging&scheme=PuOr&n=9
transfer_class_colors <- rev(RColorBrewer::brewer.pal(9, "PuOr"))
transfer_legend_theme <- theme(
  legend.key.height = unit(4, "mm"),
  legend.key.width = unit(4, "mm"),
  legend.text = element_text(size = 8),
  legend.title = element_text(size = 9)
)
transfer_difference <- transfer_difference %>%
  dplyr::mutate(
    absolute_change_class = cut(
      diff_boardings_per_trip,
      breaks = c(-Inf, seq(-0.14, 0.14, by = 0.04), Inf),
      labels = c(
        "< -0,14", "-0,14 – < -0,10", "-0,10 – < -0,06", "-0,06 – < -0,02",
        "-0,02 – < 0,02", "0,02 – < 0,06", "0,06 – < 0,10",
        "0,10 – < 0,14", "≥ 0,14"
      ),
      right = FALSE
    ),
    relative_change_class = cut(
      relative_diff_boardings_per_trip,
      breaks = c(-Inf, seq(-0.07, 0.07, by = 0.02), Inf),
      labels = c(
        "< -7 %", "-7 – < -5 %", "-5 – < -3 %", "-3 – < -1 %",
        "-1 – < 1 %", "1 – < 3 %", "3 – < 5 %",
        "5 – < 7 %", "≥ 7 %"
      ),
      right = FALSE
    )
  )

# Purple and orange distinguish decreases and increases.
transfer_difference_plot <- ggplot() +
  geom_sf(
    mapping = aes(fill = absolute_change_class),
    data = transfer_difference,
    color = NA
  ) +
  scale_fill_manual(
    values = transfer_class_colors,
    name = "nousua",
    breaks = levels(transfer_difference$absolute_change_class),
    na.value = "#D9D9D9",
    drop = FALSE,
    guide = guide_legend(reverse = TRUE)
  ) +
  geom_basemap(scenario_ids = c("2045_ve0", "2045_suunnitelma")) +
  coord_sf_mal() +
  annotate_map(
    title = "Absoluuttinen muutos nousuissa\njoukkoliikennematkaa kohden",
    subtitle = "2045 Vertailupohja -> 2045 Luonnos"
  ) +
  theme_mal_map() +
  transfer_legend_theme

ggsave_map(
  file.path(
    transfer_figures_directory,
    "map_diff_transfers_2045_ve0-2045_suunnitelma.png"
  ),
  plot = transfer_difference_plot
)

relative_transfer_difference_plot <- ggplot() +
  geom_sf(
    mapping = aes(fill = relative_change_class),
    data = transfer_difference,
    color = NA
  ) +
  scale_fill_manual(
    values = transfer_class_colors,
    name = "Nousuja / matka\nsuhteellinen muutos",
    breaks = levels(transfer_difference$relative_change_class),
    na.value = "#D9D9D9",
    drop = FALSE,
    guide = guide_legend(reverse = TRUE)
  ) +
  geom_basemap(scenario_ids = c("2045_ve0", "2045_suunnitelma")) +
  coord_sf_mal() +
  annotate_map(
    title = "Suhteellinen muutos nousuissa\njoukkoliikennematkaa kohden",
    subtitle = "2045 Vertailupohja -> 2045 Luonnos"
  ) +
  theme_mal_map() +
  transfer_legend_theme

ggsave_map(
  file.path(
    transfer_figures_directory,
    "map_diff_transfers_relative_2045_ve0-2045_suunnitelma.png"
  ),
  plot = relative_transfer_difference_plot
)

# Plan level --------------------------------------------------------------

# Use the same AHT work + leisure demand-weighted mean as in the difference maps.
plan_boardings <- zone_results %>%
  dplyr::filter(scenario == "2045_suunnitelma") %>%
  dplyr::mutate(
    boardings_class = cut(
      boardings_per_trip,
      breaks = c(-Inf, seq(1, 2.75, by = 0.25), Inf),
      labels = c(
        "< 1,00", "1,00 – < 1,25", "1,25 – < 1,50", "1,50 – < 1,75",
        "1,75 – < 2,00", "2,00 – < 2,25", "2,25 – < 2,50",
        "2,50 – < 2,75", "≥ 2,75"
      ),
      right = FALSE
    )
  )

if (nrow(plan_boardings) != nrow(zone_polygons) || anyDuplicated(plan_boardings$zone)) {
  rlang::abort("Expected one plan boardings result per regional zone.")
}

plan_boardings_plot <- ggplot() +
  geom_sf(
    mapping = aes(fill = boardings_class),
    data = plan_boardings,
    color = NA
  ) +
  scale_fill_manual(
    values = RColorBrewer::brewer.pal(9, "YlOrBr"),
    name = "nousua",
    breaks = levels(plan_boardings$boardings_class),
    na.value = "#D9D9D9",
    drop = FALSE,
    guide = guide_legend(reverse = TRUE)
  ) +
  geom_basemap(scenario_ids = "2045_suunnitelma") +
  coord_sf_mal() +
  annotate_map(
    title = "Nousuja joukkoliikennematkaa kohden",
    subtitle = "2045 Luonnos"
  ) +
  theme_mal_map() +
  transfer_legend_theme

ggsave_map(
  file.path(transfer_figures_directory, "map_boardings_per_trip_2045_suunnitelma.png"),
  plot = plan_boardings_plot
)
