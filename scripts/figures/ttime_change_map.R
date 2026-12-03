# -*- coding: utf-8-unix -*-
library(here)
library(tidyverse)
library(sf)
source(here::here("scripts", "basemap", "functions_map.R"), encoding = "utf-8")

# Shared by the four mode/area entry scripts in difference/.
plot_ttime_change_map <- function(mode = c("transit", "car"), area = c("hubs", "centers"),
                                  scenario0 = "2045_ve0", scenario1 = "2045_suunnitelma",
                                  top_n = 6L) {
  mode <- match.arg(mode)
  area <- match.arg(area)
  area_column <- if (area == "hubs") "hub" else "center"
  time_column <- paste0("ttime_", mode, "_work_aht")
  mode_title <- if (mode == "car") "Henkilöautoliikenteen" else "Joukkoliikenteen"
  area_title <- if (area == "hubs") "Kansainväliset ja valtakunnalliset solmupisteet" else "Keskukset"

  places <- readr::read_tsv(here::here("data", "centers.tsv"), col_types = "icll") %>%
    dplyr::filter(.data[[area_column]]) %>%
    dplyr::mutate(place_number = dplyr::row_number())

  read_times <- function(scenario_id) {
    times <- readr::read_rds(here::here("results", sprintf("centers_%s.rds", scenario_id))) %>%
      dplyr::transmute(origin = as.character(origin),
                       destination = as.character(destination),
                       minutes = .data[[time_column]]) %>%
      dplyr::filter(origin %in% places$label, destination %in% places$label,
                    origin != destination)
    if (anyDuplicated(times[c("origin", "destination")])) {
      stop("Duplicate area OD pairs in scenario ", scenario_id, call. = FALSE)
    }
    if (nrow(times) != nrow(places) * (nrow(places) - 1L)) {
      stop("Missing area OD pairs in scenario ", scenario_id, call. = FALSE)
    }
    times
  }

  changes <- dplyr::full_join(read_times(scenario0), read_times(scenario1),
                              by = c("origin", "destination"),
                              suffix = c("0", "1"))
  valid <- with(changes, is.finite(minutes0) & is.finite(minutes1) & minutes0 > 0 & minutes1 > 0)
  if (any(!valid)) {
    warning(sum(!valid), " area OD pairs omitted: missing or invalid travel times.", call. = FALSE)
  }
  changes <- changes[valid, ] %>%
    dplyr::mutate(change_min = minutes1 - minutes0,
                   change_rel = change_min / minutes0) %>%
    dplyr::filter(change_min != 0) %>%
    dplyr::arrange(dplyr::desc(abs(change_min)), origin, destination) %>%
    dplyr::slice_head(n = top_n)
  if (nrow(changes) == 0L) stop("No nonzero area travel-time changes to plot.", call. = FALSE)

  zones <- readr::read_rds(here::here("results", "zones.rds")) %>%
    dplyr::filter(SIJ2023 %in% places$level) %>%
    dplyr::select(level = SIJ2023) %>%
    sf::st_transform(3879)
  if (anyDuplicated(zones$level) || !setequal(zones$level, places$level)) {
    stop("Selected zones must each have one geometry in results/zones.rds.", call. = FALSE)
  }
  # Use the same zone centroids as map_hubs.R; these are zone connections.
  points <- suppressWarnings(sf::st_centroid(zones)) %>%
    dplyr::left_join(places, by = "level")
  coordinates <- sf::st_coordinates(points)
  nodes <- sf::st_drop_geometry(points) %>%
    dplyr::mutate(x = coordinates[, 1], y = coordinates[, 2])

  changes <- changes %>%
    dplyr::left_join(dplyr::select(nodes, origin = label, x0 = x, y0 = y), by = "origin") %>%
    dplyr::left_join(dplyr::select(nodes, destination = label, x1 = x, y1 = y), by = "destination") %>%
    dplyr::mutate(connection = dplyr::row_number(),
                   direction = if_else(change_min < 0, "Lyhenee", "Pitenee"))
  if (any(!is.finite(as.matrix(changes[c("x0", "y0", "x1", "y1")])))) {
    stop("Missing coordinates for selected connections.", call. = FALSE)
  }

  signed_number <- function(x, accuracy) {
    paste0(ifelse(x > 0, "+", ""),
           scales::number(x, accuracy = accuracy, decimal.mark = ","))
  }
  changes <- changes %>%
    dplyr::mutate(change_label = paste0(signed_number(change_min, 0.1), " min\n(",
                                         signed_number(100 * change_rel, 0.1), " %)"))

  # Quadratic curves keep opposing directions on opposite sides. Trim the ends
  # so that arrowheads remain visible outside the area markers.
  curves <- dplyr::bind_rows(lapply(seq_len(nrow(changes)), function(i) {
    edge <- changes[i, ]
    dx <- edge$x1 - edge$x0
    dy <- edge$y1 - edge$y0
    distance <- sqrt(dx^2 + dy^2)
    if (distance == 0) stop("Selected areas have identical coordinates.", call. = FALSE)
    bend <- min(6000, distance * 0.2)
    cx <- (edge$x0 + edge$x1) / 2 - dy / distance * bend
    cy <- (edge$y0 + edge$y1) / 2 + dx / distance * bend
    trim <- min(0.15, 1100 / distance)
    t <- seq(trim, 1 - trim, length.out = 60)
    tibble::tibble(connection = edge$connection, direction = edge$direction,
                    x = (1 - t)^2 * edge$x0 + 2 * (1 - t) * t * cx + t^2 * edge$x1,
                    y = (1 - t)^2 * edge$y0 + 2 * (1 - t) * t * cy + t^2 * edge$y1)
  }))
  # Choose positions along each arrow, nearest its midpoint first. Reserve
  # label-sized rectangles so close or parallel connections remain readable.
  # Dimensions include a margin and match the 148 mm output and 2.7 mm text.
  metres_per_mm <- as.numeric(bbox$xmax - bbox$xmin + 1000) / 148
  label_height <- 2 * 2.7 * 1.4 * metres_per_mm + 700
  labels <- tibble::tibble()
  for (i in seq_len(nrow(changes))) {
    edge <- changes[i, ]
    label_width <- max(nchar(strsplit(edge$change_label, "\n")[[1]])) *
      2.7 * 0.55 * metres_per_mm + 700
    candidates <- curves %>%
      dplyr::filter(connection == edge$connection) %>%
      dplyr::mutate(position = dplyr::row_number()) %>%
      dplyr::filter(position >= 12, position <= 48) %>%
      dplyr::arrange(abs(position - 30))
    penalty <- vapply(seq_len(nrow(candidates)), function(j) {
      x <- candidates$x[j]
      y <- candidates$y[j]
      overlap <- 0
      if (nrow(labels) > 0) {
        overlap <- sum(pmax(0, (label_width + labels$width) / 2 - abs(x - labels$x)) *
                         pmax(0, label_height - abs(y - labels$y)))
      }
      # Keep the value boxes clear of the numbered endpoint markers as well.
      node_overlap <- sum(pmax(0, label_width / 2 + 1500 - abs(x - nodes$x)) *
                            pmax(0, label_height / 2 + 1500 - abs(y - nodes$y)))
      overlap + node_overlap
    }, numeric(1))
    chosen <- candidates[which.min(penalty), ] %>%
      dplyr::mutate(change_label = edge$change_label, width = label_width)
    labels <- dplyr::bind_rows(labels, chosen)
  }

  # For centers, label the endpoints of the selected connections to avoid
  # crowding the city centre. Selection still considers all center OD pairs.
  if (area == "centers") {
    nodes <- nodes %>%
      dplyr::filter(label %in% c(changes$origin, changes$destination))
  }
  # Retain the numbering from centers.tsv, also used by map_hubs.R.
  map_key <- places %>%
    dplyr::filter(label %in% nodes$label) %>%
    dplyr::mutate(key = sprintf("%d. %s", place_number, label)) %>%
    dplyr::pull(key) %>%
    paste(collapse = "\n")
  scenario_label <- function(id) {
    row <- scenarios[scenarios$scenario == id, ]
    if (nrow(row) != 1L) stop("Unknown scenario: ", id, call. = FALSE)
    sprintf("%d %s", row$year, row$name)
  }

  plot <- ggplot() +
    geom_basemap(show_roads = FALSE, scenario_ids = c(scenario0, scenario1)) +
    geom_path(data = curves, aes(x = x, y = y, group = connection, colour = direction),
              linewidth = 0.85, lineend = "round",
              arrow = grid::arrow(type = "closed", length = grid::unit(2.5, "mm"))) +
    geom_point(data = nodes, aes(x = x, y = y), shape = 21,
               fill = "white", colour = "#333333", size = 4, stroke = 0.5) +
    geom_text(data = nodes, aes(x = x, y = y, label = place_number), size = 2.4) +
    geom_label(data = labels, aes(x = x, y = y, label = change_label, colour = direction),
               fill = "white", size = 2.7, label.size = 0.2,
               label.padding = grid::unit(0.15, "lines"), show.legend = FALSE) +
    scale_colour_manual(name = NULL, values = c("Lyhenee" = "#2166AC", "Pitenee" = "#B2182B")) +
    annotate("text", x = bbox$xmin, y = bbox$ymax - 16000, label = map_key,
              hjust = 0, vjust = 1, size = points2mm(8), lineheight = 1.15) +
    annotate_map(
      title = paste0(mode_title, " matka-ajan suurimmat muutokset (AHT)\n", area_title),
      subtitle = paste0(scenario_label(scenario0), " \U2192 ", scenario_label(scenario1),
                        "\n", nrow(changes), " suurinta muutosta minuutteina; nuoli näyttää matkasuunnan")
    ) +
    coord_sf_mal() +
    theme_mal_map() +
    theme(legend.position = c(0, 0.60 - max(0, nrow(nodes) - 10) * 0.022),
           legend.key.height = grid::unit(4, "mm"))

  output_name <- sprintf("map_diff_ttime-%s_%s_%s-%s", mode, area, scenario0, scenario1)
  ggsave_map(here::here("figures", paste0(output_name, ".png")), plot = plot, bg = "white")
  # Keep the selected directed comparisons inspectable beside the figure.
  readr::write_tsv(
    dplyr::select(changes, origin, destination, minutes0, minutes1, change_min, change_rel),
    here::here("figures", paste0(output_name, ".tsv"))
  )
}
