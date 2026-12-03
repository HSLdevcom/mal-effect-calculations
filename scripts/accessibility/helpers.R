library(tidyverse)
library(here)
library(data.table)
library(dtplyr)
library(dplyr, warn.conflicts = FALSE)

# Read files wrapper for agent data ----
read_helmet_files <- function(scenario, table) {
  read_delim(
    file.path(config::get("helmet_data"),
              config::get(scenario),
              paste0(table, ".txt")),
    delim = "\t",
    col_names = TRUE)
}

# Add income deciles for agents ----
# Separate under 18 years old from calculation
add_inc_group <- function(df) {
  df0 <- df %>%
    filter(!age_group %in% "age_7-17") %>%
    mutate(income_group = ntile(income, 5))

  df1 <- df %>%
    filter(age_group %in% "age_7-17") %>%
    mutate(income_group = -1)

  df <- bind_rows(df0, df1) %>%
    mutate(income_group = as.factor(income_group))
}

# Factorize grouping variable for plotting ----
add_factors <- function(df, colname, factors) {
  df %>%
    dplyr::mutate(
      !!colname := forcats::as_factor(!!sym(colname)),
      !!colname := forcats::fct_relevel(!!sym(colname), !!!unname(factors))
    )
}

# Translate factors ----
translate_vars <- function(df, colname, factors) {
  df %>%
    dplyr::mutate(
      !!colname := forcats::fct_recode(!!sym(colname), !!!factors)
    )
}

# Group and summarise with mean or sum ----
group_mean <- function(df, group_var, res_var){
  df <- df %>%
    lazy_dt() %>%
    group_by(!!!syms(group_var)) %>%
    summarise(across(all_of(res_var), mean, na.rm = TRUE)) %>%
    ungroup() %>%
    as_tibble()
}

group_sum <- function(df, group_var, res_var){
  df <- df %>%
    lazy_dt() %>%
    group_by(!!!syms(group_var)) %>%
    summarise(across(all_of(res_var), sum, na.rm = TRUE)) %>%
    ungroup() %>%
    as_tibble()
}

# Slightly larger type for cost figures; keep changes local to these plots.
theme_mal_cost_graph <- function() {
  list(
    theme_mal_graph(),
    theme(
      text = element_text(size = 11),
      plot.title = element_text(size = 11),
      axis.text = element_text(size = 9),
      strip.text = element_text(size = 9),
      legend.text = element_text(size = 10)
    )
  )
}

theme_mal_cost_map <- function() {
  list(
    theme_mal_map(),
    theme(text = element_text(size = 11))
  )
}

annotate_cost_map <- function(title, subtitle) {
  title <- stringr::str_wrap(title, width = 42)
  subtitle <- stringr::str_wrap(subtitle, width = 42)
  extra_lines <- stringr::str_count(title, "\n") +
    stringr::str_count(subtitle, "\n")
  list(
    annotate_map(title, subtitle, text_size = 11),
    # Keep the original legend position, allowing room only for wrapped text.
    theme(legend.position = c(0, 0.90 - 0.04 * extra_lines))
  )
}

# Missing-value key for the transport cost maps ----
# Use a separate colour guide, as in map_accessibility.R, so the numeric
# fill scale can retain its stepped colour bar and its existing NA colour.
missing_cost_legend <- function(zones) {
  list(
    geom_sf(data = head(zones, 1), aes(colour = ""),
            fill = NA, show.legend = TRUE),
    scale_colour_manual(values = NA),
    guides(
      fill = guide_colorsteps(order = 1),
      colour = guide_legend(
        "Tieto\npuuttuu",
        order = 99,
        override.aes = list(colour = "grey35", fill = hsl_cols("lightgray"))
      )
    )
  )
}

# Filter outliers ----
filter_outliers <- function(df, var){
  df %>%
    filter(
      !(abs(!!sym(var) - median(!!sym(var), na.rm = TRUE))
        > 2*sd(!!sym(var), na.rm = TRUE))
    )
}

# Join tour data to agents ----
join_tours <- function(agents, tours, res_var){
  tours <- tours %>%
    lazy_dt() %>%
    group_by(person_id) %>%
    summarise(across(all_of(res_var), sum, na.rm = TRUE),
              nr_tours = n())

  agents %>%
    lazy_dt() %>%
    left_join(tours, by = c("id" = "person_id")) %>%
    as_tibble()
}

# Join tour data to agents with spesific purpose ----
join_purpose_tours <- function(agents, tours, res_var, purpose){
  tours <- tours %>%
    lazy_dt() %>%
    filter(purpose_name %in% purpose) %>%
    group_by(person_id) %>%
    summarise(across(all_of(res_var), sum, na.rm = TRUE),
              nr_tours = n())

  agents %>%
    lazy_dt() %>%
    left_join(tours,
              by = c("id" = "person_id"),
              suffix = c("", paste0("_", purpose))
    ) %>%
    as_tibble()
}
