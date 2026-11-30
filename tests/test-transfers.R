# Run from the repository root with the project R libraries loaded.
library(dplyr)
source("scripts/figures/transfers_helpers.R", encoding = "UTF-8")

od <- data.frame(
  origin = c("1", "1", "2", "1", "external", "2"),
  destination = c("1", "2", "1", "external", "1", "2"),
  transit_demand = c(10, 10, 80, 1000, 1000, 0),
  average_boardings = c(0, 2, 1, 100, 20, NA_real_)
)
od_totals <- summarise_transfer_origins(od, c("1", "2"))
stopifnot(sum(od_totals$regional_transit_demand) == 100)
stopifnot(sum(od_totals$regional_boardings) == 100)
stopifnot(sum(od_totals$regional_transfer_events) == 10)
stopifnot(sum(od_totals$transit_demand) == 2100)

zone_areas <- data.frame(zone = c("1", "2", "3", "4"), area = c("a", "a", "b", "empty"))
origins <- data.frame(
  scenario = "base", origin = c("1", "2", "3", "4", "external"),
  regional_transit_demand = c(10, 90, 100, 0, 0),
  regional_boardings = c(20, 90, 130, 0, 0),
  regional_transfer_events = c(10, 10, 30, 0, 0)
)
areas <- summarise_transfer_areas(origins, zone_areas)
# Demand weighting gives 1.1, not the unweighted mean 1.5. The second origin
# includes zero-boarding trips, so 1 + transfers/trips is also incorrect.
stopifnot(areas$boardings_per_trip[areas$area == "a"] == 1.1)
stopifnot(areas$boardings_per_trip[areas$area == "helsinki_region"] == 1.2)
stopifnot(areas$transfer_events[areas$area == "helsinki_region"] == 50)
stopifnot(is.na(areas$boardings_per_trip[areas$area == "empty"]))
groups <- filter(areas, area != "helsinki_region")
region <- filter(areas, area == "helsinki_region")
stopifnot(sum(groups$transit_demand) == region$transit_demand)
stopifnot(sum(groups$boardings) == region$boardings)

expect_error <- function(expr) stopifnot(inherits(tryCatch(
  { force(expr); NULL }, error = identity
), "error"))
expect_error(summarise_transfer_areas(origins, bind_rows(zone_areas, zone_areas[1, ])))
expect_error(summarise_transfer_areas(bind_rows(origins, origins[1, ]), zone_areas))
expect_error(summarise_transfer_areas(bind_rows(
  origins, mutate(origins[-1, ], scenario = "missing_origin")
), zone_areas))
# Combine both AHT classes using their raw demand, weighting the boarding means.
modes <- data.frame(
  mode = c("work", "leisure"), demand = c(10, 30), mean = c(1.2, 1.6)
)
aht <- bind_rows(lapply(seq_len(nrow(modes)), function(i) {
  summarise_transfer_origins(data.frame(
    origin = "1", destination = "2",
    transit_demand = modes$demand[i], average_boardings = modes$mean[i]
  ), c("1", "2"))
})) %>% summarise_transfer_modes()
stopifnot(aht$transit_demand == 40)
stopifnot(isTRUE(all.equal(aht$boardings, 60)))
stopifnot(isTRUE(all.equal(aht$transfer_events, 20)))
stopifnot(isTRUE(all.equal(aht$boardings_per_trip, 1.5)))

changes <- calculate_boardings_change(data.frame(
  `2045_ve0` = c(1.40, 2, 0, NA_real_, 1),
  `2045_suunnitelma` = c(1.42, 1.5, 1, 1, NA_real_), check.names = FALSE
))
stopifnot(isTRUE(all.equal(changes$diff_boardings_per_trip[1:3], c(0.02, -0.5, 1))))
stopifnot(isTRUE(all.equal(changes$relative_diff_boardings_per_trip[1:2], c(0.02 / 1.40, -0.25))))
stopifnot(all(is.na(changes$relative_diff_boardings_per_trip[3:5])))
cat("Transfer aggregation checks passed\n")
