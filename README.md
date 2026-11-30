# mal-effect-calculations

This repository contains scripts for the impact assessment of the MAL Plan.
Learn more about the MAL Plan here on
[our website](https://www.hsl.fi/hsl/mal).

## Usage

Please note that you need to have access to various HSL Teams groups to get all
input data you need.

1. Clone this repository.
1. In RStudio, select `File > Open Project... > mal-effect-calculations.Rproj`.
1. Run `renv::restore()`. Now, you are using packages listed in `renv.lock`.
1. Create `\data`, `\figures`, and `\results` folders.
1. Collect input data:
    - Forecast data and model results from
      [`helmet-model-system`](https://hsldevcom.github.io/helmet-ui/)
    - Spatial data for some of the assessments and visualisations (please
      review `Helmet-ja-mittariajot\LUEMINUT.txt` in MAL Teams)
1. Set correct paths in `config.yml` file.
1. To assess normal model runs, run `scripts/figures/run.R`.
1. To assess agent model runs, run `scripts/accessibility/run.R`.

## Data management

Paths to directories and files inside this repository are referenced relatively
via `here` package. Paths to external input data are defined in `config.yml`.
These include for example helmet-model-system data and result files.

Spatial input data in stored in `data` folder. 

Results from scripts and analysis-friendly tidy data are saved to `results`
folder. Plots, graphs, and maps are saved to `figures` folder.

The transfer analysis (`scripts/figures/transfers.R`) saves its figures under
`figures/transfers`. Municipal-group figures use the same five groups as the
car-density figure, plus the Helsinki region total. They cover trips with both
origin and destination in the regional zone geometry; the group is determined
by trip origin, not the traveller's home municipality.

`graph_boardings_per_trip_2045.png` shows demand-weighted boardings per public
transport trip: `sum(demand * average_boardings) / sum(demand)`. Group and regional
ratios are calculated from summed counts. Intrazonal trips retain any zero
boardings reported by the model, so the ratio need not equal one plus
transfers per trip. Sensitivity ranges include the main
scenario and its enabled sensitivity scenarios. The underlying counts, ratios,
ranges and changes relative to the baseline are saved in
`results/transfers_areas.tsv`; all scenarios are retained in
`results/transfers_areas_all.rds` and origin totals in
`results/transfers_origins_all.rds`.

`map_boardings_per_trip_2045_suunnitelma.png` maps boardings per public transport
trip in the draft plan, using the same origin-based AHT mean as the difference
maps. The level map uses sequential classes; difference maps use nine PuOr
classes (purple for decreases, orange for increases). Zone outlines are omitted.

The transfer analysis combines `transit_work` and `transit_leisure` demand and
their `transit_transit_*_avg_boardings` matrices from `time_aht.omx` and
`demand_aht.omx`. Morning peak hour (`aht`) demand is used directly, without
expansion factors; `pt` and `iht` are excluded. Demand, boardings and transfers
are summed across the two classes before calculating means. This applies to
all graphs and sensitivity ranges.

The maps compare morning peak hour demand-weighted boardings per trip by origin,
including all destinations. Absolute change is `plan_mean - baseline_mean`; relative
change is `(plan_mean - baseline_mean) / baseline_mean`. Undefined means and
relative changes with a zero baseline are grey. Municipal-group graphs retain
their internal-regional-trip scope described above. The 1.3 boardings per
trip reported in [Travel Survey 2023, p. 116](https://staticfiles.hsl.fi/globalassets/hsl/tutkimukset/liikkumistutkimus/liikkumistutkimus_2023_14-2024_final.pdf#page=117)
describes residents' internal regional public transport trips across the day.
The survey covers the whole day, whereas these model figures describe the morning
peak hour. The populations can also differ; results are not calibrated to 1.3.

Assessment scenarios are controlled in `scenarios.tsv`. Agent model scenarios
are defined in `config.yml` and they can be changed in
`scripts/accessibility/run.R`.

Railway overlays use the scenarios shown in each map. Features marked
`suunnitelma = 1` in the railway GeoPackage (KeniRata) appear only when a
suunnitelma scenario is included. Difference maps check both scenarios;
maps without a scenario omit plan-only railways. New scenario maps should pass
`scenario_ids` to `geom_basemap()` explicitly.

## Version control

We using R-package `renv` that locks versions of packages. When doing analysis
first time you should load packages with command:
`renv::restore(repos = "https://cloud.r-project.org", clean = TRUE)`. If
packages are already loaded, use command `renv::restore()`.

R version is set in
[`renv.lock`](https://github.com/HSLdevcom/mal-effect-calculations/blob/main/renv.lock)
and is currently `4.3.0`. This is not changed by `renv`, so you might want to
check R/RStudio Global Options.

Further instructions about using `renv` during development and collaboration
can be found on [their website](https://rstudio.github.io/renv/index.html).

## Authors

- Atte Supponen, [atte-wsp](https://github.com/atte-wsp)
- Jens West, [zptro](https://github.com/zptro)
- Johanna Piipponen, [johpiip](https://github.com/johpiip)
- Petr Hajduk, [hsl-petrhaj](https://github.com/hsl-petrhaj)
