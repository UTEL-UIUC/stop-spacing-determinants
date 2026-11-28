# Determinants of bus stop spacing in the United States: a multilevel approach

Data and code for Qiam, Pandey, and Lehe, "Determinants of bus stop spacing in the United States: a multilevel approach," *Transport Policy* (forthcoming).

The paper decomposes the bus networks of 48 large US transit agencies into 274,148 segments (the path between two consecutive stops) and uses multilevel linear models to predict segment lengths from urban form, climate, and the age of development. This repository contains the processed segment data and the R code that produces every code-generated table and figure in the paper from them.

## Running the code

From the repository root:

```sh
Rscript run-all.R
```

This writes the tables (LaTeX table bodies) to `output/tables/` and the figures to `output/figures/`, and records the R session in `output/sessionInfo.txt`. It takes about a minute on a laptop. `tables.R` and `figures.R` can also be run on their own; both source `R/prepare-data.R`, which builds the analysis sample.

Required R packages: lme4, glmmTMB, dplyr, tidyr, purrr, ggplot2, broom.mixed, texreg, parameters, performance, insight, datawizard, binsreg, ggrepel, xtable, latex2exp, scales, stringr, and here. The results in the paper were produced with R 4.6.0.

## Outputs

| Paper | File | Script |
| --- | --- | --- |
| Table 1 (summary statistics) | `summary-stats.tex` | `tables.R` |
| Table 2 (initial regressions, models null–4) | `basic-predictors.tex` | `tables.R` |
| Table 3 (level-two residuals) | `eta-table.tex` | `tables.R` |
| Table 4 (climate variables) | `climate-table.tex` | `tables.R` |
| Table 5 (indicators of age, models 5–7) | `age-indicators.tex` | `tables.R` |
| Table 6 (three-level model) | `three-level.tex` | `tables.R` |
| $C_s$ and $C_a$ for model (6), Section 5.4 | printed to the console | `tables.R` |
| Figure 1 | `spacing_boxplots_vertical.pdf` | `figures.R` |
| Figure 6 | `spacing_distribution_by_agency-2.pdf` | `figures.R` |
| Figure 7 | `combined_density_plots_2x2.pdf` | `figures.R` |
| Figure 8 | `binned_d2d_only.pdf` | `figures.R` |
| Figure 9 | `spacing_facets.pdf` | `figures.R` |
| Figure 10 | `wi.pdf` | `figures.R` |
| Figure 11 | `cr-emp.pdf`, `cr-d2d.pdf` | `figures.R` |
| Figure 13 | `spacing_spokane.pdf` | `figures.R` |
| Figure A1 | `spacing-geom-mean.pdf` | `figures.R` |
| Figure A2 | `spacing_distribution_by_agency.pdf` | `figures.R` |

In the paper, Tables 2, 5, and 6 were lightly formatted by hand after export (section-header rows and a significance note); the numbers are unchanged. Figures 2–5 (diagrams and screenshots) and Figure 12 (a map of one route) were not produced from these data and are not reproduced here.

## Data

The data were built from 2018 GTFS feeds, the US EPA Smart Location Database (SLD 3.0), the American Community Survey, the National Transit Database, NOAA climate data, and historical city populations from Steiner (2018). Stop spacings were computed with [gtfs-segments](https://github.com/UTEL-UIUC/gtfs_segments). Section 3 of the paper describes the sources and processing. The raw inputs (about 20 GB) are not included.

Segments longer than 2 km and block groups more than 70% protected land were removed when the data were built. The remaining sample filters (at least 5 traversals per day, length over 40 m, positive densities) and all variable transformations are applied in `R/prepare-data.R`.

### `data/segments.rds`

One row per segment (299,851 rows) for 50 agencies. Two agencies (Louisville and San Jose) are not in the paper's sample and are dropped by `R/prepare-data.R`, as are segments that fail the filters above. Densities are averages over the block groups a segment passes through, weighted by the share of the segment's length in each.

| Column | Description |
| --- | --- |
| `Agency` | Agency name; key for joining `agencies.csv` |
| `Agency_name` | Agency label used in the paper, e.g. `Chicago (CTA)` (a few are relabeled in `R/prepare-data.R`) |
| `City` | City |
| `spacing` | Segment length along the route (m) |
| `pop_dens` | Population density (persons/acre) |
| `res_dens` | Residential density (dwelling units/acre) |
| `emp_dens` | Employment density (jobs/acre) |
| `intersection_dens` | Street intersection density (intersections/km²) |
| `weightinters_dens` | SLD weighted intersection density; used only in a sample filter |
| `road_dens` | SLD road network density; not used |
| `dist_dt` | Straight-line (Haversine) distance from the segment's midpoint to downtown (km) |
| `midpoint_x`, `midpoint_y` | Longitude and latitude of the segment's midpoint |
| `traversals.x` | Number of times the segment is traversed, by all routes, on the busiest day of the schedule |
| `route_ids` | GTFS `route_id`s of the routes that use the segment, comma-separated |
| `structure_built_median` | Median year homes were built (ACS; 0 where unavailable) |
| `structure_built_tot_den` | Density of homes (homes/acre) |
| `structure_built_<years>_den` | Density of homes built in the given years (homes/acre); `1939` means 1939 or earlier |

Densities are per acre of unprotected land; `R/prepare-data.R` converts them to per hectare.

### `data/agencies.csv`

One row per agency. Used columns: `Agency` (join key), `AVG_jan` and `AVG_jul` (average January and July temperatures, °F, NCEI U.S. Climate Normals, 2021), and `p1970` and `p2010` (city population in 1970 and 2010, Steiner 2018). Also included: 2018 National Transit Database figures for bus service, the downtown coordinates (`dt_lon`, `dt_lat`, from OpenStreetMap) used to compute `dist_dt`, and city populations for other census years.

### `data/weather.csv`

One row per agency, from NOAA's Comparative Climatic Data (2018): `CL` (clear days per year), `CD` (cloudy days per year), `percent` (percent of possible sunshine), `prec` (days with precipitation per year), and `agency` (join key).

## License

Code: MIT (see `LICENSE`). Data: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/) (see `data/LICENSE`).

## Citation

Qiam, S., Pandey, A., and Lehe, L. J. Determinants of bus stop spacing in the United States: a multilevel approach. *Transport Policy*, forthcoming.
