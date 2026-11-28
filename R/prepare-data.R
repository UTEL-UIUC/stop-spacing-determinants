## =============================================================================
## R/prepare-data.R: builds the analysis sample (df3) from the data in data/
## =============================================================================
## Sourced by tables.R and figures.R. Creates:
##   df2  all 48 agencies' segments with transformed variables
##   df3  df2 after the sample filters (274,148 segments)

library(dplyr)

df <- readRDS(here::here("data", "segments.rds"))
agencydf <- read.csv(here::here("data", "agencies.csv"))
weather <- read.csv(here::here("data", "weather.csv"))

df2 <- df %>%
    # Columns removed from the published data; any_of() keeps this step
    # working whether or not they are present.
    select(
        -starts_with("ihs_"),
        -any_of(c(
            "Nstop",
            "Fare.Revenues.per.Unlinked.Passenger.Trip",
            "Unlinked.Passenger.Trips", "Fare.Revenues.Earned",
            "Passenger.Miles", "segment_id", "Ac_Unpr_list",
            "ProtectedPct_list", "structure_built_median_den"
        ))
    ) %>%
    rename(median_house = structure_built_median) %>%
    rename_with(~ gsub("_dens$", "", .x)) %>%
    select(-starts_with("structure_built_")) %>%
    bind_cols(select(df, matches("^structure_built_.*_den$"))) %>%
    rename_with(~ gsub("structure_built_", "d", .x)) %>%
    rename_with(~ gsub("_den$", "", .x)) %>%
    rename_with(~ gsub("_([0-9]{4})$", "", .x)) %>%
    rename(agency = Agency_name, d2d = dist_dt) %>%
    # Two agencies in the source data are not in the paper's sample.
    # (The first name is misspelled in the data, so it is matched as is.)
    filter(agency != "Louiscille (TARC)") %>%
    filter(agency != "San Jose (VTA)") %>%
    mutate(
        agency = recode_factor(
            agency,
            "Philadelohia (SEPTA)" = "Philadelphia (SEPTA)",
            "Washington DC (WMATA)" = "Wash., DC (WMATA)",
            "Maryland (MTA)" = "Baltimore (MTA)"
        ),
        id = paste0(agency, "_", row_number()),
        # Convert from per-acre to per-hectare
        across(
            c(
                res, emp, pop, d1939, d1940, d1950, d1960, d1970,
                d1980, d1990, d2000, d2010_13, d2014, dtot
            ),
            ~ .x * 2.47105
        ),
        # Housing built before 1970 (de1) and from 1970 on (de2)
        de1 = d1939 + d1940 + d1950 + d1960,
        de2 = dtot - de1,
        log_spacing = log(spacing),
        across(
            c(
                res, pop, emp, de1, de2
            ),
            ~ asinh(.x),
            .names = "a{.col}"
        ),
        ainters = asinh(intersection),
        d2d = d2d / 10,
        d2dprime = pmax(pmin(d2d, 2.5), .25),
    ) %>%
    left_join(agencydf, by = "Agency") %>%
    left_join(weather, by = "agency") %>%
    mutate(
        agency = dplyr::recode(agency, "King Co. (Metro)" = "Seattle (Metro)"),
        AVG_jan = (AVG_jan - 32) / 1.8,
        AVG_jul = (AVG_jul - 32) / 1.8,
        logCD = log(CD / 2)
    ) %>%
    select(-c(
        Agency, City.y, City.x, percent, city2, city3,
        Min_jan, Min_jul, Max_jul, Max_jan, State,
        Agency_gtfs, dt_lon, dt_lat
    )) %>%
    datawizard::center(select = "logCD") %>%
    # Within (_wi) and between (_bw) components, by agency
    datawizard::demean(
        select = c(
            "ares", "aemp", "ade1", "ade2", "ainters",
            "d2d", "d2dprime", "apop"
        ),
        by = "agency",
        suffix_demean = "_wi",
        suffix_groupmean = "_bw"
    ) %>%
    datawizard::center(select = ends_with("bw"))

# Sample filters (Section 3.7 of the paper). Segments longer than 2 km and
# block groups more than 70% protected were already removed when the data
# were built.
df3 <- df2 %>%
    filter(traversals.x > 4) %>%
    filter(weightinters > 0) %>%
    filter(spacing > 40) %>%
    filter(res + emp > 0) %>%
    filter(intersection > 0)

message(
    "Analysis sample: ", format(nrow(df3), big.mark = ","), " segments, ",
    n_distinct(df3$agency), " agencies"
)
