## =============================================================================
## tables.R: fits the models and writes the paper's tables to output/tables/
## =============================================================================
## The .tex files are table bodies. In the paper, the texreg tables
## (basic-predictors, age-indicators, three-level) were then lightly formatted
## by hand (section-header rows, significance note); the numbers are unchanged.

library(lme4)
library(dplyr)
library(tidyr)
library(purrr)
library(broom.mixed)
library(texreg)
library(parameters)
library(performance)
library(xtable)

source(here::here("R", "prepare-data.R"))

dir.create(here::here("output", "tables"), recursive = TRUE, showWarnings = FALSE)
out_table <- function(file) here::here("output", "tables", file)

## Table 1: Summary statistics (summary-stats.tex) =============================

seg_summary <- df3 %>%
    mutate(d2d_km = d2d * 10) %>%
    summarise(across(
        c(spacing, pop, res, emp, intersection, d2d_km),
        list(
            mean   = ~ mean(.x, na.rm = TRUE),
            median = ~ median(.x, na.rm = TRUE),
            sd     = ~ sd(.x, na.rm = TRUE)
        )
    )) %>%
    pivot_longer(everything(),
        names_to = c("variable", "stat"),
        names_pattern = "(.+)_(mean|median|sd)"
    ) %>%
    pivot_wider(names_from = stat, values_from = value) %>%
    mutate(
        variable = recode(variable,
            spacing = "stop spacing",
            pop = "population dens.",
            res = "residential dens.",
            emp = "employment dens.",
            intersection = "intersection dens.",
            d2d_km = "dist.\\ to downtown"
        ),
        units = c(
            "meters", "persons/ha", "dwelling units/ha",
            "jobs/ha", "intersections/km$^2$", "km"
        )
    )

agency_summary <- df3 %>%
    distinct(agency, .keep_all = TRUE) %>%
    mutate(p2010_p1970 = p2010 / p1970) %>%
    summarise(across(
        c(AVG_jan, AVG_jul, CD, prec, p2010_p1970),
        list(
            mean   = ~ mean(.x, na.rm = TRUE),
            median = ~ median(.x, na.rm = TRUE),
            sd     = ~ sd(.x, na.rm = TRUE)
        )
    )) %>%
    pivot_longer(everything(),
        names_to = c("variable", "stat"),
        names_pattern = "(.+)_(mean|median|sd)"
    ) %>%
    pivot_wider(names_from = stat, values_from = value) %>%
    mutate(
        variable = recode(variable,
            AVG_jan = "avg.\\ January temp.",
            AVG_jul = "avg.\\ July temp.",
            CD = "cloudy days",
            prec = "precip.\\ days",
            p2010_p1970 = "pop. ratio 2010/1970"
        ),
        units = c(
            "$^\\circ$C", "$^\\circ$C",
            "days/year", "days/year",
            "dimensionless"
        )
    )

n_seg <- nrow(seg_summary)

summary_vars <- bind_rows(seg_summary, agency_summary) %>%
    mutate(across(c(mean, median, sd), ~ round(.x, 1))) %>%
    select(variable, units, mean, median, sd) %>%
    rename(S.D. = sd)

xtable(
    summary_vars,
    align = c("l", "l", "l", "r", "r", "r"),
    digits = c(0, 0, 0, 1, 1, 1)
) %>%
    print(
        file = out_table("summary-stats.tex"),
        floating = FALSE,
        include.rownames = FALSE,
        booktabs = TRUE,
        sanitize.colnames.function = identity,
        sanitize.text.function = identity,
        add.to.row = list(
            pos = list(0L, as.integer(n_seg)),
            command = c(
                "\\midrule \\multicolumn{5}{l}{\\textrm{Segment level}} \\\\\n",
                "\\midrule\n\\multicolumn{5}{l}{\\textrm{Agency level}} \\\\ \\midrule \n"
            )
        )
    )


## Models (null, 1-4) and Table 2 (basic-predictors.tex) =======================

form.0 <- log_spacing ~ 1 + (1 | agency)
form.1 <- update(form.0, . ~ . + apop_wi + apop_bw)
form.2 <- update(form.0, . ~ . + ares_wi + ares_bw)
form.3 <- update(form.2, . ~ . + aemp_wi + aemp_bw + ainters_wi +
    ainters_bw + d2dprime_wi + d2dprime_bw)
form.4 <- update(form.3, . ~ . - d2dprime_bw - ainters_bw)

mod.0 <- lmer(form.0, data = df3)
mod.1 <- lmer(form.1, data = df3)
mod.2 <- lmer(form.2, data = df3)
mod.3 <- lmer(form.3, data = df3)
mod.4 <- lmer(form.4, data = df3)

models_basic <- list(mod.0, mod.1, mod.2, mod.3, mod.4)
aicbase <- performance_aic(mod.0, estimator = "ML")

texreg(models_basic,
    digits = 2,
    file = out_table("basic-predictors.tex"),
    use.packages = FALSE,
    longtable = FALSE,
    booktabs = TRUE,
    table = FALSE,
    omit.coef = "(Intercept)",
    custom.model.names = c("null", "(1)", "(2)", "(3)", "(4)"),
    custom.coef.map = list(
        "apop_wi"      = " \\rowcolor{pink!20} population dens.",
        "ares_wi"      = " \\rowcolor{pink!20} residential dens.",
        "aemp_wi"      = " \\rowcolor{pink!20} employment dens.",
        "ainters_wi"   = " \\rowcolor{pink!20} intersection dens.",
        "d2dprime_wi"  = " \\rowcolor{pink!20} $\\dist$ (10 km)",
        "apop_bw"      = " \\rowcolor{gray!10} population dens.",
        "ares_bw"      = " \\rowcolor{gray!10} residential dens.",
        "aemp_bw"      = " \\rowcolor{gray!10} employment dens.",
        "ainters_bw"   = " \\rowcolor{gray!10} intersection dens.",
        "d2dprime_bw"  = " \\rowcolor{gray!10} $\\dist$ (10 km)"
    ),
    custom.gof.rows = models_basic %>%
        map(~ list(
            "$\\sigma_\\varepsilon^2$ (residual)" =
                insight::get_variance(.)[["var.residual"]] %>%
                    round(3) %>% as.character(),
            "$\\sigma_\\eta^2$ (intercept)" =
                insight::get_variance(.)[["var.intercept"]] %>%
                    round(3) %>% as.character(),
            "$\\Delta$ AIC (ML)" =
                (performance_aic(., estimator = "ML") - aicbase) %>%
                    scales::comma()
        )) %>%
        bind_rows() %>%
        as.list(),
    include.nobs = FALSE,
    fontsize = "small",
    include.loglik = FALSE,
    include.aic = FALSE,
    include.bic = FALSE,
    include.rmse = FALSE,
    include.groups = FALSE,
    include.deviance = FALSE,
    include.variance = FALSE,
    leading.zero = TRUE,
)


## Models 5-7 and Table 5 (age-indicators.tex) =================================

form.5 <- update(form.4, . ~ . + logCD)
form.6 <- update(form.5, . ~ . - ares_wi - ares_bw +
    ade1_wi + ade1_bw + ade2_wi + ade2_bw)
form.7 <- update(form.6, . ~ . - (1 | agency) + (1 + ade2_wi | agency))

mod.5 <- lmer(form.5, data = df3)
mod.6 <- lmer(form.6, data = df3)
mod.7 <- glmmTMB::glmmTMB(form.7, data = df3)

models_age <- list(mod.5, mod.6, mod.7)
aicbasereml <- performance_aic(mod.0, estimator = "REML")
aicbaseml <- performance_aic(mod.0, estimator = "ML")

# Recent glmmTMB versions reject the include.* arguments that texreg passes
# through to summary(). So extract each model with defaults, then drop the
# default goodness-of-fit rows (the original call turned all of them off).
extract_no_gof <- function(m) {
    tr <- texreg::extract(m)
    tr@gof.names <- character(0)
    tr@gof <- numeric(0)
    tr@gof.decimal <- logical(0)
    tr
}

texreg(lapply(models_age, extract_no_gof),
    digits = 2,
    file = out_table("age-indicators.tex"),
    use.packages = FALSE,
    longtable = FALSE,
    booktabs = TRUE,
    table = FALSE,
    omit.coef = "(Intercept)",
    custom.model.names = c("(5)", "(6)", "(7)"),
    custom.coef.map = list(
        "ares_wi"      = "\\rowcolor{pink!20} residential dens.",
        "ade1_wi"      = "\\rowcolor{pink!20} residential dens. ${< 1970}$",
        "ade2_wi"      = "\\rowcolor{pink!20} residential dens. ${\\geq 1970}$",
        "aemp_wi"      = "\\rowcolor{pink!20} employment dens.",
        "ainters_wi"   = "\\rowcolor{pink!20} intersection dens.",
        "d2dprime_wi"  = "\\rowcolor{pink!20} $\\dist$ (10 km)",
        "ares_bw"      = "\\rowcolor{gray!10} residential dens.",
        "ade1_bw"      = "\\rowcolor{gray!10} residential dens. ${< 1970}$",
        "ade2_bw"      = "\\rowcolor{gray!10} residential dens. ${\\geq 1970}$",
        "aemp_bw"      = "\\rowcolor{gray!10} employment dens.",
        "logCD"        = "\\rowcolor{gray!10} ln cloudy days"
    ),
    custom.gof.rows = models_age %>%
        map(~ {
            var <- insight::get_variance(.)
            list(
                "$\\sigma_\\varepsilon^2$ (residual)" =
                    var$var.residual %>% round(3) %>% as.character(),
                "$\\sigma_\\eta^2$ (intercept)" =
                    var$var.intercept %>% round(3) %>% as.character(),
                "$\\sigma_{\\beta}^2$ (slope on $\\Delta \\res_{\\geq 1970}$)" =
                    ifelse(is.null(var[["var.slope"]]), " ",
                        var[["var.slope"]]["agency.ade2_wi"] %>%
                            round(3) %>% as.character()
                    ),
                "slope/intercept correlation" =
                    ifelse(is.null(var[["cor.slope_intercept"]]), " ",
                        var[["cor.slope_intercept"]] %>%
                            round(3) %>% as.character()
                    ),
                "$\\Delta$ AIC (REML)" =
                    (performance_aic(., estimator = "REML") - aicbasereml) %>%
                        scales::comma(),
                "$\\Delta$ AIC (ML)" =
                    (performance_aic(., estimator = "ML") - aicbaseml) %>%
                        scales::comma()
            )
        }) %>%
        bind_rows() %>%
        as.list(),
    fontsize = "small",
    leading.zero = TRUE,
)


## Table 4: Climate and population-growth variables (climate-table.tex) =======
## Each variable is added to model (4) on its own.

climate_vars <- tribble(
    ~variable,              ~label,
    "AVG_jan",              "avg Jan temp (C)",
    "AVG_jul",              "avg Jul temp (C)",
    "log(prec)",            "ln precip. days/year",
    "log(CL)",              "ln clear days/year",
    "logCD",                "ln cloudy days/year",
    "log(p2010/p1970)",     "ln population (2010/1970)"
)

climate_vars$model <- climate_vars$variable %>%
    set_names() %>%
    map(~ update(mod.4, as.formula(paste0(". ~ . + ", .x))))

climate_table <- climate_vars %>%
    mutate(
        stats = map2(model, variable, ~ {
            params <- parameters(.x, effects = "fixed") %>%
                filter(Parameter == .y)
            tibble(
                coef  = round(params$Coefficient[1], 3),
                p     = round(params$p[1], 3),
                dAIC  = sprintf("%.1f", performance_aic(.x) - performance_aic(mod.4))
            )
        })
    ) %>%
    unnest(stats) %>%
    select(label, coef, p, dAIC)

colnames(climate_table) <- c(
    "label", "$\\hat{\\beta}$", "$p$",
    "$\\Delta$ AIC (ML)"
)

climate_xtable <- xtable(climate_table, align = "llccc")

print(climate_xtable,
    file = out_table("climate-table.tex"),
    floating = FALSE,
    include.rownames = FALSE,
    booktabs = TRUE,
    sanitize.colnames.function = identity,
    sanitize.text.function = identity
)


## Table 3: Level-two residuals (eta-table.tex) ================================

eta_join <- tidy(mod.4, effects = "ran_vals", conf.int = FALSE) %>%
    left_join(
        tidy(mod.5, effects = "ran_vals"),
        by = c("level", "group", "term", "effect")
    ) %>%
    select(level, estimate.x, estimate.y)

eta_table <- bind_cols(
    eta_join %>% arrange(desc(estimate.x)) %>%
        transmute(lvl4 = level, e4 = round(estimate.x, 2)),
    eta_join %>% arrange(desc(estimate.y)) %>%
        transmute(lvl5 = level, e5 = round(estimate.y, 2))
)

col_lbl <- c(
    lvl4 = "agency",
    e4   = "$\\eta_a (4)$",
    lvl5 = "agency",
    e5   = "$\\eta_a (5)$"
)

xtable(eta_table, align = c("l", "l", "r", "l", "r")) %>%
    print(
        type = "latex", booktabs = TRUE, floating = FALSE,
        include.rownames = FALSE,
        sanitize.text.function = function(x) x,
        sanitize.colnames.function = function(x) unname(col_lbl[x]),
        file = out_table("eta-table.tex")
    )


## Variance explained by model (6), two-level (reported in Section 5.4) =======

v_null <- insight::get_variance(mod.0)
v_mod6 <- insight::get_variance(mod.6)

Cs_2level <- 1 - v_mod6$var.residual / v_null$var.residual
Ca_2level <- 1 - v_mod6$var.intercept / v_null$var.intercept
message(sprintf("Model (6): C_s = %.2f, C_a = %.2f", Cs_2level, Ca_2level))


## Table 6: Three-level model (three-level.tex) ================================

# Expand segments to route-segment pairs
df6 <- df3 %>%
    mutate(
        segment_id = row_number(),
        route_ids = stringr::str_split(route_ids, ",") %>%
            map(~ stringr::str_trim(.x))
    ) %>%
    unnest(route_ids) %>%
    rename(route = route_ids) %>%
    mutate(route = paste0(substr(agency, 1, 4), "_", route))
message("Route-segment pairs: ", format(nrow(df6), big.mark = ","))

# Drop two-level _wi/_bw columns before three-level decomposition
df7 <- df6 %>%
    select(-matches("_(wi|bw)$")) %>%
    datawizard::demean(
        select = "ade1",
        by = "agency/route", suffix_demean = "_wi",
        suffix_groupmean = "_bw", nested = TRUE
    ) %>%
    datawizard::demean(
        select = "aemp",
        by = "agency/route", suffix_demean = "_wi",
        suffix_groupmean = "_bw", nested = TRUE
    ) %>%
    datawizard::demean(
        select = "ainters",
        by = "agency/route", suffix_demean = "_wi",
        suffix_groupmean = "_bw", nested = TRUE
    ) %>%
    datawizard::demean(
        select = "d2dprime",
        by = "agency/route", suffix_demean = "_wi",
        suffix_groupmean = "_bw", nested = TRUE
    ) %>%
    datawizard::center(select = ends_with("agency_bw"))

mod.nested <- lmer(
    log_spacing ~ ade1_wi + ade1_route_bw + ade1_agency_bw +
        aemp_wi + aemp_route_bw + aemp_agency_bw +
        ainters_wi + ainters_route_bw +
        d2dprime_wi + d2dprime_route_bw +
        logCD +
        (1 | agency / route),
    data = df7
)

# Null three-level model for proportionate change in variance
mod.null3 <- lmer(log_spacing ~ 1 + (1 | agency / route), data = df7)

v_nested <- insight::get_variance(mod.nested)
v_null3 <- insight::get_variance(mod.null3)

Cs <- 1 - v_nested$var.residual / v_null3$var.residual
Cr <- 1 - v_nested$var.intercept[["route:agency"]] /
    v_null3$var.intercept[["route:agency"]]
Ca <- 1 - v_nested$var.intercept[["agency"]] /
    v_null3$var.intercept[["agency"]]

texreg(list(mod.nested),
    digits = 2,
    file = out_table("three-level.tex"),
    use.packages = FALSE,
    longtable = FALSE,
    booktabs = TRUE,
    table = FALSE,
    omit.coef = "(Intercept)",
    custom.model.names = c("(8)"),
    custom.coef.map = list(
        "ade1_wi" = " \\rowcolor{pink!20} residential dens. ($< 1970$)",
        "aemp_wi" = " \\rowcolor{pink!20} employment dens.",
        "ainters_wi" = " \\rowcolor{pink!20} intersection dens.",
        "d2dprime_wi" = " \\rowcolor{pink!20} $\\dist$ (10 km)",
        "ade1_route_bw" = " \\rowcolor{blue!10} residential dens. ($< 1970$)",
        "aemp_route_bw" = " \\rowcolor{blue!10} employment dens.",
        "ainters_route_bw" = " \\rowcolor{blue!10} intersection dens.",
        "d2dprime_route_bw" = " \\rowcolor{blue!10} $\\dist$ (10 km)",
        "ade1_agency_bw" = " \\rowcolor{gray!10} residential dens. ($< 1970$)",
        "aemp_agency_bw" = " \\rowcolor{gray!10} employment dens.",
        "logCD" = "\\rowcolor{gray!10} ln cloudy days"
    ),
    custom.gof.rows = list(
        "$\\sigma_\\varepsilon^2$ (residual)" =
            v_nested$var.residual %>% round(3) %>% as.character(),
        "$\\sigma_\\xi^2$ (route)" =
            v_nested$var.intercept[["route:agency"]] %>% round(3) %>% as.character(),
        "$\\sigma_\\eta^2$ (agency)" =
            v_nested$var.intercept[["agency"]] %>% round(3) %>% as.character(),
        "$C_s$ (segment-level)" = round(Cs, 2) %>% as.character(),
        "$C_r$ (route-level)"   = round(Cr, 2) %>% as.character(),
        "$C_a$ (agency-level)"  = round(Ca, 2) %>% as.character()
    ),
    include.nobs = FALSE,
    fontsize = "small",
    include.loglik = FALSE,
    include.aic = FALSE,
    include.bic = FALSE,
    include.rmse = FALSE,
    include.groups = FALSE,
    include.deviance = FALSE,
    include.variance = FALSE,
    leading.zero = TRUE,
)
