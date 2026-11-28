## =============================================================================
## figures.R: writes the paper's code-generated figures to output/figures/
## =============================================================================

library(lme4)
library(dplyr)
library(ggplot2)
library(purrr)
library(parameters)
library(binsreg)
library(ggrepel)

source(here::here("R", "prepare-data.R"))

dir.create(here::here("output", "figures"), recursive = TRUE, showWarnings = FALSE)
out_fig <- function(file) here::here("output", "figures", file)

# Model (4), used by the partial residual plots. Reuse it if tables.R has
# already been run in this session.
if (!exists("mod.4")) {
    mod.4 <- lmer(
        log_spacing ~ ares_wi + ares_bw + aemp_wi + aemp_bw + ainters_wi +
            d2dprime_wi + (1 | agency),
        data = df3
    )
}

# Agency-level summary statistics used by several figures
agencystats <- df3 %>%
    group_by(agency) %>%
    summarise(
        median_spacing = median(spacing, na.rm = TRUE),
        mean_spacing = mean(spacing, na.rm = TRUE),
        mean_log_spacing = mean(log(spacing)),
        geometric_mean_spacing = exp(mean(log(spacing))),
        .groups = "drop"
    )


## Figure 1: Boxplots of spacing by agency =====================================

ggplot(df3, aes(
    x = spacing,
    y = reorder(agency, spacing, FUN = median)
)) +
    geom_boxplot(
        outliers = FALSE, size = 0.1, alpha = 0.6, coef = 0,
        fill = "#619CFF", color = "#333333"
    ) +
    stat_summary(
        fun = mean, geom = "point", shape = 21, size = 2,
        fill = "#619CFF", color = "#333333"
    ) +
    theme_minimal() +
    theme(
        axis.text.x = element_text(size = 7),
        axis.text.y = element_text(size = 7),
        axis.title = element_text(size = 8),
        legend.position = "none",
        axis.line.y = element_line(color = "#333333", linewidth = 0.3),
        axis.ticks.y = element_line(color = "#333333", linewidth = 0.3),
        axis.ticks.length.y = grid::unit(2, "pt"),
        panel.grid.major.y = element_blank(),
        title = element_blank()
    ) +
    labs(x = "spacing (m)", y = "")

ggsave(out_fig("spacing_boxplots_vertical.pdf"),
    width = 3.25, height = 7, units = "in"
)


## Spacing distributions for 12 agencies =======================================

sample_agencies <- c(
    "Chicago (CTA)", "Oakland (AC Transit)", "Miami (MDT)",
    "Indianapolis (IndyGo)", "Honolulu (TheBus)", "Minneapolis (Metro)",
    "LA (Metro)", "Las Vegas (RTC)", "Madison (Metro Transit)",
    "Phoenix (Valley Metro)", "Wash., DC (WMATA)", "Philadelphia (SEPTA)"
)

as_sample <- agencystats %>% filter(agency %in% sample_agencies)
df_sample <- df3 %>% filter(agency %in% sample_agencies)

ggplot(data = as_sample) +
    geom_vline(aes(
        xintercept = geometric_mean_spacing,
        color = "geometric mean"
    ), linewidth = 0.6) +
    geom_vline(aes(xintercept = 201, color = "1/8 mile"), linewidth = 0.6) +
    geom_vline(aes(
        xintercept = mean_spacing,
        color = "arithmetic mean"
    ), linewidth = 0.6) +
    geom_histogram(
        data = df_sample,
        aes(x = spacing, y = after_stat(density)),
        bins = 50, alpha = 0.6
    ) +
    facet_wrap(~agency, scales = "free_y", ncol = 4, nrow = 3) +
    geom_hline(yintercept = 0, linewidth = 0.1) +
    theme_minimal() +
    labs(x = "spacing (m)", y = "") +
    scale_x_continuous(
        limits = c(0, 800),
        expand = expansion(mult = 0, add = 30)
    ) +
    theme(
        panel.spacing = unit(0.1, "lines"),
        plot.title = element_text(hjust = 0.5),
        panel.grid = element_blank(),
        strip.text = element_text(size = 7),
        legend.position = "top",
        legend.title = element_blank(),
        legend.text = element_text(size = 7),
        legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_line(linewidth = 0.1),
        axis.text.x = element_text(size = 7),
        axis.title.x = element_text(size = 7),
        plot.margin = margin(5.5, 15, 5.5, 0)
    )

ggsave(out_fig("spacing_distribution_by_agency-2.pdf"),
    width = 3.5, height = 6.2, units = "in"
)


## Spokane (STA) spacing histogram =============================================

as_spokane <- agencystats %>% filter(agency == "Spokane (STA)")
df_spokane <- df3 %>% filter(agency == "Spokane (STA)")

ggplot(data = as_spokane) +
    geom_vline(aes(
        xintercept = geometric_mean_spacing,
        color = "geometric mean"
    ), linewidth = 0.6) +
    geom_vline(aes(xintercept = 201, color = "1/8 mile"), linewidth = 0.6) +
    geom_vline(aes(
        xintercept = mean_spacing,
        color = "arithmetic mean"
    ), linewidth = 0.6) +
    geom_histogram(
        data = df_spokane,
        aes(x = spacing, y = after_stat(density)),
        bins = 50, alpha = 0.6
    ) +
    geom_hline(yintercept = 0, linewidth = 0.1) +
    theme_minimal(base_size = 6) +
    labs(x = "spacing (m)", y = "") +
    xlim(0, 800) +
    theme(
        panel.grid = element_blank(),
        legend.position = "top",
        legend.title = element_blank(),
        legend.text = element_text(size = 5),
        legend.key.size = unit(0.35, "lines"),
        legend.margin = margin(t = 0, r = 0, b = 0, l = 0),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.text.x = element_text(size = 5),
        axis.ticks.x = element_line(linewidth = 0.1),
        axis.title.x = element_text(size = 6)
    )

ggsave(out_fig("spacing_spokane.pdf"),
    width = 2.5, height = 1.5, units = "in"
)


## Binned scatterplots of ln(spacing) on densities (2x2) =======================

df5 <- df3 %>% mutate(d2d = d2d * 10)

vars <- list(
    list(col = "ares", label = "asinh(residential density)"),
    list(col = "ainters", label = "asinh(intersection density)"),
    list(col = "apop", label = "asinh(population density)"),
    list(col = "aemp", label = "asinh(employment density)")
)

binned_df <- lapply(vars, function(v) {
    bd <- binsreg(
        x = df5[[v$col]], y = df5$log_spacing,
        nbins = 50, noplot = FALSE
    )
    bd$data.plot %>%
        map(~ .$data.dots) %>%
        bind_rows() %>%
        mutate(variable = v$label)
}) %>%
    bind_rows() %>%
    mutate(variable = factor(variable, levels = sapply(vars, `[[`, "label")))

ggplot(binned_df, aes(x = x, y = fit)) +
    geom_smooth(
        method = "loess", linewidth = 0.3, se = TRUE,
        span = 0.5, alpha = 0.2, color = "#F8766D"
    ) +
    geom_point(size = 0.5, alpha = 0.7, color = "#F8766D") +
    facet_wrap(~variable,
        nrow = 2, scales = "free_x",
        strip.position = "bottom"
    ) +
    theme_minimal() +
    theme(
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 8),
        axis.text = element_text(size = 8),
        panel.grid.minor = element_blank(),
        strip.text = element_text(size = 8),
        strip.placement = "outside",
        legend.position = "none",
    ) +
    labs(y = "ln(spacing)")

ggsave(out_fig("combined_density_plots_2x2.pdf"),
    width = 3.8, height = 3.8, units = "in"
)


## Binned scatterplot of ln(spacing) on distance to downtown ===================

binned_d2d_only <- binsreg(
    x = df5$d2d, y = df5$log_spacing,
    nbins = 50, noplot = FALSE
)
binned_d2d_df <- binned_d2d_only$data.plot %>%
    map(~ .$data.dots) %>%
    bind_rows()

ggplot(binned_d2d_df, aes(x = x, y = fit)) +
    geom_smooth(
        method = "loess", linewidth = 0.3, se = TRUE,
        span = 0.5, alpha = 0.2, color = "#F8766D"
    ) +
    geom_point(size = 0.5, alpha = 0.7, color = "#F8766D") +
    theme_minimal() +
    theme(
        axis.title.y = element_text(size = 8),
        axis.title.x = element_text(size = 8),
        axis.text = element_text(size = 8),
        panel.grid.minor = element_blank(),
        legend.position = "none",
    ) +
    labs(
        x = "distance to downtown (km)",
        y = "ln(spacing)"
    )

ggsave(out_fig("binned_d2d_only.pdf"),
    width = 2, height = 1.5, units = "in"
)


## Distance-to-downtown facets for four agencies ===============================

binned_d2d <- binsreg(
    x = df3$d2d * 10, y = df3$log_spacing,
    nbins = 75, noplot = FALSE, by = df3$agency
)

d2d_agencies <- c(
    "Atlanta (MARTA)", "Austin (CapMetro)",
    "St. Louis (Metro)", "Portland (TriMet)"
)

binned_d2d$data.plot %>%
    map(~ .$data.dots) %>%
    bind_rows() %>%
    filter(group %in% d2d_agencies) %>%
    ggplot(aes(x = x, y = fit, color = group)) +
    geom_smooth(
        method = "loess", linewidth = 0.2, se = TRUE,
        alpha = 0.2, show.legend = FALSE
    ) +
    geom_point(size = 0.5, alpha = 0.5, show.legend = FALSE) +
    facet_wrap(~group) +
    theme_minimal() +
    theme(
        legend.position = "none",
        strip.text = element_text(size = rel(0.8)),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(0.3, "lines"),
        axis.text = element_text(size = 7),
        axis.title = element_text(size = 8),
    ) +
    labs(x = "distance to downtown (km)", y = "ln(spacing)") +
    xlim(0, 28)

ggsave(out_fig("spacing_facets.pdf"), width = 4, height = 4, units = "in")


## Within/between example ======================================================

df_small <- df3 %>%
    filter(agency %in% c(
        "Las Vegas (RTC)", "LA (Metro)",
        "Boston (MBTA)", "Chicago (CTA)"
    ))

mod_small <- lmer(
    log_spacing ~ ares_wi + ares_bw + (1 | agency),
    data = df_small
)
df_small$pred <- predict(mod_small)

df_small_means <- df_small %>%
    group_by(agency) %>%
    summarize(
        ares = mean(ares),
        ares_wi = mean(ares_wi), # zero within each agency
        ares_bw = mean(ares_bw),
        log_spacing = mean(log_spacing),
        .groups = "drop"
    )
df_small_means$pred <- predict(mod_small,
    newdata = df_small_means,
    re.form = ~0
)

br_wi <- binsreg(
    x = df_small$ares, y = df_small$log_spacing,
    nbins = 15, by = df_small$agency
)

br_wi$data.plot %>%
    map(~ .$data.dots) %>%
    bind_rows() %>%
    ggplot(aes(x = x, y = fit, color = group)) +
    geom_line(
        data = df_small, aes(x = ares, y = pred, color = agency),
        alpha = 0.5, linewidth = 0.5
    ) +
    geom_point(size = 0.3, alpha = 0.7) +
    geom_point(
        data = df_small_means,
        aes(x = ares, y = log_spacing, color = agency),
        size = 1.5, shape = "square"
    ) +
    geom_line(
        data = df_small_means, aes(x = ares, y = pred),
        linewidth = 0.4, linetype = "dashed", color = "black"
    ) +
    theme_minimal() +
    xlim(1.5, 6) +
    labs(x = "asinh residential density", y = "ln spacing") +
    theme(
        legend.position = "right",
        text = element_text(size = 7),
        axis.title = element_text(size = 7),
        axis.text = element_text(size = 6),
        legend.text = element_text(size = 6),
        legend.title = element_blank(),
        legend.margin = margin(0, 0, 0, 0),
        legend.box.spacing = unit(2, "pt"),
        panel.grid.minor = element_blank(),
    )

ggsave(out_fig("wi.pdf"), width = 3.5, height = 2.5, units = "in")


## Partial residual plots from model (4) =======================================

make_cr_plot <- function(mod, var, label) {
    beta <- parameters(mod, effects = "fixed") %>%
        tibble() %>%
        filter(Parameter == var) %>%
        pull(Coefficient)

    z <- residuals(mod) + beta * df3[[var]]
    br <- binsreg(y = z, x = df3[[var]], nbins = 50)$data.plot %>%
        map(~ .$data.dots) %>%
        bind_rows()

    ggplot(br, aes(x = x, y = fit)) +
        geom_hline(yintercept = 0, linewidth = 0.2, color = "gray") +
        geom_vline(xintercept = 0, linewidth = 0.2, color = "gray") +
        geom_smooth(
            method = "loess", se = TRUE, alpha = 0.5,
            linewidth = 0.2
        ) +
        geom_abline(
            intercept = 0, slope = beta, color = "black",
            linewidth = 0.3
        ) +
        geom_point(color = "red", size = 0.8, alpha = 0.7, stroke = 0.2) +
        theme_minimal() +
        theme(
            legend.position = "none",
            panel.grid = element_blank(),
            axis.text = element_text(size = 7),
            axis.title = element_text(size = 7),
        ) +
        labs(x = label, y = "Component + Residual")
}

p_emp <- make_cr_plot(mod.4, "aemp_wi", latex2exp::TeX("$\\Delta$ emp"))
p_d2d <- make_cr_plot(mod.4, "d2dprime_wi", latex2exp::TeX("$\\Delta$ d2d"))

ggsave(out_fig("cr-emp.pdf"), p_emp, width = 2.4, height = 1.6, units = "in")
ggsave(out_fig("cr-d2d.pdf"), p_d2d, width = 2.4, height = 1.6, units = "in")


## Appendix: Geometric mean vs. median spacing by agency =======================

label_list <- c(
    "Las Vegas (RTC)", "Portland (TriMet)", "Fresno (FAX)",
    "LA (Metro)", "Salt Lake City (UTA)", "Boston (MBTA)",
    "Wash., DC (WMATA)", "Phoenix (Valley Metro)",
    "Atlanta (MARTA)", "San Francisco (Muni)"
)
agencystats <- agencystats %>%
    mutate(label = ifelse(agency %in% label_list, as.character(agency), ""))

ggplot(
    agencystats,
    aes(y = median_spacing, x = exp(mean_log_spacing), color = agency)
) +
    geom_smooth(
        method = "lm", se = FALSE, color = "gray",
        linewidth = 0.5, alpha = 0.7
    ) +
    geom_point(size = 0.5, alpha = 0.7) +
    geom_text_repel(
        aes(label = label),
        size = 2, min.segment.length = 0,
        segment.size = 0.4, max.overlaps = Inf, box.padding = 0.5,
        seed = 1 # label placement is random; fix it so reruns match
    ) +
    theme_minimal() +
    theme(
        legend.position = "none",
        axis.text = element_text(size = 7),
        axis.title = element_text(size = 7),
        panel.grid = element_blank()
    ) +
    coord_fixed() +
    labs(x = "geometric mean spacing", y = "median spacing")

ggsave(out_fig("spacing-geom-mean.pdf"),
    width = 3.5, height = 3, units = "in"
)


## Appendix: Spacing distributions for all agencies ============================

ggplot(data = agencystats) +
    geom_vline(aes(
        xintercept = geometric_mean_spacing,
        color = "geometric mean"
    ), linewidth = 0.6) +
    geom_vline(aes(xintercept = 201, color = "1/8 mile"), linewidth = 0.6) +
    geom_vline(aes(
        xintercept = mean_spacing,
        color = "arithmetic mean"
    ), linewidth = 0.6) +
    geom_histogram(
        data = df3,
        aes(x = spacing, y = after_stat(density)),
        bins = 50, alpha = 0.6
    ) +
    facet_wrap(~agency, scales = "free_y", ncol = 6, nrow = 8) +
    geom_hline(yintercept = 0, linewidth = 0.1) +
    theme_minimal() +
    labs(x = "spacing (m)", y = "") +
    xlim(0, 800) +
    theme(
        panel.margin = unit(0.1, "lines"),
        plot.title = element_text(hjust = 0.5),
        panel.grid = element_blank(),
        strip.text = element_text(size = 8),
        legend.position = "top",
        legend.title = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_line(linewidth = 0.1),
        axis.title.x = element_text(size = 8)
    )

ggsave(out_fig("spacing_distribution_by_agency.pdf"),
    width = 8, height = 8, units = "in"
)
