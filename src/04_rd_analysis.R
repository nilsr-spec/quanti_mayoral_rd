#────────────────────────────────────────────────
# 04 - Analysis
# Date: 03.05.2026
#────────────────────────────────────────────────

library(tidyverse)
library(rdrobust)
library(rdhte)
library(gt)

load("data/clean/02_merged.RData")

# ── 0. Prepare data ─────────────────────────────

analysis_sample <- analysis_sample %>%
  mutate(
    has_council_data = !is.na(relevant_council_data),
    log_pop = log(population),
    has_stichwahl_num = as.numeric(has_stichwahl),
    simultaneous = as.numeric(
      !is.na(relevant_council_data) &
        as.Date(relevant_mayor_date) == as.Date(relevant_council_data)
    )
  ) %>%
  mutate(
    across(
      starts_with("council_"),
      ~ if_else(!has_council_data, NA_real_, as.numeric(.x))
    ),
    council_conservative_largest = if_else(
      !has_council_data,
      NA,
      as.logical(council_conservative_largest)
    ),
    aligned = as.numeric(council_conservative_largest)
  )

analysis_hte <- analysis_sample %>%
  filter(!is.na(aligned))

# ── 1. Helper functions ─────────────────────────

fmt_est <- function(est, se, p, stars = TRUE) {
  star <- if (!stars) {
    ""
  } else {
    case_when(
      p < .01 ~ "***",
      p < .05 ~ "**",
      p < .10 ~ "*",
      TRUE ~ ""
    )
  }
  
  paste0(
    sprintf("%.2f", est), star,
    "<br><span style='font-size:90%;'>(",
    sprintf("%.2f", se),
    ")</span>"
  )
}

run_rd <- function(y, x, cluster, p, h = NULL) {
  keep <- !is.na(y) & !is.na(x) & !is.na(cluster)
  
  rdrobust(
    y = y[keep],
    x = x[keep],
    c = 0,
    p = p,
    h = h,
    kernel = "triangular",
    cluster = cluster[keep]
  )
}

run_rd_het <- function(y, x, z, cluster, p, h = NULL) {
  keep <- !is.na(y) & !is.na(x) & !is.na(z) & !is.na(cluster)
  
  rdhte(
    y = y[keep],
    x = x[keep],
    c = 0,
    covs.hte = factor(z[keep]),
    p = p,
    h = h,
    kernel = "tri",
    cluster = cluster[keep]
  )
}

extract_rd_stats <- function(model, y, x, stars = TRUE) {
  h <- as.numeric(model$bws[1, 1])
  in_bw <- abs(x) <= h & !is.na(y) & !is.na(x)
  
  tibble(
    Statistic = c("Treatment", "Mean outcome", "Bandwidth", "N"),
    value = c(
      fmt_est(
        est = as.numeric(model$Estimate[1]),
        se  = as.numeric(model$se[3]),
        p   = as.numeric(model$pv[3]),
        stars = stars
      ),
      sprintf("%.2f", mean(y[in_bw], na.rm = TRUE)),
      sprintf("%.3f", h),
      as.character(sum(in_bw))
    )
  )
}

extract_hte_stats <- function(model, stars = TRUE) {
  out <- tibble(
    group = as.character(model$W.lev),
    estimate = as.numeric(model$Estimate),
    se = as.numeric(model$se.rb),
    p = as.numeric(model$pv.rb),
    effect = fmt_est(estimate, se, p, stars = stars)
  )
  
  tibble(
    Statistic = c("Aligned = 0", "Aligned = 1", "Bandwidth", "N"),
    value = c(
      out$effect[out$group == "0"],
      out$effect[out$group == "1"],
      sprintf("%.3f", mean(as.numeric(model$h), na.rm = TRUE)),
      as.character(sum(as.numeric(model$Nh), na.rm = TRUE))
    )
  )
}

make_main_like_gt <- function(df, title, note) {
  df %>%
    gt() %>%
    fmt_markdown(columns = -Statistic) %>%
    cols_label(
      Statistic = "",
      Linear_CCT = "CCT",
      Linear_5 = "5%",
      Linear_2 = "2%",
      Quadratic_CCT = "CCT",
      Quadratic_5 = "5%",
      Quadratic_2 = "2%"
    ) %>%
    tab_spanner(
      label = "Linear",
      columns = c(Linear_CCT, Linear_5, Linear_2)
    ) %>%
    tab_spanner(
      label = "Quadratic",
      columns = c(Quadratic_CCT, Quadratic_5, Quadratic_2)
    ) %>%
    tab_header(title = title) %>%
    tab_source_note(source_note = md(note)) %>%
    cols_align(align = "center", columns = -Statistic) %>%
    cols_align(align = "left", columns = Statistic)
}

make_hte_like_gt <- function(df, title, note) {
  df %>%
    gt() %>%
    fmt_markdown(columns = -Statistic) %>%
    cols_label(
      Statistic = "",
      Linear_CCT = "CCT",
      Linear_5 = "5%",
      Linear_2 = "2%"
    ) %>%
    tab_spanner(
      label = "Linear",
      columns = c(Linear_CCT, Linear_5, Linear_2)
    ) %>%
    tab_header(title = title) %>%
    tab_source_note(source_note = md(note)) %>%
    cols_align(align = "center", columns = -Statistic) %>%
    cols_align(align = "left", columns = Statistic)
}

export_gt <- function(gt_obj, filename_stub) {
  gtsave(gt_obj, paste0("output/tables/", filename_stub, ".html"))
  gtsave(gt_obj, paste0("output/tables/", filename_stub, ".tex"))
}

# ── 2. Table 1: Main RD ─────────────────────────

y <- analysis_sample$d_tax_gewerbe_t2
x <- analysis_sample$margin
cluster <- analysis_sample$ags

models_main <- list(
  Linear_CCT    = run_rd(y, x, cluster, p = 1),
  Linear_5      = run_rd(y, x, cluster, p = 1, h = 0.05),
  Linear_2      = run_rd(y, x, cluster, p = 1, h = 0.02),
  Quadratic_CCT = run_rd(y, x, cluster, p = 2),
  Quadratic_5   = run_rd(y, x, cluster, p = 2, h = 0.05),
  Quadratic_2   = run_rd(y, x, cluster, p = 2, h = 0.02)
)

main_table <- imap_dfr(models_main, function(model, spec_name) {
  extract_rd_stats(model, y, x) %>%
    mutate(spec = spec_name)
}) %>%
  pivot_wider(names_from = spec, values_from = value) %>%
  mutate(
    Statistic = factor(
      Statistic,
      levels = c("Treatment", "Mean outcome", "Bandwidth", "N")
    )
  ) %>%
  arrange(Statistic) %>%
  mutate(Statistic = as.character(Statistic))

table_main_gt <- make_main_like_gt(
  main_table,
  title = "Effect of Electing a Conservative Mayor on Business Tax Changes",
  note = "Robust bias-corrected standard errors are reported in parentheses and clustered at the municipality level. Point estimates are conventional local-polynomial estimates; significance stars are based on robust bias-corrected inference. * p < 0.10, ** p < 0.05, *** p < 0.01."
)

export_gt(table_main_gt, "table_main_rd")

# ── 3. Table 2: Council alignment heterogeneity ─────────────────────────

y_hte <- analysis_hte$d_tax_gewerbe_t2
x_hte <- analysis_hte$margin
z_hte <- analysis_hte$aligned
cluster_hte <- analysis_hte$ags

models_hte <- list(
  Linear_CCT    = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 1),
  Linear_5      = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 1, h = 0.05),
  Linear_2      = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 1, h = 0.02)#,
  # Quadratic_CCT = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 2),
  # Quadratic_5   = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 2, h = 0.05),
  # Quadratic_2   = run_rd_het(y_hte, x_hte, z_hte, cluster_hte, p = 2, h = 0.02)
) # NOTE: not enough observations in heterogenity for running quadratic estimator with auto bandwidth selection

hte_table <- imap_dfr(models_hte, function(model, spec_name) {
  extract_hte_stats(model) %>%
    mutate(spec = spec_name)
}) %>%
  pivot_wider(names_from = spec, values_from = value) %>%
  mutate(
    Statistic = factor(
      Statistic,
      levels = c("Aligned = 0", "Aligned = 1", "Bandwidth", "N")
    )
  ) %>%
  arrange(Statistic) %>%
  mutate(Statistic = as.character(Statistic))

table_hte_gt <- make_hte_like_gt(
  hte_table,
  title = "Heterogeneous Effects by Council Alignment",
  note = "Robust bias-corrected standard errors are reported in parentheses and clustered at the municipality level. Council alignment is defined only for municipalities with matched council election data. * p < 0.10, ** p < 0.05, *** p < 0.01."
)

export_gt(table_hte_gt, "table_hte_rd")

# ── 4. Table 3: Covariate balance ─────────────────────────

extract_cov_row <- function(var_name, y_cov, data) {
  x_cov <- data$margin
  cluster_cov <- data$ags
  
  models <- list(
    Linear_CCT    = run_rd(y_cov, x_cov, cluster_cov, p = 1),
    Linear_5      = run_rd(y_cov, x_cov, cluster_cov, p = 1, h = 0.05),
    Linear_2      = run_rd(y_cov, x_cov, cluster_cov, p = 1, h = 0.02),
    Quadratic_CCT = run_rd(y_cov, x_cov, cluster_cov, p = 2),
    Quadratic_5   = run_rd(y_cov, x_cov, cluster_cov, p = 2, h = 0.05),
    Quadratic_2   = run_rd(y_cov, x_cov, cluster_cov, p = 2, h = 0.02)
  )
  
  imap_dfr(models, function(model, spec_name) {
    extract_rd_stats(model, y_cov, x_cov) %>%
      filter(Statistic == "Treatment") %>%
      mutate(spec = spec_name)
  }) %>%
    select(spec, value) %>%
    pivot_wider(names_from = spec, values_from = value) %>%
    mutate(Statistic = var_name) %>%
    select(Statistic, everything())
}

cov_table <- bind_rows(
  extract_cov_row("Log population", analysis_sample$log_pop, analysis_sample),
  extract_cov_row("Tax level in t", analysis_sample$tax_gewerbe_t, analysis_sample),
  extract_cov_row("Council aligned", analysis_hte$aligned, analysis_hte),
  extract_cov_row("Runoff election", analysis_sample$has_stichwahl_num, analysis_sample),
  extract_cov_row(
    "Simultaneous council election",
    analysis_sample %>% filter(!is.na(simultaneous)) %>% pull(simultaneous),
    analysis_sample %>% filter(!is.na(simultaneous))
  )
)

table_cov_gt <- cov_table %>%
  gt() %>%
  fmt_markdown(columns = -Statistic) %>%
  cols_label(
    Statistic = "",
    Linear_CCT = "CCT",
    Linear_5 = "5%",
    Linear_2 = "2%",
    Quadratic_CCT = "CCT",
    Quadratic_5 = "5%",
    Quadratic_2 = "2%"
  ) %>%
  tab_spanner(
    label = "Linear",
    columns = c(Linear_CCT, Linear_5, Linear_2)
  ) %>%
  tab_spanner(
    label = "Quadratic",
    columns = c(Quadratic_CCT, Quadratic_5, Quadratic_2)
  ) %>%
  tab_header(
    title = "Covariate Balance at the Cutoff"
  ) %>%
  tab_source_note(
    source_note = md(
      "Robust bias-corrected standard errors are reported in parentheses and clustered at the municipality level. Council alignment is coded as missing where no council election data are matched. * p < 0.10, ** p < 0.05, *** p < 0.01."
    )
  ) %>%
  cols_align(align = "center", columns = -Statistic) %>%
  cols_align(align = "left", columns = Statistic)

table_cov_gt

export_gt(table_cov_gt, "table_covariate_balance")