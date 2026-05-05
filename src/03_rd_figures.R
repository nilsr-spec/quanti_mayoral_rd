#────────────────────────────────────────────────
# 03 - RD figures
# Date: 03.05.2026
#────────────────────────────────────────────────

library(tidyverse)
library(rdrobust)
library(rddensity)
library(patchwork)

load("data/clean/02_merged.RData")

# ── Theme ──────────────────────────────────────

theme_clean <- theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.minor   = element_blank(),
    panel.grid.major   = element_line(colour = "grey90"),
    panel.grid.major.x = element_blank(),
    axis.line          = element_line(colour = "grey40"),
    axis.ticks         = element_line(colour = "grey40"),
    plot.title         = element_text(face = "bold", size = 14),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    strip.text         = element_text(face = "bold")
  )

# ── Prepare data ───────────────────────────────

analysis_sample <- analysis_sample %>%
  mutate(
    has_council_data = !is.na(relevant_council_data), # these are all 44 elections in Saxony 2008, as we do only have council data from 2009 onward (in a cleaner version fix earlier!!)
    log_pop = log(population),
    simultaneous = as.numeric(
      !is.na(relevant_council_data) &
        as.Date(relevant_mayor_date) == as.Date(relevant_council_data)
    ),
    has_stichwahl_num = as.numeric(has_stichwahl)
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

# ── Helper: RD plot ────────────────────────────

style_rdplot <- function(p) {
  # rdplot layers often carry default blue/red aesthetics.
  # This forces binned points to grey and fitted lines to black.
  for (i in seq_along(p$layers)) {
    geom_class <- class(p$layers[[i]]$geom)[1]
    
    if (geom_class == "GeomPoint") {
      p$layers[[i]]$aes_params$colour <- "grey45"
      p$layers[[i]]$aes_params$fill <- "grey45"
      p$layers[[i]]$aes_params$size <- 2
    }
    
    if (geom_class %in% c("GeomLine", "GeomPath", "GeomSmooth")) {
      p$layers[[i]]$aes_params$colour <- "black"
      p$layers[[i]]$aes_params$linewidth <- 0.7
      p$layers[[i]]$aes_params$size <- 0.7
    }
  }
  
  p
}

make_rdplot <- function(data, yvar, title, ylab, p = 2,
                        xlim = c(-0.35, 0.35),
                        ylim = c(-15, 15),
                        nbins = 8) {
  
  data <- data %>%
    filter(!is.na(.data[[yvar]]), !is.na(margin))
  
  rd <- rdplot(
    y = data[[yvar]],
    x = data$margin,
    c = 0,
    p = p,
    kernel = "triangular",
    nbins = nbins
  )
  
  style_rdplot(rd$rdplot) +
    theme_clean +
    labs(
      title = title,
      x = "Conservative victory margin",
      y = ylab
    ) +
    coord_cartesian(xlim = xlim, ylim = ylim) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "black", linewidth = 0.4)
}

# ── 1. Margin density plot and McCrary-style test ─────────────

density_test <- rddensity(X = analysis_sample$margin, c = 0)
summary(density_test)

# get rdplotdensity object
density_plot_obj <- rdplotdensity(
  density_test,
  X = analysis_sample$margin
)

# base plot
p_density <- density_plot_obj$Estplot +
  theme_clean +
  labs(
    title = "Density of Conservative Victory Margin",
    x = "Conservative victory margin",
    y = "Density"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "black",
    linewidth = 0.4
  ) +
  coord_cartesian(xlim = c(-0.5, 0.5)) +
  theme(
    legend.position = "none"   # remove legend
  )

# force consistent greyscale styling
for (i in seq_along(p_density$layers)) {
  
  geom_class <- class(p_density$layers[[i]]$geom)[1]
  
  # histogram bars
  if (geom_class %in% c("GeomBar", "GeomCol")) {
    p_density$layers[[i]]$aes_params$fill <- "grey60"
    p_density$layers[[i]]$aes_params$colour <- "grey40"
    p_density$layers[[i]]$aes_params$alpha <- 0.3
  }
  
  # density lines
  if (geom_class %in% c("GeomLine", "GeomPath")) {
    p_density$layers[[i]]$aes_params$colour <- "black"
    p_density$layers[[i]]$aes_params$linewidth <- 0.7
  }
  
  # confidence bands
  if (geom_class %in% c("GeomRibbon", "GeomArea")) {
    p_density$layers[[i]]$aes_params$fill <- "grey70"
    p_density$layers[[i]]$aes_params$alpha <- 0.25
    p_density$layers[[i]]$aes_params$colour <- NA
  }
}

# display
p_density

# save
ggsave(
  "output/figures/margin_density.pdf",
  p_density,
  width = 6,
  height = 4
)

# ── 2. Main RD plot ────────────────────────────

p_main <- make_rdplot(
  data = analysis_sample,
  yvar = "d_tax_gewerbe_t2",
  title = "RD Plot: Business Tax Change",
  ylab = "Change in business tax rate, t to t+2",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(-15, 15)
)

ggsave("output/figures/rd_main.pdf", p_main, width = 6, height = 4)

# ── 3. Heterogeneity RD plots ──────────────────

p_unaligned <- make_rdplot(
  data = analysis_hte %>% filter(aligned == 0),
  yvar = "d_tax_gewerbe_t2",
  title = "Council Not Aligned",
  ylab = "Change in business tax rate, t to t+2",
  p = 1,
  xlim = c(-0.35, 0.35),
  ylim = c(-15, 15)
)

p_aligned <- make_rdplot(
  data = analysis_hte %>% filter(aligned == 1),
  yvar = "d_tax_gewerbe_t2",
  title = "Council Aligned",
  ylab = "Change in business tax rate, t to t+2",
  p = 1,
  xlim = c(-0.35, 0.35),
  ylim = c(-15, 15)
)

ggsave(
  "output/figures/rd_heterogeneity_side_by_side.pdf",
  p_unaligned + p_aligned,
  width = 9,
  height = 4
)

# ── 4. Appendix RD plots: covariates and election characteristics ──────────

p_logpop <- make_rdplot(
  analysis_sample,
  "log_pop",
  "Covariate RD Plot: Log Population",
  "Log population",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = NULL
)

p_tax_level <- make_rdplot(
  analysis_sample,
  "tax_gewerbe_t",
  "Covariate RD Plot: Business Tax Level in t",
  "Business tax rate in t",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(350, 400)
)

p_missing_tax <- make_rdplot(
  analysis_sample,
  "missing_tax_t1_or_t2",
  "Covariate RD Plot: Missing Tax Indicator",
  "Missing tax indicator",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(-0.05, 1.05)
)

p_alignment <- make_rdplot(
  analysis_hte,
  "aligned",
  "Covariate RD Plot: Council Alignment",
  "Council aligned",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(-0.05, 1.05)
)

p_runoff <- make_rdplot(
  analysis_sample,
  "has_stichwahl_num",
  "Covariate RD Plot: Runoff Election",
  "Runoff election",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(-0.05, 1.05)
)

p_simultaneous <- make_rdplot(
  analysis_sample %>% filter(!is.na(simultaneous)),
  "simultaneous",
  "Covariate RD Plot: Simultaneous Council Election",
  "Simultaneous mayoral and council election",
  p = 2,
  xlim = c(-0.35, 0.35),
  ylim = c(-0.05, 1.05)
)

appendix_plots <- (
  p_logpop + p_tax_level
) / (
  p_missing_tax + p_alignment
) / (
  p_runoff + p_simultaneous
)

ggsave(
  "output/figures/rd_appendix_covariates.pdf",
  appendix_plots,
  width = 10,
  height = 11
)