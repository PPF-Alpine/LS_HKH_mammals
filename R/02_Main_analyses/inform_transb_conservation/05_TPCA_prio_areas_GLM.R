# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file.R"))


biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"))

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/temp_velocity/velocity_temp_tertiles.tif"))

hfi <- rast(file.path(data_storage_path, "Datasets/hfi/hfi_hkh_tertiles.tif"))

layers <- c(
  biodiv_imp,
  hfi,
  clim_velocity_temp)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity")
pa <- st_read(
  file.path(
    data_storage_path,
    "Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp"),quiet = TRUE)


# Load the 10 km border buffers
border_segments <- sf::st_read(
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_10_GADM.shp"),
  quiet = TRUE) |>
  sf::st_transform(sf::st_crs(terra::crs(layers)))

segment_buffers_v <- terra::vect(border_segments)

# Extract the three tertiles and the raster cell number
vals <- terra::extract(
  layers,
  segment_buffers_v,
  cells = TRUE,
  touches = FALSE,
  small = FALSE)

head(vals)
#  cells where centres fall within any protected or conserved area
pca_vector <- terra::project(
  terra::vect(pa),
  terra::crs(layers))

pca_raster <- terra::rasterize(
  pca_vector,
  layers[[1]],
  field = 1,
  background = 0,
  touches = FALSE)


pca_values <- terra::values(pca_raster, mat = FALSE)
tertile_labels <- c("Low", "Medium", "High")

# keep the border segment of each cell: extract() numbers the buffers in
#   its ID column, and cells of one segment share their protection status
#   (the random effect of the model below)
border_pa_cells <- vals |>
  filter(if_all(c(biodiversity, hfi, clim_velocity), ~ .x %in% 1:3)) |>
  distinct(cell, .keep_all = TRUE) |>
  mutate(
    seg_id = border_segments[["seg_id"]][ID],
    protected = pca_values[cell],
    across(
      c(biodiversity, hfi, clim_velocity),
      ~ factor(.x, levels = 1:3, labels = tertile_labels)))

#  coverage for each tertile combo within high-biodiversity areas
coverage_high_biodiv <- border_pa_cells |>
  filter(biodiversity == "High") |>
  summarise(
    n_cells = n(),
    n_protected = sum(protected),
    pct_protected = 100 * mean(protected),
    .by = c(hfi, clim_velocity)) |>
  arrange(hfi, clim_velocity)

coverage_high_biodiv

# model protection across all border cells: a mixed model with a random
#   intercept per border segment, because neighbouring cells share their
#   protection status (a GLM on cells treats them as independent and gives
#   far too small standard errors). All predictors are categorical, so the
#   cells are summarised as counts of protected and unprotected cells per
#   segment and tertile combination. The beta-binomial family allows the
#   cells of one count, which lie next to each other, to be protected
#   together.
data_counts <- border_pa_cells |>
  summarise(
    n_protected = sum(protected),
    n_unprotected = sum(1 - protected),
    .by = c(seg_id, biodiversity, hfi, clim_velocity))

m_pa_glmm <- glmmTMB::glmmTMB(
  formula = cbind(n_protected, n_unprotected) ~
    biodiversity + hfi * clim_velocity + (1 | seg_id),
  family = glmmTMB::betabinomial(link = "logit"),
  data = data_counts)

summary(m_pa_glmm)

# odds ratios of the contrasts in the Results, with 95% CIs: high (and
#   medium) versus low footprint at each velocity tertile, the same for
#   velocity, and biodiversity (additive, so one odds ratio)
table_or_hfi <- emmeans::emmeans(
  object = m_pa_glmm,
  specs = ~ hfi | clim_velocity) |>
  emmeans::contrast(method = "trt.vs.ctrl", adjust = "none") |>
  summary(infer = TRUE, type = "response")

table_or_velocity <- emmeans::emmeans(
  object = m_pa_glmm,
  specs = ~ clim_velocity | hfi) |>
  emmeans::contrast(method = "trt.vs.ctrl", adjust = "none") |>
  summary(infer = TRUE, type = "response")

table_or_biodiversity <- emmeans::emmeans(
  object = m_pa_glmm,
  specs = ~ biodiversity) |>
  emmeans::contrast(method = "trt.vs.ctrl", adjust = "none") |>
  summary(infer = TRUE, type = "response")

table_or_hfi
table_or_velocity
table_or_biodiversity

# Predicted share of protected cells for every tertile combination, with
#   95% CIs computed on the logit scale and back-transformed; for a
#   typical segment (random intercept 0)
pred_pa <- emmeans::emmeans(
  object = m_pa_glmm,
  specs = ~ biodiversity + hfi + clim_velocity,
  type = "response") |>
  tibble::as_tibble() |>
  mutate(
    pct_protected = 100 * prob,
    lower = 100 * asymp.LCL,
    upper = 100 * asymp.UCL)

dodge <- position_dodge(width = 0.3)

p_pa <- ggplot(
  pred_pa,
  aes(
    x = clim_velocity,
    y = pct_protected,
    colour = biodiversity,
    group = biodiversity)) +
  geom_line(position = dodge, linewidth = 0.65) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    position = dodge,
    width = 0.12,
    linewidth = 0.45) +
  geom_point(position = dodge, size = 2.6) +
  facet_wrap(
    ~ hfi,
    nrow = 1,
    labeller = as_labeller(c(
      Low = "Low hfi",
      Medium = "Medium hfi",
      High = "High hfi"))) +
  scale_colour_manual(
    values = c(Low = "#297A8A", Medium = "#64748B", High = "#24205C")) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    x = "temp velocity tertile",
    y = "pred probability of protection",
    colour = "Biodiversity") +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"))

p_pa


#----------------------------------------------------------#
# model comparison and checks
#----------------------------------------------------------#

# Does the model need each term? AIC of the mixed model without it,
#   minus the AIC of the full model (glmmTMB fits by maximum likelihood,
#   so the AIC are comparable). Negative: the simpler model is better.
formula_full <-
  cbind(n_protected, n_unprotected) ~
  biodiversity + hfi * clim_velocity + (1 | seg_id)

list_formulas <-
  list(
    full = formula_full,
    no_interaction = stats::update(formula_full, . ~ . - hfi:clim_velocity),
    no_biodiversity = stats::update(formula_full, . ~ . - biodiversity),
    no_hfi = stats::update(formula_full, . ~ . - hfi - hfi:clim_velocity),
    no_velocity = stats::update(
      formula_full,
      . ~ . - clim_velocity - hfi:clim_velocity
    ),
    null = stats::update(formula_full, . ~ 1 + (1 | seg_id))
  )

list_mod_glmm <-
  purrr::map(
    .x = list_formulas,
    .f = ~ glmmTMB::glmmTMB(
      formula = .x,
      family = glmmTMB::betabinomial(link = "logit"),
      data = data_counts
    )
  )

table_aic <-
  tibble::tibble(
    model = names(list_formulas),
    aic = purrr::map_dbl(.x = list_mod_glmm, .f = stats::AIC)
  ) |>
  dplyr::mutate(
    delta_aic = aic - aic[model == "full"]
  )

table_aic

# Model checks with {performance} (easystats), which simulates the
#   residuals of a mixed model with {DHARMa}. The seed makes the
#   simulations, and so the tests, the same in every run.
set.seed(900723)

# The standard checks in one figure: posterior predictive check,
#   variance, collinearity, residuals and random effects
performance::check_model(m_pa_glmm)

# Uniform simulated residuals, no overdispersion (ratio near 1) and no
#   singular fit
performance::check_residuals(m_pa_glmm)
performance::check_overdispersion(m_pa_glmm)
performance::check_singularity(m_pa_glmm)

# Variation explained by the tertiles alone (marginal R2) and together
#   with the segments (conditional R2)
performance::r2_nakagawa(m_pa_glmm)

# Outliers, with DHARMa directly
res_glmm <-
  DHARMa::simulateResiduals(fittedModel = m_pa_glmm, n = 1000)

DHARMa::testOutliers(res_glmm, type = "bootstrap")

# Spatial autocorrelation between segments: the residuals summed per
#   segment, tested against the centroids of the segments (in the order
#   of the segment levels, which DHARMa uses)
res_segment <-
  DHARMa::recalculateResiduals(res_glmm, group = data_counts[["seg_id"]])

vec_segments <-
  levels(factor(data_counts[["seg_id"]]))

mat_centroids <-
  border_segments |>
  sf::st_make_valid() |>
  sf::st_centroid() |>
  sf::st_coordinates()

mat_centroids_used <-
  mat_centroids[
    match(vec_segments, as.character(border_segments[["seg_id"]])),
  ]

DHARMa::testSpatialAutocorrelation(
  simulationOutput = res_segment,
  x = mat_centroids_used[, "X"],
  y = mat_centroids_used[, "Y"]
)

# The binomial version of the same model fails these checks: its
#   residuals are far from uniform, and its AIC is much higher
m_pa_glmm_binomial <-
  stats::update(m_pa_glmm, family = stats::binomial(link = "logit"))

performance::check_residuals(m_pa_glmm_binomial)

stats::AIC(m_pa_glmm_binomial, m_pa_glmm)


#----------------------------------------------------------#
# save model, odds ratios, predictions and AIC comparison
#----------------------------------------------------------#

out_dir_glmm <- file.path(data_storage_path, "Output/protection_glmm")

dir.create(out_dir_glmm, recursive = TRUE, showWarnings = FALSE)

saveRDS(m_pa_glmm, file.path(out_dir_glmm, "m_pa_glmm.rds"))

# one table of all odds ratios of the Results, with 95% CIs
table_or_all <- bind_rows(
  hfi = tibble::as_tibble(table_or_hfi),
  velocity = tibble::as_tibble(table_or_velocity),
  biodiversity = tibble::as_tibble(table_or_biodiversity),
  .id = "term")

readr::write_csv(
  table_or_all,
  file.path(out_dir_glmm, "odds_ratios_glmm.csv"))

readr::write_csv(
  pred_pa,
  file.path(out_dir_glmm, "predictions_glmm.csv"))

readr::write_csv(
  table_aic,
  file.path(out_dir_glmm, "aic_comparison_glmm.csv"))
