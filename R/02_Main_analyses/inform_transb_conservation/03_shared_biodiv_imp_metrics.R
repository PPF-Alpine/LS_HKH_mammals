# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file_HKH.R"))

#---------------------------------------------#
# load raster files
#---------------------------------------------#

species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/scaled_elev_01.tif"))
smallest_range <-rast(paste0(data_storage_path, "Output/biodiv_dimensions/scaled_geo_log_01.tif"))
HKH_only<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/scaled_hkh_01.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/scaled_uniq_01.tif"))
threatened <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/scaled_thr_01.tif"))

biodiv_tertiles <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_tertiles.tif")
)

metrics_rast <- c(
  threatened,
  smallest_range,
  HKH_only,
  uniqueness
)

names(metrics_rast) <- c(
  "threatened_richness",
  "geo_range",
  "hkh_endemism",
  "uniqueness"
)

#----------------------------------------------------------#
#get border   
#----------------------------------------------------------#
# border segments
border_segments <- sf::st_read(
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_10_GADM.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

plot(border_segments$geometry)


#----------------------------------------------------------#
# rasterize border   
#----------------------------------------------------------#

# overlapping buffers still assign each cell only once
# touches = FALSE 
border_mask <- rasterize(
  vect(border_segments),
  template,
  field = 1,
  background = 0,
  touches = FALSE
)

# Restrict to the HKH 
border_mask <- mask(border_mask, template)
names(border_mask) <- "border"

#----------------------------------------------------------#
# calculate % of border cells in the highest biodiv tertile
#----------------------------------------------------------#

tertile_data <- as.data.frame(
  c(biodiv_tertiles, border_mask),
  na.rm = TRUE
)

names(tertile_data) <- c("biodiversity", "border")


border_tertile_summary <- tertile_data |>
  filter(border == 1) |>
  summarise(
    n_border_cells = n(),
    n_high_biodiv_cells = sum(biodiversity == 3),
    pct_high_biodiv_cells =
      100 * n_high_biodiv_cells / n_border_cells
  )

border_tertile_summary

# extract for mutually exclusive areas
# Extract values for mutually exclusive border/non-border areas
names(border_mask) <- "border"

metrics_df <- as.data.frame(
  c(metrics_rast, border_mask),
  cells = TRUE,
  na.rm = FALSE
) |>
  filter(!is.na(border)) |>
  mutate(
    region = if_else(
      border == 1,
      "Border",
      "Non-border"
    )
  ) |>
  select(-border) |>
  pivot_longer(
    cols = all_of(names(metrics_rast)),
    names_to = "variable",
    values_to = "value"
  ) |>
  filter(is.finite(value))


# summary
descriptive_summary <- metrics_df |>
  group_by(variable, region) |>
  summarise(
    n_cells = n(),
    median = median(value),
    q25 = quantile(value, 0.25, names = FALSE),
    q75 = quantile(value, 0.75, names = FALSE),
    .groups = "drop"
  )

median_comparison <- descriptive_summary |>
  select(variable, region, median) |>
  pivot_wider(
    names_from = region,
    values_from = median,
    names_prefix = "median_"
  ) |>
  rename(
    median_border = median_Border,
    median_nonborder = `median_Non-border`
  ) |>
  mutate(
    median_difference = median_border - median_nonborder,
    border_median_higher = median_difference > 0
  )

#----------------------------------------------------------#
#  Wilcoxon tests
#----------------------------------------------------------#
# 10,000 cells per metric.

set.seed(123)

sample_size <- 10000L

test_sample <- metrics_df |>
  group_by(variable, region) |>
  group_modify(
    ~ slice_sample(
      .x,
      n = min(sample_size, nrow(.x))
    )
  ) |>
  ungroup()

test_sample |>
  count(variable, region)

#----------------------------------------------------------#
# Wilcoxon tests and effect sizes
#----------------------------------------------------------#
# Two-sided independent-sample tests.
# coin supplies the standardised Z statistic used for r.
# Requires the coin package.

test_results <- test_sample |>
  group_by(variable) |>
  group_modify(~ {
    
    dat <- .x |>
      mutate(
        region = factor(
          region,
          levels = c("Non-border", "Border")
        )
      )
    
    n_border <- sum(dat$region == "Border")
    n_nonborder <- sum(dat$region == "Non-border")
    
    stopifnot(n_border > 0, n_nonborder > 0)
    
    if (n_distinct(dat$value) == 1L) {
      return(tibble(
        n_border = n_border,
        n_nonborder = n_nonborder,
        p = 1,
        r = 0
      ))
    }
    
    test <- coin::wilcox_test(
      value ~ region,
      data = dat,
      alternative = "two.sided",
      distribution = "asymptotic"
    )
    
    z <- as.numeric(
      coin::statistic(test, type = "standardized")
    )
    
    tibble(
      n_border = n_border,
      n_nonborder = n_nonborder,
      p = as.numeric(coin::pvalue(test)),
      r = abs(z) / sqrt(nrow(dat))
    )
  }) |>
  ungroup() |>
  mutate(
    # Correction across the five metric tests
    p_adj = p.adjust(p, method = "BH"),
    significant = p_adj < 0.05
  )

#----------------------------------------------------------#
# results 
#----------------------------------------------------------#

results <- median_comparison |>
  left_join(test_results, by = "variable") |>
  select(
    variable,
    median_border,
    median_nonborder,
    median_difference,
    border_median_higher,
    n_border,
    n_nonborder,
    p,
    p_adj,
    significant,
    r
  )

print(results, width = Inf)

#----------------------------------------------------------#
# Prepare plotting labels and order
#----------------------------------------------------------#

plot_df <- test_sample |>
  mutate(
    region = factor(
      region,
      levels = c("Non-border", "Border"),
      labels = c("Non-border region", "Border region")
    ),
    variable = factor(
      variable,
      levels = c(
        "threatened_richness",
        "geo_range",
        "hkh_endemism",
        "uniqueness"
      ),
      labels = c(
        "Threatened species richness",
        "Geographic range restriction",
        "HKH endemism",
        "Uniqueness"
      )
    )
  )

cols <- c(
  "Non-border region" = "#FDE725",
  "Border region" = "#21918C"
)

#----------------------------------------------------------#
# Violin plots with boxplots and medians
#----------------------------------------------------------#

p_metrics <- ggplot(
  plot_df,
  aes(x = region, y = value, fill = region)
) +
  geom_violin(
    alpha = 0.8,
    trim = TRUE,
    colour = NA
  ) +
  geom_boxplot(
    aes(colour = region),
    width = 0.15,
    outlier.shape = NA,
    fill = "white"
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "black"
  ) +
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~ variable,
    scales = "free_y",
    ncol = 2
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 11),
    strip.text = element_text(size = 12),
    strip.background = element_rect(
      fill = "grey95",
      colour = "grey70"
    )
  ) +
  labs(
    x = NULL,
    y = "Scaled metric value (0–1)"
  )

p_metrics
