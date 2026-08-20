library(terra)
library(sf)
library(dplyr)
library(units)
library(ggplot2)
library(patchwork)

source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/climate_shift/clim_velocity/clim_velocity_temp_capped.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif")
)

#----------------------------------------------------------#
# resample 
#----------------------------------------------------------#
template <- clim_velocity_temp

biodiv_rs <- crop(biodiv_imp, template)
biodiv_rs <- resample(biodiv_rs, template, method = "bilinear")

hfi_rs <- crop(hfi, template)
hfi_rs <- resample(hfi_rs, template, method = "bilinear")

template[!is.na(template)] <- 1

hfi_rs[is.na(hfi_rs)] <- 0
hfi_rs <- mask(hfi_rs, template)

layers <- c(
  biodiv_rs,
  hfi_rs,
  clim_velocity_temp
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)


#----------------------------------------------------------#
# classify into low medium and high 
#----------------------------------------------------------#
biodiv_class  <- classify_raster_3(biodiv_rs)
climate_class <- classify_raster_3(clim_velocity_temp)
hfi_class     <- classify_raster_3(hfi_rs)

plot(biodiv_class)


class_df <- as.data.frame(
  c(biodiv_class, climate_class, hfi_class),
  na.rm = TRUE
)

names(class_df) <- c(
  "biodiv_class",
  "climate_class",
  "hfi_class"
)

combo_summary <- class_df |>
  mutate(
    biodiv_class = factor(biodiv_class, levels = c(1, 2, 3), labels = c("Low", "Medium", "High")),
    climate_class = factor(climate_class, levels = c(1, 2, 3), labels = c("Low", "Medium", "High")),
    hfi_class = factor(hfi_class, levels = c(1, 2, 3), labels = c("Low", "Medium", "High")),
    combo = paste0("Biodiv: ", biodiv_class,
                   " | Climate: ", climate_class,
                   " | HFI: ", hfi_class)
  ) |>
  count(combo, name = "n_cells") |>
  mutate(
    prop = 100 * n_cells / sum(n_cells),
    combo = forcats::fct_reorder(combo, prop)
  )

p_combo <- ggplot(combo_summary, aes(x = combo, y = prop)) +
  geom_col(color = "black", linewidth = 0.1) +
  coord_flip() +
  labs(
    x = NULL,
    y = "% of cells",
    title = "Overlap of biodiversity importance, climate velocity, and human footprint classes"
  ) +
  theme_bw() +
  theme(
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 11),
    plot.title = element_text(size = 14, face = "bold")
  )

p_combo

## how much high biodiverstiy cells fall in high hfi tertile and high velocity tertile: 
# high biodiversity importance cells only
high_biodiv <- class_df |>
  dplyr::filter(biodiv_class == 3)

# total number of high biodiversity cells
n_high_biodiv <- nrow(high_biodiv)

# % also in high HFI tertile
pct_high_hfi <- high_biodiv |>
  summarise(
    pct = mean(hfi_class == 3) * 100
  )

# % also in high climate velocity tertile
pct_high_climate <- high_biodiv |>
  summarise(
    pct = mean(climate_class == 3) * 100
  )

pct_high_hfi
pct_high_climate

high_biodiv |>
  summarise(
    n_high_biodiv = n(),
    
    n_high_hfi = sum(hfi_class == 3),
    pct_high_hfi = mean(hfi_class == 3) * 100,
    
    n_high_climate = sum(climate_class == 3),
    pct_high_climate = mean(climate_class == 3) * 100,
    
    n_high_both = sum(hfi_class == 3 & climate_class == 3),
    pct_high_both = mean(hfi_class == 3 & climate_class == 3) * 100
  )

class_df |>
  summarise(
    n_total = n(),
    n_high_both = sum(climate_class == 3 & hfi_class == 3),
    pct_high_both = mean(climate_class == 3 & hfi_class == 3) * 100
  )
