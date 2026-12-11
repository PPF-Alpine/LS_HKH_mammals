library(terra)
library(dplyr)
library(ggplot2)

source(here::here("R/00_Config_file.R"))

# answers how tertile classes for different variables (biodiv, hfi, temp velocity ) overlap %


#----------------------------------------------------------#
# tertile rasters
#----------------------------------------------------------#
# Inputs are already classified:
# 1 = Low, 2 = Medium, 3 = High

biodiv_tertiles <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"))

hfi_tertiles <- rast(
  file.path(data_storage_path,"Datasets/hfi/hfi_hkh_tertiles.tif"))

climate_tertiles <- rast(
  file.path(data_storage_path,
    "Datasets/temp_velocity/velocity_temp_tertiles.tif"))

#----------------------------------------------------------#
# combine rasters
#----------------------------------------------------------#

# Stop if rasters differ in CRS, extent, resolution, or grid
compareGeom(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles,
  stopOnError = TRUE
)

layers <- c(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "climate_velocity")

#----------------------------------------------------------#
# extract cells with data for all three variables
#----------------------------------------------------------#

class_df <- as.data.frame(
  layers,
  na.rm = TRUE)

# Check that all values represent valid tertile classes
stopifnot(
  nrow(class_df) > 0,
  all(as.matrix(class_df) %in% 1:3))

# All percentages below refer to this shared set of cells

#----------------------------------------------------------#
# combine and summarise all tertile combinations
#----------------------------------------------------------#

combo_summary <- class_df |>
  mutate(
    across(
      everything(),
      ~ factor(
        .x,
        levels = c(1, 2, 3),
        labels = c("Low", "Medium", "High")))) |>
  count(
    biodiversity,
    hfi,
    climate_velocity,
    name = "n_cells",
    .drop = FALSE) |>
  mutate(
    pct_cells = 100 * n_cells / sum(n_cells),
    combination = paste0(
      "Biodiversity: ", biodiversity,
      " | HFI: ", hfi,
      " | Temperature velocity: ", climate_velocity),
    combination = forcats::fct_reorder(
      combination,
      pct_cells))

#----------------------------------------------------------#
#  overlap of tertile classes
#----------------------------------------------------------#

p_combo <- ggplot(
  combo_summary,
  aes(x = combination, y = pct_cells)
) +
  geom_col(
    fill = "grey50",
    colour = "black",
    linewidth = 0.1
  ) +
  coord_flip() +
  labs(
    x = NULL,
    y = "% of analysed cells",
    title = "Overlap of biodiversity importance and global change drivers"
  ) +
  theme_bw() +
  theme(
    axis.text.y = element_text(size = 10),
    axis.text.x = element_text(size = 11),
    plot.title = element_text(size = 14, face = "bold")
  )

print(p_combo)

#----------------------------------------------------------#
# overlap of high hfi/temp veloc within high biodiversity importance cells
#----------------------------------------------------------#
# cells in the highest biodiversity tertile

high_biodiv_summary <- class_df |>
  filter(biodiversity == 3) |>
  summarise(
    n_high_biodiv = n(),
    
    n_high_hfi = sum(hfi == 3),
    pct_high_hfi = 100 * mean(hfi == 3),
    
    n_high_climate = sum(climate_velocity == 3),
    pct_high_climate = 100 * mean(climate_velocity == 3),
    
    n_high_both = sum(
      hfi == 3 & climate_velocity == 3
    ),
    pct_high_both = 100 * mean(
      hfi == 3 & climate_velocity == 3))

print(high_biodiv_summary)

#----------------------------------------------------------#
# Overlap of high HFI and high temperature velocity
#----------------------------------------------------------#
# Denominator: all cells with data for all three variables

all_cells_summary <- class_df |>
  summarise(
    n_total = n(),
    n_high_both = sum(
      hfi == 3 & climate_velocity == 3
    ),
    pct_high_both = 100 * mean(
      hfi == 3 & climate_velocity == 3))

print(all_cells_summary)

#----------------------------------------------------------#
#  cells in the highest tertile of all three variables --> SUPPL ?? 
#----------------------------------------------------------#

#  cells with data for all three variables
valid_cells <- !is.na(biodiv_tertiles) &
  !is.na(hfi_tertiles) &
  !is.na(climate_tertiles)

# 1 = all three variables are high
# 0 = other analysed cells
# NA = missing data for at least one variable
all_three_high <- ifel(
  valid_cells,
  (biodiv_tertiles == 3) &
    (hfi_tertiles == 3) &
    (climate_tertiles == 3),
  NA)

names(all_three_high) <- "all_three_high"

plot(
  all_three_high,
  col = c("grey90", "#D95F02"),
  breaks = c(-0.5, 0.5, 1.5),
  type = "classes",
  levels = c("Other analysed cells", "All three high"),
  main = "High biodiversity importance, HFI and temperature velocity",
  axes = TRUE
)
