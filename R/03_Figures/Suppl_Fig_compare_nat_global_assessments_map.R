# pkgs
library(terra)        # you already use this
library(tidyterra)    # ggplot geoms for terra rasters
library(ggplot2)
library(patchwork)    # to arrange plots

#---------------------------------------------#
# Step 1: list files
#---------------------------------------------#
source(here::here("R/00_Config_file_HKH.R"))


threatened<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/global_threathened_species_richness.tif"))
threatened_nat<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/national_threathened_species_richness.tif"))

lims <- range(
  values(threatened),
  values(threatened_nat),
  na.rm = TRUE
)

p_global <- ggplot() +
  geom_spatraster(data = threatened) +
  scale_fill_viridis_c(
    name = "Threatened species\nrichness",
    option = "inferno",
    direction = -1,
    limits = lims,
    na.value = NA
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5,size=14),
    legend.text = element_text(size = 14),
    legend.position = "right"
  ) +
  ggtitle("Global")

p_national <- ggplot() +
  geom_spatraster(data = threatened_nat) +
  scale_fill_viridis_c(
    name = "Threatened species\nrichness",
    option = "inferno",
    direction = -1,
    limits = lims,
    na.value = NA
  ) +
  theme_minimal(base_size = 10) +
  theme(
    axis.title = element_blank(),
    axis.text = element_blank(),
    panel.grid = element_blank(),
    legend.text = element_text(size = 14),
    plot.title = element_text(hjust = 0.5,size=14),
    legend.position = "right"
  ) +
  ggtitle("National")


panel_theme <- theme(
  plot.tag = element_text(size = 30),
  legend.position = "right",
  legend.text = element_text(size = 14),
  legend.title = element_text(size = 14)
)

comb <- (
  (p_global + labs(tag = "A") + panel_theme) |
    (p_national + labs(tag = "B") + panel_theme)
) +
  plot_layout(guides = "collect") +
  plot_annotation(theme = theme(legend.position = "right"))

comb


ggsave(
  paste0(data_storage_path, "MS_FIG_TABL/Figures/Suppl_threatened_species_richness.png"),
  plot = comb,
  width = 32,
  height = 16,
  units = "cm"
)


