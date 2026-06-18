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
    option = "inferno",
    direction=-1,
    limits = lims,
    na.value = NA,
    guide = guide_colorbar(title = NULL)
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
    option = "inferno",
    direction=-1,
    limits = lims,
    na.value = NA,
    guide = guide_colorbar(title = NULL)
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


comb <- (p_global | p_national) +
  plot_layout(guides = "collect") +
  plot_annotation(
    tag_levels = "A",
    theme = theme(
      plot.tag = element_text(size = 32)
    )
  ) +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14)
  )

comb
# save
ggsave(
  filename = paste0(data_storage_path, "Output/threat_assessments/glob_nat_assessments.png"),
  plot = comb,
  width = 14,
  height = 5,
  dpi = 300
)
