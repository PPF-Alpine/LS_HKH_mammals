
# Load configuration file
source(here::here("R/00_Config_file.R"))

library(ggplot2)

hkh <- sf::st_read(
  file.path(data_storage_path, "Datasets/HKH_boundary/HKH_boundary.shp"),
  quiet = TRUE
)

out_fig_dir <- file.path(data_storage_path, "MS_FIG_TABL/Figures/pre_inkscape")
dir.create(out_fig_dir, recursive = TRUE, showWarnings = FALSE)

hkh_plot <- ggplot(hkh) +
  geom_sf(fill = NA, colour = "grey", linewidth = 0.4) +
  theme_void()

x11()
plot(hkh_plot)

ggsave(
  filename = file.path(out_fig_dir, "FIG_01_hkh.svg"),
  plot = hkh_plot,
  width = 12,
  height = 12,
  units = "in",
  bg = "transparent"
)
