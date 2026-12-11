
library(terra)
library(sf)
library(sf)
library(dplyr)
library(units)
library(plotly)

# Load configuration file
source(here::here("R/00_Config_file_HKH.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

pa_stats <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/ALL_HKH_pas_wdpa_pa_stats.gpkg")

biodiv_min <- 0
biodiv_max <- 0.8

hfi_min <- 0
hfi_max <- 5755

climvel_min <- 0
climvel_max <- 3.9
#----------------------------------------------------------#
# 02 PLOT
#----------------------------------------------------------#
pa_plot_df <- pa_stats |>
  st_drop_geometry() |>
  filter(
    !is.na(biodiversity_median),
    !is.na(hfi_median))

plot_ly(data = pa_plot_df,
  x = ~biodiversity_median,
  y = ~hfi_median,
  type = "scatter",
  mode = "markers",
  color = ~transb,
  colors = c("no" = "grey90", "yes" = "#b8d6be"),
  text = ~NAME,
  hovertemplate = paste(
    "<b>%{text}</b><br>",
    "Biodiv imp median: %{x}<br>",
    "HFI median: %{y}",
    "<extra></extra>")) |>
  layout(xaxis = list(title = "Median biodiversity importance"),
    yaxis = list(title = "Median HFI"))

# static 
p <- ggplot(pa_plot_df,
  aes(x = biodiversity_median,
    y = hfi_median)) +
   geom_point(
    aes(shape = transb,size = transb,fill = transb ),
    colour = "black",
    stroke = 0.7,
    alpha = 0.9 ) +
  scale_shape_manual(
    values = c("no" = 21,   # circle
      "yes" = 24),
    name = "transb") +
  scale_size_manual(values = c(
      "no" = 2.8,
      "yes" = 4),guide = "none") +
  scale_fill_manual(
    values = c(
      "no" = "grey90",
      "yes" = "#b8d6be"),
    name = "transb") +labs(
    x = "Median biodiversity importance",
    y = "Median HFI") +
  coord_cartesian(
    xlim = c(biodiv_min, biodiv_max),
    ylim = c(hfi_min, hfi_max)
  )+
  theme_bw() +
theme(panel.grid = element_blank(),
    
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 14),
    
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14))

p
#----------------------------------------------------------#
# same for clim veloc
#----------------------------------------------------------#


pa_plot_df_2 <- pa_stats |>
  st_drop_geometry() |>
  filter(
    !is.na(biodiversity_median),
    !is.na(clim_velocity_median),
    !is.na(transb))

plot_ly(data = pa_plot_df_2,
        x = ~biodiversity_median,
        y = ~clim_velocity_median,
        type = "scatter",
        mode = "markers",
        color = ~transb,
        colors = c("no" = "grey90", "yes" = "#b8d6be"),
        text = ~NAME,
        hovertemplate = paste(
          "<b>%{text}</b><br>",
          "Biodiv imp median: %{x}<br>",
          "HFI median: %{y}",
          "<extra></extra>")) |>
  layout(xaxis = list(title = "Median biodiversity importance"),
         yaxis = list(title = "Median clim velocity"))

# static 
p_2 <- ggplot(pa_plot_df_2,
            aes(x = biodiversity_median,
                y = clim_velocity_median)) +
  geom_point(
    aes(shape = transb,size = transb,fill = transb ),
    colour = "black",
    stroke = 0.7,
    alpha = 0.9 ) +
  scale_shape_manual(
    values = c("no" = 21,   # circle
               "yes" = 24),
    name = "transb") +
  scale_size_manual(values = c(
    "no" = 2.8,
    "yes" = 4),guide = "none") +
  scale_fill_manual(
    values = c(
      "no" = "grey90",
      "yes" = "#b8d6be"),
    name = "transb") +labs(
      x = "Median biodiversity importance",
      y = "Median clim velocity") +
  coord_cartesian(
    xlim = c(biodiv_min, biodiv_max),
    ylim = c(climvel_min, climvel_max)
  )+
  theme_bw() +
  theme(panel.grid = element_blank(),
        
        legend.title = element_text(size = 14),
        legend.text = element_text(size = 14),
        
        axis.title = element_text(size = 16),
        axis.text = element_text(size = 14))

p_2

library(patchwork)

combined_all <- (p + p_2) +
  plot_layout(guides = "collect") +
  theme(legend.position = "right",
        legend.title = "border region")

combined_all

#----------------------------------------------------------#
# save plots 
#----------------------------------------------------------#
ggsave(
  filename = file.path(data_storage_path, "Output/pa/ALL_biodiv_clim_hfi_paplot.png"),
  plot = combined_all,
  width = 12,
  height = 7,
  dpi = 300
)

#----------------------------------------------------------#
# test differences  
#----------------------------------------------------------#
wilcox.test(biodiversity_median ~ transb, data = pa_plot_df)

wilcox.test(hfi_median ~ transb, data = pa_plot_df)

wilcox.test(clim_velocity_median ~ transb, data = pa_plot_df)

pa_plot_df |>
  group_by(transb) |>
  summarise(
    n = n(),
    median = median(clim_velocity_median),
    mean = mean(clim_velocity_median)
  )

pa_plot_df |>
  group_by(transb) |>
  summarise(
    n = n(),
    median = median(biodiversity_median),
    mean = mean(biodiversity_median)
  )

pa_plot_df |>
  group_by(transb) |>
  summarise(
    n = n(),
    median = median(hfi_median),
    mean = mean(hfi_median)
  )


#----------------------------------------------------------#
# do the same but in boxplot comparison 
#----------------------------------------------------------#
library(sf)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

pa_plot_df_box <- pa_stats |>
  st_drop_geometry() |>
  filter(!is.na(transb)) |>
  mutate(
    transb = factor(transb, levels = c("no", "yes"),
                    labels = c("Non-border PA", "Border PA"))
  )

# Biodiversity importance
p_biodiv <- ggplot(pa_plot_df_box,
                   aes(x = transb,
                       y = biodiversity_median,
                       fill = transb)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.9) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.8, shape = 21, colour = "black") +
  scale_fill_manual(values = c("Non-border PA" = "grey90",
                               "Border PA" = "#b8d6be")) +
  coord_cartesian(ylim = c(biodiv_min, biodiv_max)) +
  labs(x = NULL, y = "Median biodiversity importance") +
  theme_bw() +
  theme(panel.grid = element_blank(),
        legend.position = "none",
        axis.title = element_text(size = 16),
        axis.text = element_text(size = 14))

# HFI
p_hfi_box <- ggplot(pa_plot_df_box |> filter(!is.na(hfi_median)),
                    aes(x = transb,
                        y = hfi_median,
                        fill = transb)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.9) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.8, shape = 21, colour = "black") +
  scale_fill_manual(values = c("Non-border PA" = "grey90",
                               "Border PA" = "#b8d6be")) +
  coord_cartesian(ylim = c(hfi_min, hfi_max)) +
  labs(x = NULL, y = "Median HFI") +
  theme_bw() +
  theme(panel.grid = element_blank(),
        legend.position = "none",
        axis.title = element_text(size = 16),
        axis.text = element_text(size = 14))

# Climate velocity
p_clim_box <- ggplot(pa_plot_df_box |> filter(!is.na(clim_velocity_median)),
                     aes(x = transb,
                         y = clim_velocity_median,
                         fill = transb)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.9) +
  geom_jitter(width = 0.15, size = 1.5, alpha = 0.8, shape = 21, colour = "black") +
  scale_fill_manual(values = c("Non-border PA" = "grey90",
                               "Border PA" = "#b8d6be")) +
  coord_cartesian(ylim = c(climvel_min, climvel_max)) +
  labs(x = NULL, y = "Median climate velocity") +
  theme_bw() +
  theme(panel.grid = element_blank(),
        legend.position = "none",
        axis.title = element_text(size = 16),
        axis.text = element_text(size = 14))

combined_boxplots <- p_biodiv + p_hfi_box + p_clim_box

combined_boxplots

#----------------------------------------------------------#
# save plots 
#----------------------------------------------------------#
ggsave(
  filename = file.path(data_storage_path, "Output/pa/ALL_biodiv_clim_hfi_boxplots.png"),
  plot = combined_boxplots,
  width = 12,
  height = 7,
  dpi = 300
)
