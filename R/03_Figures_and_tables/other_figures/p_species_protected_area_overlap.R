# Load configuration file
source(here::here("R/00_Config_file_HKH.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

sp_pa<-readxl::read_xlsx(paste0(data_storage_path, "Output/pa/species_ALL_protected_area_overlap.xlsx"))|>
  select(species,protected_overlap_pct)




library(ggbeeswarm)

ggplot(
  sp_pa,
  aes(
    x = "",
    y = protected_overlap_pct
  )
) +
  geom_quasirandom(
    width = 0.15,
    alpha = 0.6,
    size = 2,
    colour = "#be64ac"
  ) +
  geom_violin(
    width = 0.1,
    fill = NA,          # transparent
    colour = "black",
    linewidth = 0.4
  ) +
  theme_bw() +
  labs(
    y = "Protected range overlap (%)",
    x = NULL
  )





ggplot(
  sp_pa,
  aes(x = protected_overlap_pct)
) +
  geom_histogram(
    bins = 30,
    fill = "#be64ac",
    colour = "white"
  ) +
  geom_vline(
    xintercept = median(sp_pa$protected_overlap_pct, na.rm = TRUE),
    linetype = 2
  ) +
  theme_bw()
