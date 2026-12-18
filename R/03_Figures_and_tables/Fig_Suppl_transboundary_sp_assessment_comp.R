# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))




# check out e.g.,  different assessments across different countries

# load transboundary species df 
border_species_assessments <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_RL_assessments.xlsx")
) 

#---------------------------------------------#
# arrange data  
#---------------------------------------------#


plot_bar <- border_species_assessments |>
  count(pair_id, assessment_case) |>
  group_by(pair_id) |>
  mutate(prop = n / sum(n))|>
  mutate(
    assessment_case = factor(
      assessment_case,
      levels = c(
        "Neither assessed",
        "country A assessed",
        "country B assessed",
        "Different category",
        "Same category"
      )
    )
  )


#---------------------------------------------#
# plot 
#---------------------------------------------#

nat_ass <- ggplot(
  plot_bar,
  aes(
    x = reorder(pair_id, n),
    y = n,
    fill = assessment_case
  )
) +
  geom_col(width = 0.85, colour = "black", linewidth = 0.1) +
  scale_fill_manual(
    values = c(
      "Same category"      = "#E0E0E0",
      "Different category" = "#C4512D",
      "country A assessed" = "#3678A8",
      "country B assessed" = "#AB89BD",
      "Neither assessed"   = "#E6D4AE"
    ),
    breaks = c(
      "Same category",
      "Different category",
      "country A assessed",
      "country B assessed",
      "Neither assessed"
    )
  ) +
  labs(
    x = NULL,
    y = "Transboundary Species Assessments",
    fill = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    legend.position = "right",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1
    )
  )

nat_ass


#---------------------------------------------#
# save plot 
#---------------------------------------------#
ggsave(
  filename = file.path(
    data_storage_path,
    "MS_FIG_TABL/Figures/Supp_Fig_transb_nat_ass.png"
  ),
  plot = nat_ass,
  width = 8,
  height = 5,
  dpi = 300
)

