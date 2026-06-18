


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
  geom_col(width = 0.85) +
  scale_fill_viridis_d(option = "inferno") +
  labs(
    x = NULL,
    y = "n transboundary species assessments",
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
  filename = paste0(
    data_storage_path,
    "Output/transboundary/nationalassessments.png"
  ),
  plot = nat_ass,
  width = 8,
  height = 5,
  dpi = 300
)
