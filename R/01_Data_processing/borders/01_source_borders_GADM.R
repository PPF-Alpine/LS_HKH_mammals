install.packages("geodata")  # once


#---------------------------------------------#
# get border data from GADM 
#---------------------------------------------#

gadm_folder <- file.path(data_storage_path, "Datasets/GADM")
dir.create(gadm_folder, recursive = TRUE, showWarnings = FALSE)

countries <- geodata::gadm(
  country = c("AFG", "BGD", "BTN", "CHN", "IND", "MMR", "NPL", "PAK"),
  level = 0,
  version = "4.1",
  path = gadm_folder
)

# Convert to sf 
countries_sf <- sf::st_as_sf(countries)

plot(countries["NAME_0"])

#---------------------------------------------#
# union by country (disputed areas )
#---------------------------------------------#

countries_sf <- sf::st_as_sf(countries) |>
  sf::st_make_valid() |>
  group_by(NAME_0) |>
  summarise(.groups = "drop")

#---------------------------------------------#
# clip to HKH extent 
#---------------------------------------------#


#---------------------------------------------#
# divide into border segments 
#---------------------------------------------#


#---------------------------------------------#
# buffer for full length of border 
#---------------------------------------------#
# 10km 

#---------------------------------------------#
# buffer around border segments 
#---------------------------------------------#
# 10km 

