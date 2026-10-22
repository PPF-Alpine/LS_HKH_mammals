
#----------------------------------------------------------#
# read in the cleaned shp
#----------------------------------------------------------#

pairwise_borders <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/prelim/pairwise_borders_FINAL.shp"
  ))


#---------------------------------------------#
# divide into border segments 
#---------------------------------------------#

# 100km long



#---------------------------------------------#
# buffer for full length of border 
#---------------------------------------------#
# 10km 

#---------------------------------------------#
# buffer around border segments 
#---------------------------------------------#
# 10km 

