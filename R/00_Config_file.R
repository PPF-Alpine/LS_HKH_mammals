#----------------------------------------------------------#
# 1. Load packages -----
#----------------------------------------------------------#

# define packages (devtools, renv and usethis are set-up tools and are
#   not attached: renv::init() and renv::project() would mask
#   terra::init() and terra::project() in scripts that load terra first)
package_list <- 
  c(
    "here",      
    "tidyverse",  
    "ggplot2",
    "purrr",
    "terra"
  )

# load all packages
sapply(package_list, library, character.only = TRUE)


#----------------------------------------------------------#
# 2. Define space -----
#----------------------------------------------------------#

current_date <- Sys.Date()

# project directory is set up by 'here' package, Adjust if needed 
current_dir <- here::here()


#----------------------------------------------------------#
# 3. Load functions -----
#----------------------------------------------------------#

# get vector of general functions (full paths from here::here(), with the
#   folder name as on disk; R/functions/ works only on Windows)
fun_list <- 
  list.files(
    path = here::here("R", "Functions"),
    pattern = "[.]R$",
    recursive = TRUE,
    full.names = TRUE) 

# source them
sapply(
  fun_list,
  source)


#----------------------------------------------------------#
# 4. Set the data folder -----
#----------------------------------------------------------#

# The data are in the Data/ folder of the project, unless a git-ignored
#   secrets.yaml in the project root names another folder with one line,
#   e.g.  Data: "C:/Users/<user>/Manuscripts/Ch_2_HKH_mammals"
#   (see secrets_example.yaml).
# Build every path with file.path(data_storage_path, ...); the path has
#   no trailing slash.
path_secrets <-
  here::here("secrets.yaml")

data_storage_path <-
  if (
    file.exists(path_secrets)
  ) {
    yaml::read_yaml(path_secrets)[["Data"]]
  } else {
    here::here("Data")
  }

if (
  !dir.exists(data_storage_path)
) {
  stop(
    "The data folder does not exist: ", data_storage_path,
    ". Put the data in Data/ or give its path in secrets.yaml."
  )
}


#----------------------------------------------------------#
# 7. Save current config setting -----
#----------------------------------------------------------#

current_setting <- .extract.config.data()

