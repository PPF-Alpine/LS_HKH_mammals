library(terra)

# Destination folder
out_dir <- file.path(
  data_storage_path,
  "Datasets",
  "human_footprint_GLCLU"
)

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Read all available tile URLs
urls <- readLines(
  "https://storage.googleapis.com/earthenginepartners-hansen/GLCLU2000-2020/v2/2000-2020change.txt"
)

# Tiles needed for HKH extent
needed_tiles <- c(
  "10N_060E.tif", "10N_070E.tif", "10N_080E.tif", "10N_090E.tif", "10N_100E.tif",
  "20N_060E.tif", "20N_070E.tif", "20N_080E.tif", "20N_090E.tif", "20N_100E.tif",
  "30N_060E.tif", "30N_070E.tif", "30N_080E.tif", "30N_090E.tif", "30N_100E.tif"
)

needed_tiles <- c(
  "40N_060E.tif", "40N_070E.tif", "40N_080E.tif", "40N_090E.tif", "40N_100E.tif"
)


needed_urls <- urls[basename(urls) %in% needed_tiles]

# Download
for (u in needed_urls) {
  f <- file.path(out_dir, basename(u))
  
  if (!file.exists(f)) {
    download.file(u, f, mode = "wb")
    cat("Downloaded:", basename(u), "\n")
  } else {
    cat("Already exists:", basename(u), "\n")
  }
}


