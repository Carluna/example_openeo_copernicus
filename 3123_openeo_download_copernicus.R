# -----------------------
# Author: R. C. K. 
# Date: 2026-04-15
# Description: Test to download DEM and landover data from copernicus with openeo.
#               Requires login data for Copernicus dataspace. (https://dataspace.copernicus.eu/).
#               
# ----------------------- 

# 1. Packages -------------------------------------------------------------
library(openeo)
library(stars)
library(ggplot2)
library(dplyr)
library(readr)
library(here)

# 2. Connect to Copernicus dataspace --------------------------------------
# Connect to the back-end
connection = connect(host = "https://openeo.dataspace.copernicus.eu/openeo/1.2/")
# Authentication with login()
login()
p = processes()


# 3. Download data --------------------------------------------------------
#_______________________________________________________________________________
# FOR COPERNICUS DEM30
#_______________________________________________________________________________
loadco1 = p$load_collection(id = "COPERNICUS_30", spatial_extent = list("west" = 13.276377248094635, "east" = 14.074393763791955, "south" = 50.97682100285681, "north" = 51.10325228436304), temporal_extent = list("2010-12-12T00:00:00Z", "2015-01-16T00:00:00Z"))
savere1 = p$save_result(data = loadco1, format = "GTIFF")

result = compute_result(graph = savere1, as_stars = T)

#_______________________________________________________________________________
# FOR ESA WORLDCOVER 10M 2021 V2 
#_______________________________________________________________________________
load1 = p$load_collection(id = "ESA_WORLDCOVER_10M_2021_V2",
                          spatial_extent = list("west" = 13.147900204580079,
                                                "east" = 14.274711726546805,
                                                "south" = 50.797909892650466,
                                                "north" = 51.269057160519225),
                          temporal_extent = list("2021-01-01T00:00:00Z", "2021-12-31T23:59:59Z"),
                          bands = list("MAP"))
save2 = p$save_result(format = "GTIFF", data = load1)

# The process can be executed synchronously (see below), as batch job or as web service now
result = compute_result(graph = save2, as_stars = T)


#_______________________________________________________________________________
# BATCH DOWNLOAD
#_______________________________________________________________________________
job <- create_job(graph = save2,
                  title = paste0("copernicus_worldcover_", Sys.Date()),
                  con = connection)

# Start job
start_job(job)

# Check if job is already finished
try(list_results(job))


# Download results to a local folder (e.g. GeoTIFF)
dir_save = tempdir()
list_file <- list_results(job)
name_file <- list_file$assets[[1]]$title 

# save file to temporary directory
download_results(job = job, folder = dir_save) 

# Path of temporary tiff-file
path_file <- file.path(dir_save, name_file)

# disconnect from database
disconnect()

# read labels
path_labels <- file.path(here(),"ESA_WORLDCOVER_10M_2021_V2_labels.csv")

# read raster
rast_lc <- stars::read_stars(path_file) 
labels_lc <- read_csv(path_labels)

df_rast_lc <- as_tibble(rast_lc) |>
  rename(value := {{name_file}}) |> 
  left_join(labels_lc, by = "value")

rast_lc_labeled <- df_rast_lc |> 
  stars::st_as_stars(crs = st_crs(rast_lc))


ggplot() +
  geom_stars(data = rast_lc_labeled,
             downsample = 7,
             aes(fill=label)) +
  scale_fill_manual(values = setNames(labels_lc$color, labels_lc$label),
                    name = "Landcover class") +
  theme_void()
