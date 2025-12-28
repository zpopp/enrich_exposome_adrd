#
# Description: Code to link geocoded raster data to annual exposure rasters
#
# Overview: This script will read in your participant address data, project the
# spatial data so that it is consistent with the spatial system used for 
# exposure data and then link the participant address to a time series of 
# annual raster exposure measurements. 
#
# Author: Zach Popp (zpopp@bu.edu)
# Modified from: Cam Reimer (cjreimer@bu.edu)
# Contributor: Allison James (alliej@bu.edu)
#
# Instructions: 
# NOTE: These instructions assume download is taking place with direct support
# from BU team, including access to pre-processed exposure data on the 
# university's Shared Computing Cluster (SCC). The script is developed to 
# work with any raster input in the Exposure_Data directory (defined below),
# and with Address_Data in a .csv ("ID", "Year", "X", "Y") or spatial 
# (".shp" extension with points). The repository will be updated moving forward
# with more complete examples and tips for modifying for additional applications.
#
#     - If you have not already, download zipped annual exposure data from the 
#       BU SCC. The zipped exposure data includes multiple folders with 
#       different exposure data.
#
#     - Once downloaded, the unzipped data should be kept in the same folder
#       system, with all folders transferred to the location on your computer
#       where data can be read in alongside your participant address data.
#
#     - The script is set up to ingest participant address data in a .csv file 
#       with columns ID, Year, X and Y. If your data differs, change the column
#       headers if possible, or the study team can assist with updating the 
#       script 
#
#     - Fill all of the information out in the User-Defined Parameters.
#       If the structure of folders as set up in the zip file/on the SCC is
#       maintained, then the code should run once you have set the 
#       working directory and updated the address_file path . 
#       
#     - To update the working directory, use the setwd() function below or start
#       an R project where the data have been stored. The working directory is
#       the path to where all of the Address_Data, Exposure_Data, and 
#       Output_Data are stored. 
#       
#     - The only update required is the address file name. Replace 
#       random_points_us_ts_v4.csv with the .csv where your address data is 
#       stored.
#
#     - If the files are not stored as in the zip file/
#       SCC, then adjust as below:
#         - Exposure data need to be stored in separate folders as defined on
#           the SCC. Update the exp_rawdir path to be where these folders are
#           stored.
#         - Enter the path to the directory where you want to save 
#           the output csv file. You do not need to write the .csv file name, as
#           this is defined in the script itself.
#
#     - Run through the rest of the script, no need to chance anything else!
#
#     - There is a second script in the Code folder which can be used to QC the
#         the output data to ensure the distribution, missingness, and time 
#         series of exposures is approximately as expected.
#
# ------------------------------------------------------------------------------

# Load packages - if you are an R user, and have already installed the below,
# then remove from list
#
#install.packages(c("terra", "sf", "dplyr", "tidyverse"))

library("terra")  # For raster data
library("sf")     # For vector data
library("dplyr")
library("tidyverse")

# Check package version numbers
#
if (packageVersion("terra") < "1.5.34"   | packageVersion("sf") < "1.0.7" | 
    packageVersion("tidyverse") < "1.3.1" | packageVersion("lwgeom") < "0.2.8") {
  cat("WARNING: packages are outdated and may result in errors.") }

# %%%%%%%%%%%%%%%%%%%%%%% USER-DEFINED PARAMETERS %%%%%%%%%%%%%%%%%%%%%%%%%%%% #

# Enter full file path (including file name) below
# NOTE: Currently, this should work for .gpkg, .shp, .csv. Can add more 
#       file support as we hear from cohorts about their data
#
setwd("")

# Enter full file path (including file name) below
#
address_file <- "Address_Data/random_points_us_ts_v4.csv"

# Enter the directory path (no file name) for PM2.5 rasters below
#
exp_rawdir <- "Exposure_Data/"

# Enter full file path (including file name) for the output generated, which 
# will include participant address, ID, and exposure measures
# The output should be in a .csv format
#
output_path <- "Output_Data/"

# If your data is in a .shp, .gpkg use "Spatial"
# If your data is in a .rds, .csv use "Non-Spatial
#
data_format_in <- "Non-Spatial"

# NOTE: This will need to be updated based on column names for:
#             participant ID, year, lon column, lat column

# %%%%%%%%%%%%%%%%%%%% READ IN POINTS %%%%%%%%%%%%%%%%%%%%%%% #
# Read in patient address points - use if/else based on whether data is in 
# spatial format or tabular with lat/lon
#
if (data_format_in == "Spatial") {
  participants_in <- read_sf(address_file)
  
  participants <- participants_in %>%
    group_by(ID, Year, geometry) %>%   ### Column names for ID, Longitude, and Latitude
    slice(1) %>%
    ungroup()
  
  participants <- vect(address_file)
} else if (data_format_in == "Non-Spatial") {
  participants_in <- read.csv(address_file)
  
  # filter down to 1 row for each unique ID/address combination 
  dat <- participants_in %>%
    group_by(ID, Year, X, Y) %>%    ### Column names for ID, Longitude, and Latitude
    slice(1) %>%
    ungroup()
  
  participants <- vect(dat, geom = c('X', 'Y'), crs = "epsg:4326", keepgeom = TRUE)  ### Values in 'geom' must match column names for lon/lat
}

# Remove lat/lon cols
#
participants_shp <- participants[c("ID", "Year")]

####################### Exposure Link ##########################################

# Set list of exposures - in this example, one folder of exposure data 
# with particulate matter is listed. The loop below will read in each year
# of PM2.5 data separately to save on memory used at a given time.
#
exp_path_list <- c(
  "pm25_schwartz_annual/rast_mosaic/"
)

# Set tracker for progress
#
n_processed <- 0

# Loop through exposure folders. We will process each exposure once at a time
# and output a dataset that has each exposure linked to the time-varying 
# participant addresses. 
# 
for (exp_type in c(exp_path_list)) {
  
  # Document start time
  #
  t1 <- Sys.time()
  
  # Read in a raster to get its CRS
  #
  exp_files_in <- list.files(path = paste0(exp_rawdir, exp_type),
                             pattern = '.*.tif$', 
                             full.names = TRUE, 
                             recursive = TRUE)
  
  
  # %%%%%%%%%%%%%%%%%%%%%% EXTRACT EXPOSURE VALUES FOR ALL POINTS %%%%%%%%%%%% #
  # 
  # In this step, we will use the address data and extract the exposure
  # underlying each address. We loop through the rasters do limit the amount
  # of data stored in R at any given time.
  #
  # %%%%%%%%%%%%%%%%%%%%%%%%%%% READ IN THE EXPOSURE RASTER DATA %%%%%%%%%%%%% #
  
  # Loop through files
  #
  for (f in exp_files_in){
    
    # Read in raster
    r <- rast(f)
    
    # Extract crs
    # 
    rast_crs <- crs(r)
    
    # Project points to raster crs
    #
    participants_shp <- project(participants_shp, rast_crs)
    
    # Update naming as needed so it is interpretable in output.
    # NOTE: Every unique exposure listed as an "exp_type" should have its own
    #       line below. Not all rasters need to be renamed, but this step also
    #       generates the name to be used in the output. 
    #
    if (grepl("pm25_schwartz_annual", f)) {
      name_out <- gsub("pm25_schwartz_annual/rast_mosaic//", "", f)
      name_out <- gsub(".tif", "", name_out)
      names(r) <- name_out
    }
    
    # Extract exposure for all points
    exppts <- terra::extract(r, participants_shp)
    
    # Bind to ID data
    exppts <- as_tibble(exppts)
    exppts <- bind_cols(as_tibble(participants_shp), exppts[, 2:length(names(exppts))]) 
    exppts$geometry <- NULL
    
    # Write wide output (this would output different files for each year)
    #
    write.csv(exppts, paste0(output_path, "output_", name_out, "_allpts.csv"), row.names = FALSE)
    
    # Clean up
    rm(r, exppts)
    invisible(gc())
    
    # Track progress
    if (f != tail(exp_files_in,1)) {
      cat("...", name_out, " data linked ... \n")
    }
    if (f == tail(exp_files_in,1)){
      cat("... All data linked!\n")
    }
  }
  
  # Report N processed of total
  #
  n_total <- length(participants_shp$ID)
  
  # Track progress
  #
  n_processed <- n_processed + 1
  
  cat("Completed ", n_processed, " of ", length(exp_path_list), "!\n")
  
  t2 <- Sys.time()
  tdiff <- t2-t1
  print(tdiff)
  
}
