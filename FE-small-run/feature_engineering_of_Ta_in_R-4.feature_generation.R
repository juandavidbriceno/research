#Working with french data.
#Scripts aiming at deriving feature Engineering predictors (FEs) for Ta (air temperature).
#This file is dedicated to calculate the daily FE Ta based on a number of nearest neighbors k.
#df_Ta_fe_5: A dataframe containing per id and time the IDW average of k(e.g=5) Ta monitors around a site.

#1.Load libraries.
library(dplyr)
library(magrittr)
library(stringi)
library(plyr)
library(data.table)
library(sp)        # classes and methods for spatial data
library(raster)    # methods to manipulate gridded spatial data
library(sf)
library(stars)
library(MASS)
library(tidyr)
library(grid)
library(fst)
library(SpatialTools)
library(lubridate)
library(readr)
library(mapview)
library(ggplot2)
library(foreach)

#2.Get current working directory.
script_path <- rstudioapi::getActiveDocumentContext()$path
project_path <- dirname(script_path)
print(project_path)

#3.Load helper functions.
source(file.path(project_path, "code", "helper_functions_1.r"))
source(file.path(project_path, "code", "helper_functions_5.r"))
source(file.path(project_path, "code", "helper_functions_6.r"))
source(file.path(project_path, "code", "helper_functions_7.r"))
source(file.path(project_path, "code", "helper_functions_8.r"))
source(file.path(project_path, "code", "helper_functions_9.r"))
source(file.path(project_path, "code", "helper_functions_11.r"))
source(file.path(project_path, "code", "helper_functions_12.r"))

#
p_raster_france = file.path(project_path, "shapefiles-rasters_domains", "metropolitan_france_MODIS_sinusoidal_tif","metropolitan_france_MODIS_sinusoidal.tif")
r_raster_france = read_stars(p_raster_france)
r_raster_france
mapview(r_raster_france)

#1.Load dataframes for distance matrix.
p_df_france_clipped = file.path(project_path, "dataframes", "df_france_metropolitan.csv")
p_df_active_monitors_france_clipped = file.path(project_path, "dataframes", "df_Ta_mean_monitors_in_france_metropolitan.csv")
df_france_clipped = data.frame(read_csv(p_df_france_clipped))
df_active_monitors_france_clipped = data.frame(read_csv(p_df_active_monitors_france_clipped))

#
df_1 = df_france_clipped
head(df_1)
dim(df_1)

#
df_2 = df_active_monitors_france_clipped
head(df_2)
dim(df_2)

#2.Load distance matrix
k = 30
p_df_nn = file.path(project_path, "k_nearest_neighbors", "x_y", paste("df_knn_x_y_france_all_points_to_",k,"_nearest_stations.csv", sep=""))
p_df_nn
df_nn = data.frame(read_csv(p_df_nn))
head(df_nn, 40)
dim(df_nn)

#3.Load melted distance matrix for IDW.
p = file.path(project_path, "IDW", "mdm_final.csv")
df_dm_final = data.frame(readr::read_csv(p))
head(df_dm_final, 50)
dim(df_dm_final)

#4.Feature generation.
#Load one file.
year = 2021
path_gridded_Ta = file.path(project_path, "data", "gridded_ta", "2021")
files_gridded_Ta = folder_give_files(path_gridded_Ta)
p_files_gridded_Ta = paste(path_gridded_Ta, files_gridded_Ta, sep="/")

#Arguments.
cols1 = c("time", "neighbor_id")
cols2 = c("time", "id")
cols_obj = "Ta_mean"
agg_cols = c("id","time")
feature_name = "x_y"
numNeighbors = 5 #Number of nearest neighbors for creating the FE (parameter that need to be optimised).

#
idx_dates = c(1:length(p_files_gridded_Ta))

#Folder where the feature is saved.
folder_IDW_name = paste(cols_obj,"_n_",numNeighbors,"_",feature_name, "_IDW" ,sep="")
path_fe = paste(file.path(project_path, "k_nearest_neighbors", "features_r_native", year), folder_IDW_name, sep="/")
path_fe
tryCatch({
  dir.create(path_fe, recursive = TRUE, showWarnings = FALSE)
},
error = function(e) {
  message("Error creating folder: ", e$message)
})

#
lists_paths = list_vectors_from_vector(idx_dates, length(p_files_gridded_Ta))
lists_paths
j= 1

#
for(i in j:length(lists_paths)){
  
  #
  print(paste("Working in iteration ", i, " of ",length(lists_paths), sep=""))
  
  #
  print("Working in files")
  paths = p_files_gridded_Ta[lists_paths[[i]]]
  print(paths)
  
  #print("Starting features calculation")
  write_dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors_IDW_Bydates_Bykneighbors(df_nn, p_files_gridded_Ta, cols1, cols2, cols_obj, agg_cols,feature_name, lists_paths[[i]], numNeighbors, i, path_fe, df_dm_final)
  
}

#5.1.Load the FE
paths_fe_files <- list.files(
    path = path_fe,
    pattern = "\\.csv$",
    full.names = TRUE
  )
length(paths_fe_files)

#Load and combine all files
df_Ta_fe_5 <- paths_fe_files %>%
  lapply(read_csv, show_col_types = FALSE) %>%
  bind_rows()
df_Ta_fe_5 = data.frame(df_Ta_fe_5)
head(df_Ta_fe_5)
dim(df_Ta_fe_5)

#
df_Ta_fe_5_info = dataframe_give_info(df_Ta_fe_5)
df_Ta_fe_5_info

#5.2.Load Ta from monitors
df_gridded_Ta <- p_files_gridded_Ta %>%
  lapply(read.csv) %>%
  bind_rows()
df_gridded_Ta = data.frame(df_gridded_Ta)
df_gridded_Ta <- df_gridded_Ta %>% mutate(time = as.Date(time))

#df_gridded_Ta_non_na = dataframe_subset_by_column_nan_values(df_gridded_Ta, "Ta_mean", FALSE)
#df_gridded_Ta_non_na
head(df_gridded_Ta)
dim(df_gridded_Ta)

#5.3.Check correlation of Ta from monitors and FE.
#Left join.
df_gridded_Ta_france_clipped_and_Ta_FE_5 <- df_gridded_Ta %>%
  left_join(
    df_Ta_fe_5 %>%
      dplyr::select(id, time, Ta_mean_neighbors_5_mean_x_y),
    by = c("id", "time")
  )
head(df_gridded_Ta_france_clipped_and_Ta_FE_5, 5)
dim(df_gridded_Ta_france_clipped_and_Ta_FE_5)

#
df_gridded_Ta_france_clipped_and_Ta_FE_5_info = dataframe_give_info(df_gridded_Ta_france_clipped_and_Ta_FE_5)
df_gridded_Ta_france_clipped_and_Ta_FE_5_info

#Correlation
df_gridded_Ta_france_clipped_and_Ta_FE_5_non_na= dataframe_subset_by_column_nan_values(df_gridded_Ta_france_clipped_and_Ta_FE_5, "Ta_mean", FALSE)
df_gridded_Ta_france_clipped_and_Ta_FE_5_non_na

#
cor.test(df_gridded_Ta_france_clipped_and_Ta_FE_5_non_na$Ta_mean, df_gridded_Ta_france_clipped_and_Ta_FE_5_non_na$Ta_mean_neighbors_5_mean_x_y)

#7.Plot FE for an specific date .
date_plot <- as.Date("2021-01-31")

#
df_plot <- df_gridded_Ta_france_clipped_and_Ta_FE_5 %>%
  filter(time == date_plot)

#
sf_plot <- df_plot %>%
  st_as_sf(
    coords = c("x", "y"),
    crs = st_crs(r_raster_france),
    remove = FALSE
  )

#
ggplot() +
  geom_sf(
    data = sf_plot,
    aes(color = Ta_mean_neighbors_5_mean_x_y),
    size = 0.8
  ) +
  scale_color_viridis_c(
    name = "Ta mean (°C) - FE 5nn - xy",
    option = "plasma",
    na.value = "transparent"
  ) +
  labs(
    title = paste("Mean air temperature -", date_plot),
    subtitle = "K-nearest neighbors (k = 5)",
    x = "Longitude",
    y = "Latitude"
  ) +
  theme_minimal()
