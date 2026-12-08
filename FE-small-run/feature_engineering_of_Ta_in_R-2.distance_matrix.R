#Working with french data.
#Scripts aiming at deriving feature Engineering predictors (FEs) for Ta (air temperature).
#This file is dedicated to the calculation of a dataframe that provides per point in the area of interest, the nearest neighbors monitors measuring Ta.
#df_nn:A dataframe with a column id (for each point in the area of interest), and columns neighbor_1, neighbor_2, neighbor_3,...neighbor_k with the identifier of the its nearest Ta monitor id  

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

#4.Load dataframes for distance matrix.
p_df_france_clipped = file.path(project_path, "dataframes", "df_france_metropolitan.csv")
p_df_active_monitors_france_clipped = file.path(project_path, "dataframes", "df_Ta_mean_monitors_in_france_metropolitan.csv")
df_france_clipped = data.frame(read_csv(p_df_france_clipped))
df_active_monitors_france_clipped = data.frame(read_csv(p_df_active_monitors_france_clipped))

#5.Calculate distance matrix.
#
df_1 = df_france_clipped
head(df_1)
dim(df_1)

#
df_2 = df_active_monitors_france_clipped
head(df_2)
dim(df_2)

#Obtain nearest neighbors per each id in the area of interest based on distances from each point of the dataframe representing france to the closest 30 stations (excluding itself)
#This algo works by chunks, divide a df in a list of subdataframes, calculate the distance matrix by writting on disk then loads all calculated partitions.
#If the dataframes are huge more partitions will be executed.
#For this method to work, the dataframes' column identifier should be named "id".
#Other dimensions for distance rather than x and y can be used, yet they have to be provided in both input dataframes (df_1, and df_2).
k = 30
df_nn = dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template_v_3(df_1, df_2,c("x", "y"), k, 40000)
df_nn
dim(df_nn)
dim(df_1)
dim(df_2)

#
p_df_nn = file.path(project_path, "k_nearest_neighbors", "x_y", paste("df_knn_x_y_france_all_points_to_",k,"_nearest_stations.csv", sep=""))
p_df_nn
write.csv(df_nn, p_df_nn, row.names = FALSE)

#Load to test.
df_nn = data.frame(read_csv(p_df_nn))
head(df_nn, 40)
dim(df_nn)
