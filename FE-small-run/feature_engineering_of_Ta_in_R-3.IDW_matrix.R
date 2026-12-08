#Working with french data.
#Scripts aiming at deriving feature Engineering predictors (FEs) for Ta (air temperature).
#This scripts calculate a dataframe with the distances of each pair of points (id for a pixel in the area of interest, and neighbor_id for one of its neighbor Ta monitor).
#df_dm_final: A dataframe having columns: id to identify each point in the area of interest, neighbor_id to identify each id's neighbor Ta monitor, and di as the distance between the point of interest and its Ta monitor neighbor. 
#Distances between pairs allow for the inverse distance weighting of each id nearest neighbors Ta values.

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

#1.Load dataframes for distance.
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

#2.Load the dataframe with ids and their nearest neighbors based on the distance matrix D.
k = 30
p_df_nn = file.path(project_path, "k_nearest_neighbors", "x_y", paste("df_knn_x_y_france_all_points_to_",k,"_nearest_stations.csv", sep=""))
p_df_nn
df_nn = data.frame(read_csv(p_df_nn))
head(df_nn, 40)
dim(df_nn)

#Next calculations are done by parts-chuncks (suggestion: running different R windows to execute each part separately).
#Calculate a melted matrix giving for each nearest neighbor point of a site the distan, which will allow then to calculate the weights.
#total_parts:numbers of parts to divide df_nn to calculate the melted matrix for IDW.

#Create folders.
total_parts <- 7
part_dirs <- character(total_parts)
for (i in seq_len(total_parts)) {
  part_dir <- file.path(project_path, "IDW", paste0("part", i))
  
  if (!dir.exists(part_dir)) {
    dir.create(part_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  part_dirs[i] <- part_dir
}

#divide df_nn in n parts (total_parts).
ls_df_nn_trial = list_dataframes_from_dataframe(df_nn, total_parts)
length(ls_df_nn_trial)
dim(ls_df_nn_trial[[1]])
dim(ls_df_nn_trial[[2]])

#Calculate df_mdm_part by parts.
#The process finish when the iteration counter arrives to dim(ls_df_nn_trial[[i]])
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[1]], df_1, c("x", "y"), part_dirs[1], k, 20, FALSE)
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[2]], df_1, c("x", "y"), part_dirs[2], k, 20, FALSE)
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[3]], df_1, c("x", "y"), part_dirs[3], k, 20, FALSE)
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[4]], df_1, c("x", "y"), part_dirs[4], k, 20, FALSE)
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[5]], df_1, c("x", "y"), part_dirs[5], k, 20, FALSE)
#df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[6]], df_1, c("x", "y"), part_dirs[6], k, 20, FALSE)
df_mdm_part = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(ls_df_nn_trial[[7]], df_1, c("x", "y"), part_dirs[7], k, 20, FALSE)
dim(df_mdm_part)

#3.Load melted distance matrix parts after  having finished the calculation of each part.
#Define paths to load melted distance matrix for IDW.
p_1 = paste(part_dirs[1], "_final.csv", sep = "")
p_1

#
p_2 = paste(part_dirs[2], "_final.csv", sep = "")
p_2

#
p_3 = paste(part_dirs[3], "_final.csv", sep = "")
p_3

#
p_4 = paste(part_dirs[4], "_final.csv", sep = "")
p_4

#
p_5 = paste(part_dirs[5], "_final.csv", sep = "")
p_5

#
p_4 = paste(part_dirs[4], "_final.csv", sep = "")
p_4

#
p_5 = paste(part_dirs[5], "_final.csv", sep = "")
p_5

#
p_6 = paste(part_dirs[6], "_final.csv", sep = "")
p_6

#
p_7 = paste(part_dirs[7], "_final.csv", sep = "")
p_7

#
df_dm1 = data.frame(readr::read_csv(p_1))
df_dm2 = data.frame(readr::read_csv(p_2))
df_dm3 = data.frame(readr::read_csv(p_3))
df_dm4 = data.frame(readr::read_csv(p_4))
df_dm5 = data.frame(readr::read_csv(p_5))
df_dm6 = data.frame(readr::read_csv(p_6))
df_dm7 = data.frame(readr::read_csv(p_7))

#Inspect a part:Each id should have distances to 30 neighbors because df_nn has foreach id 30 neighbors.
#Results of the melted distance matrix are not ordered by nearest neighbors in contrast to the df_nn, it does not affect the results.
#e.g:id 1672 -> 2nd nearest neighbor = 32767.
head(df_dm1, 92)

#Binding melted matrix parts.
df_dm_final = rbind(df_dm1, df_dm2)
df_dm_final = rbind(df_dm_final, df_dm3)
df_dm_final = rbind(df_dm_final, df_dm4)
df_dm_final = rbind(df_dm_final, df_dm5)
df_dm_final = rbind(df_dm_final, df_dm6)
df_dm_final = rbind(df_dm_final, df_dm7)
df_dm_final <- df_dm_final %>% mutate(id = as.integer(id))
df_dm_final <- df_dm_final %>% mutate(neighbor_id = as.integer(neighbor_id))

#Checks to assure melted distance matrix was well binded.
n = dim(df_1)[1]*30
n
dim(df_dm_final)

#types.
df_dm_final_info = dataframe_give_info(df_dm_final)
df_dm_final_info

#ids.
ids1 = dataframe_column_give_unique_values(df_1, "id")
ids1
length(ids1)

#
ids2 = dataframe_column_give_unique_values(df_dm_final, "id")
ids2
length(ids)

#save final df_dm.
p = file.path(project_path, "IDW", "mdm_final.csv")
write.csv(df_dm_final, p, row.names = FALSE)
df_dm_final = data.frame(readr::read_csv(p))
head(df_dm_final, 50)
dim(df_dm_final)