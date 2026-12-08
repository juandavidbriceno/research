#Working with french data.
#Scripts aiming at deriving feature Engineering predictors (FEs) for Ta (air temperature).
#This file is dedicated to conceiving the dataframes representing:
#1st:A dataframe for the territory of analysis.
#2nd:The monitor (devices measuring Ta) located at the pixels of the territory of analysis. 
#These dataframes are the inputs for calculating distances between pair of points that helping to obtain nearest neighbors stations to each point.

#1.Load libraries.
library(dplyr)
library(magrittr)
library(stringi)
library(plyr)
library(data.table)
library(sp)        # classes and methods for spatial data
library(raster)    # methods to manipulate gridded raster spatial data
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

#4.Check versions of packages.
sessionInfo()

#5.Get dataframes required for distance matrix.
#These are dataframes for which we will compute the distance matrix giving distances between pair of points. One  point in a dataframe to each point on another dataframe.
#5.1.Get a sf layer with all points representing the area of interest (e.g area covered by metropolitan France).
p_raster_france = file.path(project_path, "shapefiles-rasters_domains", "metropolitan_france_MODIS_sinusoidal_tif","metropolitan_france_MODIS_sinusoidal.tif")
r_raster_france = read_stars(p_raster_france)
r_raster_france
mapview(r_raster_france)
df_raster_france = stars_raster_object_give_dataframe_template(r_raster_france)
head(df_raster_france)
df_raster_france_info = dataframe_give_info(df_raster_france)
df_raster_france_info

#
sf_france <- st_as_sf(
  df_raster_france,
  coords = c("x", "y"),
  crs = st_crs(r_raster_france),
  remove = FALSE
)
head(sf_france, 5)

#5.2.Clip the sf layer by the borders of metropolitan france.
path_shapefile_france = file.path(project_path, "shapefiles-rasters_domains", "metropolitan_france_MODIS_sinusoidal_shp","metropolitan_france_MODIS_sinusoidal.shp")
shp_france <- file.path(path_shapefile_france) %>% st_read()
shp_france = st_transform(shp_france, st_crs(r_raster_france))
shp_france
mapview(shp_france)
dim(sf_france)

#Check CRS
st_crs(sf_france)
st_crs(shp_france)

#
sf_france_clipped <- sf_france[shp_france, , op = st_intersects]
mapview(sf_france_clipped[1:15000,])

#5.3.Get dataframe template with the area of interest from the calculated layer.
df_france_clipped = as.data.frame(st_drop_geometry(sf_france_clipped))
head(df_france_clipped)

#5.4.Get dataframe of active monitor devices for daily Ta_mean within the horizon of time.
#5.4.1.Get avaialable stations capting Ta_mean within the horizon of analysis (e.g. 2021).
#For the use case of this study we do it only for the first 3 months of 2021 year.
path_gridded_ta = file.path(project_path, "data", "gridded_ta", "2021")
files <- paste(path_gridded_ta, folder_give_files(path_gridded_ta), sep="/")
files

#Filter each file by non-NA Ta_mean and append all resulting data frames
appended_non_na <- lapply(files, function(f) {
  read.csv(f) %>%
    mutate(
      id = as.character(id),        # keeps IDs consistent even if a file has mixed/NA types
      Ta_mean = suppressWarnings(as.numeric(Ta_mean))
    ) %>%
    filter(!is.na(Ta_mean))
}) %>%
  bind_rows()

#Compute mean of Ta_mean by id
df_avg_Ta_mean <- appended_non_na %>%
  dplyr::group_by(id) %>%
  dplyr::summarise(
    Ta_mean = mean(Ta_mean, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    id = type.convert(id, as.is = TRUE), # restores numeric/integer id if applicable
    Ta_mean = ifelse(is.nan(Ta_mean), NA_real_, Ta_mean)
  ) %>%
  dplyr::arrange(id) %>%
  dplyr::select(id, Ta_mean) %>%
  as.data.frame()

#
head(df_avg_Ta_mean, 5)
tail(df_avg_Ta_mean)

#subset the dataframe representing metropolitan France by the sites of active monitor devices
ids_active_monitors = dataframe_column_give_unique_values(df_avg_Ta_mean, "id")
length(ids_active_monitors)

#df active stations points.
dim(df_france_clipped)
df_active_monitors_france_clipped = dataframe_subset_by_column_values(df_france_clipped, "id", ids_active_monitors)
dim(df_active_monitors_france_clipped)
head(df_active_monitors_france_clipped)

#lget ayer of df_active_monitors_france_clipped
sf_active_monitors_france_clipped<- st_as_sf(
  df_active_monitors_france_clipped,
  coords = c("x", "y"),
  crs = st_crs(r_raster_france),
  remove = FALSE
)
head(sf_active_monitors_france_clipped, 5)

#Plot france borders and active monitors
ggplot() +
  geom_sf(data = shp_france, fill = "grey95", color = "grey40", linewidth = 0.4) +
  geom_sf(data = sf_active_monitors_france_clipped, color = "firebrick", size = 1, alpha = 0.85) +
  coord_sf() +
  theme_minimal() +
  labs(
    title = "Active Monitors in France",
    x = NULL,
    y = NULL
  )

#5.5.Save dataframes for distance matrix.
#df_france_clipped
#df_active_monitors_france_clipped
p_df_france_clipped = file.path(project_path, "dataframes", "df_france_metropolitan")
p_df_active_monitors_france_clipped = file.path(project_path, "dataframes", "df_Ta_mean_monitors_in_france_metropolitan")
write.csv(df_france_clipped, p_df_france_clipped, row.names = FALSE)
write.csv(df_active_monitors_france_clipped, p_df_active_monitors_france_clipped, row.names = FALSE)