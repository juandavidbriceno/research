#Define a function that gives information about a vecotr of modis files.
#era5_data_give_info <- function(files_ERA5) {
#  files_split_ = strsplit(files_ERA5, "\\.")
#  split_1 = substr(split_1,2,nchar(split_1))
#  files_names = str_remove(sapply(files_split_, "[", 1), split_1)
#  files_names = substr(files_names,1,nchar(files_names)-1)
#  split_2 = strsplit(split_1, "_")
#  year = sapply(split_2, "[", 1)
#  month = sapply(split_2, "[", 2)
#  day = sapply(split_2, "[", 3)
#  dates = as.Date(paste(year,month,day,sep="-"))
#  info_list = list(files_names,year,month,day,dates)
#  return(info_list)
#}
#era5_data_give_info <- function(files_ERA5) {
#  files_split_ = strsplit(files_ERA5, "\\.")
#  split_1 = stri_sub(sapply(files_split_, "[", 1),-10)
#  split_1 = substr(split_1,2,nchar(split_1))
#  files_names = str_remove(sapply(files_split_, "[", 1), split_1)
#  files_names = substr(files_names,1,nchar(files_names)-1)
#  split_2 = strsplit(split_1, "_")
#  year = sapply(split_2, "[", 1)
#  month = sapply(split_2, "[", 2)
#  day = sapply(split_2, "[", 3)
#  dates = as.Date(paste(year,month,day,sep="-"))
#  info_list = list(files_names,year,month,day,dates)
#  return(info_list)
#}

#
era5_data_give_info <- function(files_ERA5) {
  files_split_ = strsplit(files_ERA5, "\\.")
  split_1 = stri_sub(sapply(files_split_, "[", 1),1)
  split_1 = substr(split_1,13,24)
  #split_1 has to be all the number.
  files_names = str_remove(sapply(files_split_, "[", 1), split_1)
  files_names = substr(files_names,1,nchar(files_names)-1)
  split_2 = strsplit(split_1, "_")
  year = sapply(split_2, "[", 1)
  month = sapply(split_2, "[", 2)
  day = sapply(split_2, "[", 3)
  dates = as.Date(paste(year,month,day,sep="-"))
  info_list = list(files_names,year,month,day,dates)
  return(info_list)
}

#Defines a function that give variables from era5 data.
era5_data_give_variables <- function(files_ERA5, path_to_data){
  
  #Get one file name.
  file = files_ERA5[1]
  
  #Obtain path to files.
  path_to_file = paste(path_to_data,"/",file,sep="")
  
  #Get table with variables.
  tb = nc_vars(path_to_file)
  
  #Get variables.
  df_variables = as.data.frame(tb)
  variables = unique(df_variables[,c("name")])

  #Return.
  return(variables)
}

#Defines a function that gets unique calendar dates in era5 data.
era5_data_give_unique_calendar_dates <- function(files_ERA5){
  info_list_era5 = era5_data_give_info(files_ERA5)
  dates_calendar = unique(info_list_era5[[5]])
  return(dates_calendar)
}

#Defines a function that filters a vector of modis files based on a time range.
era5_data_subset_by_dates <- function(files_ERA5, startime, endtime){
  #First processing.
  info_list_era5 = era5_data_give_info(files_ERA5)
  calendar_dates = info_list_era5[[5]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates ,
                   files = files_ERA5)
  #df[,c("date")] = as.character(df[,c("date")])
  df = df[df$date >= startime & df$date <= endtime, ]
  files_ <- df$files
  return(files_)
}

#Give for era5 files the months.
era5_data_give_year_months <- function(files_ERA5){
  
  #First processing.
  info_list_era5 = era5_data_give_info(files_ERA5)
  calendar_dates = info_list_era5[[5]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates,files = files_ERA5)
  
  #Obtain month column.
  df["year"] = substr(df[,c("date")] , 1,4)
  df["month"] = substr(df[,c("date")] , 6,7)
  
  #concatenate columns.
  df[,c("year_month")] = paste(as.character(df[,c("year")]),as.character(df[,c("month")]),sep="_")
  
  #Obtain year_months
  year_months <- df[,c("year_month")]
  return(year_months)
}

#Give unique year months in era5 data.
era5_data_give_unique_year_months <-function(files){
  
  #Apply unique function.
  year_months = unique(era5_data_give_year_months(files))
  return(year_months)
}

#Subset era5 files by year month.
era5_data_subset_by_year_month <- function(files_ERA5, year_month){
  
  #First processing.
  info_list_era5 = era5_data_give_info(files_ERA5)
  calendar_dates = info_list_era5[[5]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates,files = files_ERA5)
  
  #Obtain month column.
  df["year"] = substr(df[,c("date")] , 1,4)
  df["month"] = substr(df[,c("date")] , 6,7)
  
  #concatenate columns.
  df[,c("year_month")] = paste(as.character(df[,c("year")]),as.character(df[,c("month")]),sep="_")
  
  #Filder by month.
  df = df[df[,c("year_month")] == year_month,]
  files_ <- df$files
  
  #Return.
  return(files_)
}

#Defines a function that obtain a raster from a era5 netcdf file.
era5_obtain_raster_from_file = function(file_path, variable){
  #Subset files by variable.
  #file_path_new = file_path[grepl(variable,file_path)]
  #Create raster.
  raster = read_ncdf(file_path, var=variable, make_time=TRUE, make_units=TRUE)
  
  #Assign values of time layer.
  times = st_get_dimension_values(raster, "time")
  st_dimensions(raster)$time$values = times

  #Return raster.
  return(raster) 
}

#
era5_obtain_raster_from_file_v2 <- function(file_path, variable){
  #Subset files by variable.
  #file_path_new = file_path[grepl(variable,file_path)]
  #Create raster.
  # raster = read_ncdf(file_path, var=variable, make_time=TRUE, make_units=TRUE)
  raster = read_stars(file_path, sub=variable, make_time=TRUE, make_units=TRUE)
  
  #Assign values of time layer.
  times = st_get_dimension_values(raster, "time")
  st_dimensions(raster)$time$values = times
  
  #Return raster.
  return(raster) 
}

#Define a function that from multiple files or a file, obtain a list of era5 rasters.
era5_obtain_list_of_rasters_from_files_shapefile_modis_template = function(files, variable, israel_32636, r_modis_template){
  #Obtain shape file to crop rasters.
  israel_WSG84 = st_transform(israel_32636, 4326)
  
  #create list of rasters.
  list_of_rasters <- foreach(i = 1:length(files)) %dopar%{
  
  #r = st_warp(r,r_multiband_template, crs= st_crs(r_multiband_template))
    st_warp(era5_obtain_raster_from_file(files[i],variable)[israel_WSG84],r_modis_template, crs = st_crs(r_modis_template))
  }
  
  #return.
  return(list_of_rasters)
}


#Define a function that from multiple files or a file, obtain a list of era5 rasters.
era5_obtain_list_of_rasters_from_files_shapefile_modis_template_v2 = function(files, variable, israel_32636, r_modis_template){
  #Obtain shape file to crop rasters.
  print("c1")
  israel_WSG84 = st_transform(israel_32636, 4326)
  
  #create list of rasters.
  print("c2")
  list_of_rasters <- foreach(i = 1:length(files)) %dopar%{
    
    #r = st_warp(r,r_multiband_template, crs= st_crs(r_multiband_template))
    print("c2.1")
    era5_nc_r = era5_obtain_raster_from_file_v2(files[i],variable)
    
    if(is.na(st_crs(era5_nc_r)[1])){
      era5_nc_r = st_set_crs(era5_nc_r, st_crs(israel_WSG84))
      era5_nc_r = era5_nc_r[israel_WSG84]
      
    }else{
      
      era5_nc_r = era5_nc_r[st_transform(israel_WSG84, st_crs(era5_nc_r))]
    }
    
    print("c2.2")
    st_warp(era5_nc_r,r_modis_template, crs = st_crs(r_modis_template))
  }
  print("c3")
  #return.
  return(list_of_rasters)
}

#Create a era5 raster from a selected set of paths and a single variable.
era5_data_create_raster <- function(files_, path, shapefile, variable,r_modis_template){
  #Obtain complete path files.
  files_paths = modis_data_concatenate_path_and_files(files_,path)
  
  #Obtain list of rasters
  ls_r = era5_obtain_list_of_rasters_from_files_shapefile_modis_template(files_paths, variable,shapefile, r_modis_template)
  
  #Create raster.
  r = modis_data_concatenate_list_of_rasters_imp(ls_r)

  #return.
  return(r)
}

#
era5_data_create_raster_v2 <- function(files_, path, shapefile, variable,r_modis_template){
  #Obtain complete path files.
  print("v1")
  files_paths = modis_data_concatenate_path_and_files(files_,path)
  
  #Obtain list of rasters
  print("v2")
  ls_r = era5_obtain_list_of_rasters_from_files_shapefile_modis_template_v2(files_paths, variable,shapefile, r_modis_template)
  
  #Create raster.
  print("v3")
  r = modis_data_concatenate_list_of_rasters_imp(ls_r)
  
  #return.
  return(r)
}

#Create a multiband raster of era5 data of one single variable, according to the desired dates.
era5_data_create_multiband_raster <- function(files_,path,shapefile, unique_dates_calendar, variable, r_modis_template){
  #Create list of rasters.
  list_of_rasters <- foreach(i = 1:length(unique_dates_calendar)) %dopar%{#doparHERE
    f = era5_data_subset_by_dates(files_, unique_dates_calendar[i], unique_dates_calendar[i])
    t = era5_data_create_raster(f, path, shapefile, variable,r_modis_template)
    if(is.null(t) == TRUE){
    }else{
      t
    }
  }
  
  #Delte null values.
  list_of_rasters = compact(list_of_rasters)
  

  #Second stage processing.
  r = modis_data_concatenate_list_of_rasters_imp(list_of_rasters)
  times = st_get_dimension_values(r, "time")
  st_dimensions(r)$time$values = times

  #Assigning name to raster variable.
  names(r) = variable
  
  return(r)
}

#
#Create a multiband raster of era5 data of one single variable, according to the desired dates.
era5_data_create_multiband_raster_v2 <- function(files_,path,shapefile, unique_dates_calendar, variable, r_modis_template){
  #Create list of rasters.
  list_of_rasters <- foreach(i = 1:length(unique_dates_calendar)) %dopar%{#doparHERE
    f = era5_data_subset_by_dates(files_, unique_dates_calendar[i], unique_dates_calendar[i])
    t = era5_data_create_raster_v2(f, path, shapefile, variable,r_modis_template)
    if(is.null(t) == TRUE){
    }else{
      t
    }
  }
  
  #Delte null values.
  list_of_rasters = compact(list_of_rasters)
  
  
  #Second stage processing.
  r = modis_data_concatenate_list_of_rasters_imp(list_of_rasters)
  times = st_get_dimension_values(r, "time")
  st_dimensions(r)$time$values = times
  
  #Assigning name to raster variable.
  names(r) = variable
  
  return(r)
}

#Define a function that allows to filter a multiband raster by a defined interval of times.
stars_multiband_raster_object_subset_by_dates <- function(r, startime, endtime){
  
  #Obtain times and their indexes from raster's time band.
  times = st_dimensions(r)$time$values
  times_idx = seq(1,length(times),1)
  
  #Create df.
  df <- data.frame(times = times ,
                   times_idx = times_idx)
  
  #Filtering df.
  df = df[df$times >= startime & df$times <= endtime, ]
  
  #Get indexes.
  idx = df$times_idx
  
  #Filter raster.
  r_mod = r[,,,idx]
  
  #return
  return(r_mod)
}

#For a folder storage it moves files.
project_folder_storage_files_move_to_preprocessed_subfolder_month <-function(path_to_folder_storage, year_month, type, remove=FALSE){
  
  #Calculate path to preprocessed folder.
  path_before = substr(path_to_folder_storage,1,nchar(path_to_folder_storage)-8)
  path_preprocessed = paste(path_before,"/preprocessed",sep="")
  
  #Get files tom move to month.
  files = folder_give_files(path_to_folder_storage)
  
  #Check condition.
  if(type=="modis"){
    files = modis_data_subset_by_year_month(files, year_month)
  }else if(type=="era5"){
    files = era5_data_subset_by_year_month(files, year_month)
  }else if(type=="severi"){
    files = severi_data_subset_by_year_month(files, year_month)
  }else{
    
  }
  
  #Create year_month folder in preprocessed folder.
  folder_create_subfolder(path_preprocessed, year_month)
  path_to_month = paste(path_preprocessed,"/",year_month,sep="")
  
  #Move files to folder.
  files_move_to_folder(files, path_to_folder_storage, path_to_month, remove=remove)
  
}

#Move files from an storage folder to the preprocessed folder in the schema.
project_folder_storage_files_move_to_preprocessed_subfolders_months <- function(path_to_folder_storage, type, remove=FALSE){
  
  #Obtain all periods in files.
  files = folder_give_files(path_to_folder_storage)
  
  #Obtain months given type of files.
  if(type=="modis"){
    months = modis_data_give_unique_year_months(files)
  }else if(type=="era5"){
    months = era5_data_give_unique_year_months(files)
  }
  else if(type=="severi"){
    months = severi_data_give_unique_year_months(files)
  }
  else{
    
  }
  
  print("Data contains the following periods :")
  print(months)
  
  #Move folder for each period.
  for (i in 1:length(months)){
    print(paste("Processing period ",months[i],sep=""))
    project_folder_storage_files_move_to_preprocessed_subfolder_month(path_to_folder_storage, months[i], type, remove=remove)
  }
  
}

#Give for a year_month the month.
year_month_give_month <- function(year_month){
  
  #Calculate month.
  month = substr(year_month,6,7)
  
  #Retur.
  return(month)
  
}

#Give for a month the number of days in.
month_give_number_of_days <-function(month){
  
  #Obtain number of days in a particular month.
  if(month=="01"){
    nd = 31  
  }else if(month=="02"){
    nd = 28 
  }else if(month=="03"){
    nd = 31 
  }else if(month=="04"){
    nd = 30 
  }else if(month=="05"){
    nd = 31 
  }else if(month=="06"){
    nd = 30 
  }else if(month=="07"){
    nd = 31 
  }else if(month=="08"){
    nd = 31 
  }else if(month=="09"){
    nd = 30 
  }else if(month=="10"){
    nd = 31 
  }else if(month=="11"){
    nd = 30 
  }else{
    nd = 31 
  }
  
  #Return.
  return(nd)
  
}

#Check that data is complete in order to write.
folder_give_subfolders <-function(path_folder){
  #Obtain all the subfolders.
  subfolders = list.dirs(path_folder)
  subfolders = gsub("/", "\\\\", subfolders)
  
  
  #Omit first value.
  subfolders = subfolders[-1]
  
  #Return.
  return(subfolders)
}

#Give of the files in subfolders of a folder.
folder_give_subfolders_files <-function(path_folder){
  #Get subfolders.
  sf = folder_give_subfolders(path_folder)
  
  #Give files for each subfolder.
  files = c()
  for (i in 1:length(sf)){
    files_i = folder_give_files(sf[i])
    files = c(files,files_i)
  }
  
  #Return.
  return(files)
}

#Removes all files from a folder.
folder_delete_files <- function(folder_path){
  
  #Delete folders in path.
  files = paste(folder_path,"/",folder_give_files(folder_path),sep="")
  unlink(files, recursive = FALSE)
  
}

#Remove all the content in a folder.
folder_delete_content <- function(folder_path){
  #Obtain all subfolder in folder.
  subfolders = folder_give_subfolders(folder_path)
 
  #Obtain initial lenght.
  init = rep(nchar(folder_path),length(subfolders))
  
  #Ontain final lenght.
  end = c()
  for(i in 1:length(subfolders)){
    end = c(end,nchar(subfolders[i]))
  }
  
  #Calculate subfolders names.
  subfolders_names = substr(subfolders,init+2,end)
  
  #Remove all subfolder.
  if(length(subfolders_names)>=1){
    #Delete subfolders.
    for (i in 1:length(subfolders_names)){
      folder_delete_subfolder(folder_path,subfolders_names[i])
    }
  }
  
  #Remove files in folder.
  folder_delete_files(folder_path)
  
}

#
paths_subset_by_string <- function(paths, strText, cond=TRUE){
  
  #Subset paths.
  new_paths = c()
  subtext = strText
  for (i in 1:length(paths)){
    if(grepl(subtext, paths[i], fixed=TRUE)==cond){
      new_paths = c(new_paths,paths[i])
    }
  }
  
  #Return.
  return(new_paths)
  
  new_paths
}

paths_subset_by_strings <- function(paths, vectStr, cond=TRUE){
  
  #Subset paths by all string conditions.
  new_paths = paths
  for (i in 1:length(vectStr)){
    new_paths = paths_subset_by_string(new_paths, vectStr[i], cond)
  }
  
  #Return.
  return(new_paths)
}

#
folder_files_move_to_folder <- function(folder_path, destination_path, remove=FALSE){
  #Move folders files to destination.
  files = folder_give_files(folder_path)
  
  #Move files.
  files_move_to_folder(files, folder_path, destination_path, remove)
}

#
folders_files_move_to_folder <- function(folders_paths, destination_path, remove=FALSE){
  #Move folders files to destination.
  for (i in 1:length(folders_paths)){
    print(paste("Working on folder ",i,sep=""))
    folder_files_move_to_folder(folders_paths[i], destination_path,remove)
  }
}

#
file_give_size <-function(file_path){
  #Extract file info.
  file_info = file.info(file_path)
  
  #Get size.
  f_size = file_info$size
  
  #Return.
  return(f_size)
}

#
files_give_sizes <- function(files_paths){
  #Obtain sizes for all files.
  sizes = c()
  for (i in 1:length(files_paths)){
    f_size_i = file_give_size(files_paths[i])
    sizes = c(sizes, f_size_i)
  }
  
  #Return.
  return(sizes)
  
}

#
files_subset_by_size <- function(files_paths, sizes, in_cond = TRUE){
  #Obtain sizes.
  f_sizes = files_give_sizes(files_paths)
  
  #Subset files by size.
  if(in_cond==TRUE){
    files_mod = files_paths[f_sizes %in% sizes]
  }else{
    files_mod = files_paths[!(f_sizes %in% sizes)]
  }
  
  #Return.
  return(files_mod)
} 

