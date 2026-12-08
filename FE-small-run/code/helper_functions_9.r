#
folder_delete_selected_files <- function(files, folder_path){
  #Remove files
  complete_files = paste(folder_path,"/",files,sep="")
  unlink(complete_files, recursive = FALSE)
}

#
string_date_yyyy_dd_to_yyyy_d <- function(str){
  #Obtain final day.
  new_str = substr(str, nchar(str)-1, nchar(str))
  new_str = as.double(new_str)
  new_str = as.character(new_str)
  
  #Append to year.
  date_to_return = substr(str, 1, nchar(str)-3)
  date_to_return = paste(date_to_return,new_str, sep="_")
  
  #return
  return(date_to_return)
}

#
string_dates_yyyy_dd_to_yyyy_d <- function(v){
  
  #Obtain new dates.
  new_dates = c()
  for (i in 1:length(v)){
    new_date_i =  string_date_yyyy_dd_to_yyyy_d(v[i])
    new_dates = c(new_dates, new_date_i)
  }
  
  #Return.
  return(new_dates)
  
}

#
string_dates_yyyy_dd_subset_by_string_dates_yyyy_d <- function(sdates1, sdates2){
  #Obtain yyyy_d.
  y_m_dates = string_dates_yyyy_dd_to_yyyy_d(sdates1) 
  
  #Create df.
  df = data.frame(y_m_1 = sdates1, y_m_2 = y_m_dates)
  
  #Subset.
  df = dataframe_subset_by_column_values(df, "y_m_2", sdates2)
  dates_yyyy_dd = df[,c("y_m_1")]
  
  #Return dates.
  return(dates_yyyy_dd)
}

#
project_postprocessed_subfolder_month_files_give_dates <- function(files){
  #Obtain dates.
  dates = substr(files, nchar(files)-13, nchar(files)-4)
  
  #Return dates.
  return(dates)
}

#
project_postprocessed_subfolders_months_give_year_months <- function(path){
  #print("here_1------------------")
  #Obtain year_months
  folders = folder_give_subfolders(path)
  #print(folders)
  #print("asda")
  folders = paths_subset_by_strings(folders, c("20"),cond=TRUE)
  #print(folders)
  year_months = substr(folders, nchar(folders)-6, nchar(folders))
  #print(year_months)
  #print("here_2------------------")
  #Return dates.
  return(year_months)
}

#
#dates_give_year_months <- function(dates){
  #Obtain df from dates.
  #Obtain df from dates.
#  if(class(dates)=="Date"){
#    dates = as.character(dates)
#  }
#  df_dates = data.frame(date = dates)
  
  #Obtain year_months.
#  df_dates = dataframe_date_column_calculate_dataframe_year_month_column(df_dates, "date", TRUE)
#  year_months = df_dates[,c("year_month")]
  
  #Return.
#  return(year_months)
#}

#
dates_give_year_months <- function(dates, give_zero_in_month=FALSE){
  #Obtain df from dates.
  #Obtain df from dates.
  if(class(dates)=="Date"){
    dates = as.character(dates)
  }
  df_dates = data.frame(date = dates)
  
  #Obtain year_months.
  df_dates = dataframe_date_column_calculate_dataframe_year_month_column(df_dates, "date", TRUE)
  year_months = df_dates[,c("year_month")]
  
  #Evaluate condition
  if(give_zero_in_month==TRUE){
    years = substr(year_months, 1, 4)
    months = year_month_give_month(year_months)
    months =sprintf("%02d", as.numeric(months))
    year_months = paste(years, months,sep="_")
  }
  
  #Return.
  return(year_months)
}


#
#dates_give_unique_year_months <- function(dates){
#  #Obtain df from dates.
#  if(class(dates)=="Date"){
#    dates = as.character(dates)
#  }
#  df_dates = data.frame(date = dates)
  
  #Obtain year_months.
#  df_dates = dataframe_date_column_calculate_dataframe_year_month_column(df_dates, "date", TRUE)
#  year_months = unique(df_dates[,c("year_month")])
  
  #Return.
#  return(year_months)
#}

#
dates_give_unique_year_months <- function(dates, give_zero_in_month=FALSE){
  #Obtain df from dates.
  if(class(dates)=="Date"){
    dates = as.character(dates)
  }
  df_dates = data.frame(date = dates)
  
  #Obtain year_months.
  df_dates = dataframe_date_column_calculate_dataframe_year_month_column(df_dates, "date", TRUE)
  year_months = unique(df_dates[,c("year_month")])
  
  #Evaluate condition
  if(give_zero_in_month==TRUE){
    years = substr(year_months, 1, 4)
    months = year_month_give_month(year_months)
    months =sprintf("%02d", as.numeric(months))
    year_months = paste(years, months,sep="_")
  }
  
  return(year_months)
}

#
dates_subset_by_year_months <- function(dates, v_year_months){
  #Obtain df from dates.
  if(class(dates)=="Date"){
    dates = as.character(dates)
  }
  df_dates = data.frame(date = dates)
  
  #Obtain year_months.
  df_dates = dataframe_date_column_calculate_dataframe_year_month_column(df_dates, "date", TRUE)
  
  #Subset.
  #print(df_dates)
  df_dates = dataframe_subset_by_column_values(df_dates, "year_month", v_year_months)
  #print(df_dates)
  dates = df_dates[,c("date")]
  
  #Return.
  return(dates)
  
}

#
project_postprocessed_subfolder_month_files_subset_by_dates <- function(files, v_dates){
  #Obtain dates.
  dates = project_postprocessed_subfolder_month_files_give_dates(files)
  
  #Create df.
  df = data.frame(file=files, date=dates)
  
  #Subset.
  df = dataframe_subset_by_column_values(df, "date", v_dates)
  
  #Obtain files.
  new_files = df[,c("file")]
  
  #Return dates.
  return(new_files)
}

#
string_contains_string <- function(str1, str2){
  r = grepl(str2,str1)
  return(r)
}

#
string_contains_dot <- function(str1){
  r = grepl("\\.",str1)
  return(r)
}

#
vector_string_contain_dot <- function(v){
  r = string_contains_dot(v)
  if(TRUE %in% r){
    return(TRUE)
  }else{
    return(FALSE)
  }
}

#
spark_df_column_cast_type <- function(spark_df, col, new_type){
  #Change type.
  spark_df_mod = withColumn(spark_df, col, SparkR::cast(column(col), new_type))
}

#
spark_dataframe_guess_correct_schema <- function(spark_df){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Integer types.
  integer_vars = c("id", "stationId")
  
  #Variables to be double.
  double_vars = c("x", "y", "t", "LST_Day_1km_aqua", "LST_Night_1km_aqua", "LST_Day_1km_terra", "LST_Night_1km_terra","Day_view_time_aqua", "Night_view_time_aqua", "Day_view_time_terra", "Night_view_time_terra", "t_mean2", "LST_mean2", "TD_mean2" ,"TD_min2", "TD_max2", "WS_mean2", "Rain_mean2", "skt_mean2", "skt_mean", "longitude", "latitude", "TD", "RH", "WS", "WD", "X2t_mean")
  
  #Variable to be date
  date_vars = c("time", "date", "Day_view_time_utc_aqua", "Night_view_time_utc_aqua","Day_view_time_utc_terra","Night_view_time_utc_terra", "period")
  
  #Perform modifications.
  spark_df_cols = names(spark_df)
  
  #Iterate to correct column types.
  #Correct double types.
  for (i in 1:length(spark_df_cols)){
    if(spark_df_cols[i] %in% integer_vars){
      spark_df_mod = spark_df_column_cast_type(spark_df_mod, spark_df_cols[i], "integer")
    }
  }
  
  #Correct double types.
  for (i in 1:length(spark_df_cols)){
    if(spark_df_cols[i] %in% double_vars){
      spark_df_mod = spark_df_column_cast_type(spark_df_mod, spark_df_cols[i], "double")
    }
  }
  
  #Correct date types.
  for (i in 1:length(spark_df_cols)){
    if(spark_df_cols[i] %in% date_vars){
      spark_df_mod = spark_df_column_cast_type(spark_df_mod, spark_df_cols[i], "date")
    }
  }
  
  #Return df.
  return(spark_df_mod)
}

#
string_char_replace_char <- function(str, char1, char2){
  #Perform replacement.
  new_str = gsub(char1, char2, str)
  
  #Return.
  return(new_str)
}

#Defines a function that loads several csv files as a spark_df.
load_spark_dataframe_from_csv_files <-function(files, schema=NULL){
  
  #Load iteratively the files.
  ls_spark_dfs <- foreach(i = 1:length(files)) %do%{
    da = read.df(files[i], "csv", header="true",schema= schema)
  }
  
  #Concatenate the files.
  df = ls_spark_dfs[[1]]
  if(length(files)>1){
    for(i in 2:length(ls_spark_dfs)){
      df_i = ls_spark_dfs[[i]]
      df = SparkR::union(df, df_i) 
    }
  }
  
  #Return.
  return(df)
}

#Defines a function that for a vector, splits it into a list of n sub-vectors.
list_vectors_from_vector <- function(v, n){
  
  #Obtain vector.
  v_mod = v
  
  #Split in list.
  list_v = split(v_mod, sort(rep_len(1:n, length(v_mod))))
  
  #Return
  list_v
}

#Defines a function that returns the limit of indexes within a a list of vectors having integer values. 
list_vectors_give_vectors_bounds <- function(ls_v){
  #Obtain bounds.
  ls_bounds = list()
  for (i in 1:length(ls_v)){
    ll = min(ls_v[[i]])
    ul = max(ls_v[[i]])
    b = c(ll,ul)
    ls_bounds[[i]] = b
  }
  
  #Return
  return(ls_bounds)
}

#Defines a function to help the subseting of a column.
#spark_dataframe_give_spark_dataframe_subset_column <-function(vals, col_name){
  #Obtain column.
#  col = vals
#  col = data.frame(col, "Exists")
#  names(col) = c(col_name,"Exists")
#  col = spark_dataframe_from_dataframe(col, col_name)
#  return(col)
#}

#Defines a function that allows to create a raster from specified parameters and saved directly into memory.
write_modis_dataframe_stars_raster_object_aqua_and_terra_on_disk <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, dates, variables, path_saving_modis_data, calculate_utc_overpass_times=TRUE){

  #Create ls.
  ls_r = modis_data_create_list_stars_rasters_aqua_and_terra_v2(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, dates, variables, calculate_utc_overpass_times)
  
  #Create df.
  df = list_stars_raster_objects_give_dataframe(ls_r)
  #print(head(df))
  rm(ls_r)
  
  #Write df on disk.
  path = paste(path_saving_modis_data,"/df_r_modis_",dates,".csv",sep="")
  write.csv(df,path, row.names = FALSE)
  rm(df)
}

#Defines a function that allows to create a several rasters from specified parameters and saved directly into memory.
write_modis_dataframes_stars_raster_objects_aqua_and_terra_month_on_disk <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, dates, variables, path_saving_modis_data, calculate_utc_overpass_times=TRUE){
  #Write dataframes by dates.
  for (i in 1:length(dates)){
    date = dates[i]
    print(paste("Working on date ", date,sep=""))
    
    #Filter by dates.
    f_r_1 = modis_data_subset_by_dates(files_from_selected_dates_r1, date, date)
    f_r_2 = modis_data_subset_by_dates(files_from_selected_dates_r2, date, date)
    unique_dates = modis_data_give_unique_calendar_dates(f_r_1)
    
    #Write df.
    write_modis_dataframe_stars_raster_object_aqua_and_terra_on_disk(name_r1, name_r2, f_r_1, f_r_2, path_r1, path_r2, israel_boundaries, unique_dates, variables, path_saving_modis_data, calculate_utc_overpass_times)
  }
  
}

#Defines a function that writes modis dataframes stored in a folder.
read_dataframes_stars_raster_objects_on_disk <- function(modis_path){
  #Read all dataframe in this folder and append them by using the library (plyr).
  df = ldply(paste(modis_path,"/",list.files(modis_path),sep=""), read.csv, .id="id")
  
  #Return df.
  return(df)
}

#
read_dataframes_selected_stars_raster_objects_on_disk <-function(files, path){
  #Read all dataframe in this folder and append them by using the library (plyr).
  df = ldply(paste(path,"/",files,sep=""), read.csv, .id="id")
  
  #Return df.
  return(df)
}

#Defines a function that allows to create a raster from specified parameters and saved directly into memory.
write_era5_dataframe_stars_raster_object_on_disk <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_era5_data, agg_by_date=FALSE){

  #Create ls.
  print("here_1")
  print(files_)
  print(path)
  print(dates)
  print(variable)
  print(r_modis_template)
  r = era5_data_create_multiband_raster(files_,path,shapefile, dates, variable, r_modis_template)
  
  #Create df.
  print("here_2")
  df = stars_raster_object_give_dataframe(r)
  
  #Aggrefate wether condition is matched.
  if(agg_by_date!=FALSE){
    print("here_3")
    #Calculate date column.
    df_1 = dataframe_calculate_date_column_from_POSIXct_time_column(df, "time")
    
    #Aggregate.
    df_2 = dataframe_aggregate_by_columns_and_function(df_1, c("id","time_new"), variable, "mean2")
    df_2 = dataframe_mapping_dataframe_columns_values_by_common_column(df_2, df_1, c("id"), c("x","y")) 
    
    #Order.
    print("here_3.1")
    new_var = paste(variable,"mean2", sep="_")
    df_2 = df_2[, c("id","x","y","time_new",new_var)]
    df = df_2
    
    #Change name.
    names(df) = c("id","x","y","time",new_var)
    
    #rm.
    rm(df_1)
    rm(df_2)
    
  }else{
    
  }
  rm(r)
  
  #Write df on disk.
  print("here_4")
  path_save = paste(path_saving_era5_data, "/df_r_era5_",dates,".csv",sep="")
  write.csv(df,path_save, row.names = FALSE)
  rm(df)
}

#Defines a function that allows to create a raster from specified parameters and saved directly into memory.
write_era5_dataframe_stars_raster_object_on_disk <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_era5_data, agg_by_date=FALSE){
  
  #Create ls.
  print("here_1")
  print(files_)
  print(path)
  print(dates)
  print(variable)
  print(r_modis_template)
  r = era5_data_create_multiband_raster_v2(files_,path,shapefile, dates, variable, r_modis_template)
  
  #Create df.
  print("here_2")
  df = stars_raster_object_give_dataframe(r)
  
  #Aggrefate wether condition is matched.
  if(agg_by_date!=FALSE){
    print("here_3")
    #Calculate date column.
    df_1 = dataframe_calculate_date_column_from_POSIXct_time_column(df, "time")
    
    #Aggregate.
    df_2 = dataframe_aggregate_by_columns_and_function(df_1, c("id","time_new"), variable, "mean2")
    df_2 = dataframe_mapping_dataframe_columns_values_by_common_column(df_2, df_1, c("id"), c("x","y")) 
    
    #Order.
    print("here_3.1")
    new_var = paste(variable,"mean2", sep="_")
    df_2 = df_2[, c("id","x","y","time_new",new_var)]
    df = df_2
    
    #Change name.
    names(df) = c("id","x","y","time",new_var)
    
    #rm.
    rm(df_1)
    rm(df_2)
    
  }else{
    
  }
  rm(r)
  
  #Write df on disk.
  print("here_4")
  path_save = paste(path_saving_era5_data, "/df_r_era5_",dates,".csv",sep="")
  write.csv(df,path_save, row.names = FALSE)
  rm(df)
}

#Defines a function that allows to create a several rasters from specified parameters and saved directly into memory.
write_era5_dataframes_stars_raster_objects_on_disk <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_era5_data, agg_by_date=FALSE){
  #Write dataframes by dates.
  for (i in 1:length(dates)){
    print(paste("working on date ",dates[i], sep=""))
    date = dates[i]

    #Filter by dates.
    f_r = era5_data_subset_by_dates(files_, date, date)
    print(f_r)
    unique_dates = era5_data_give_unique_calendar_dates(f_r)
    print(unique_dates)
    print(path)
    print(variable)
    print(path_saving_era5_data)
    #Write df.
    write_era5_dataframe_stars_raster_object_on_disk(f_r, path, shapefile, unique_dates, variable, r_modis_template, path_saving_era5_data, agg_by_date)
  }
  
}

#Defines a function that from a dataframe creates a list of dataframes that represent it.
list_dataframes_from_dataframe <- function(df, n){
  #Obtain df.
  df_mod = df
  
  #Create list of dfs.
  ls_df_mod = split(df_mod, rep(1:n, length.out = nrow(df_mod),each = ceiling(nrow(df_mod)/n)))
  
  #Return.
  return(ls_df_mod)
}

#
spark_dataframe_type_from_dataframe_type <- function(type){
  
  #Translate types.
  if(type=="character"){
    new_type = "StringType"
    
  }else if(type=="numeric"){
    new_type = "DoubleType"
    
  }else if(type=="integer"){
    new_type = "integerType"
    
  }else if(type=="logical"){
    new_type = "logicalType"
    
  }else if(type=="Date"){
    new_type = "DateType"
    
  }else{
    
  }
  
  #Return.
  return(new_type)
  
}

#
spark_dataframe_types_from_dataframe_types <- function(types){
  #Transform types.
  new_types = c()
  for(i in 1:length(types)){
    type_i = spark_dataframe_type_from_dataframe_type(types[i])
    new_types = c(new_types, type_i)
  }
  
  #Return.
  return(new_types)
}

#
spark_dataframe_update_types_from_dataframe <- function(spark_df, df){
  
  #Obtain df types.
  types = dataframe_give_types(df)
  types = types[,c("Data_types")]
  
  #Obtain spark types from df types.
  spark_types = spark_dataframe_types_from_dataframe_types(types)
  
  #Process spark df types.
  st_types = c()
  for (i in 1:length(spark_types)){
    st_types_i = substr(spark_types[i],1, nchar(spark_types[i])-4)
    st_types = c(st_types, st_types_i)
  }
  st_types = casefold(st_types, FALSE)
  
  #Update types.
  spark_df_cols = SparkR::columns(spark_df)
  spark_df_mod = spark_df
  for (i in (1:length(spark_df_cols))){
    print(paste("Working on column ",i,sep=""))
    spark_df_mod = withColumn(spark_df_mod, spark_df_cols[i], SparkR::cast(column(spark_df_cols[i]), st_types[i]))
  }
  
  #Return.
  return(spark_df_mod)
  
}

#
spark_dataframe_from_dataframe_give_expression <- function(spark_df_cols, spark_df_types){
  
  #Obtain initial expression.
  exp_init = "SparkR::structType("
  exp_1 = paste("SparkR::structField(","'",spark_df_cols[1],"'",",","'",spark_df_types[1],"')",sep="")
  exp = paste(exp_init,exp_1,sep="")
  
  #Append columns to the expression.
  if(length(spark_df_cols)>1){
    for(k in 2:length(spark_df_types)){
      exp_k = paste(",","SparkR::structField(","'",spark_df_cols[k],"'",",","'",spark_df_types[k],"')",sep="")
      exp = paste(exp,exp_k,sep="")
    }
  }else{
    
  }
  
  #End expression.
  exp = paste(exp,")",sep="")
  
  #Return.
  return(exp)
}

#Defines a function that allows to create an spark dataframe from an R dataframe.
spark_dataframe_from_dataframe <- function(df, df_name, row.names=FALSE){
  
  #Obtain df.
  df_mod = df
  
  #Write on disk.
  write.csv(df_mod, paste(df_name,".csv",sep=""), row.names = row.names)
  
  #Obtain df types.
  types = dataframe_give_types(df)
  types = types[,c("Data_types")]
  
  #Obtain spark types from df types.
  spark_types = spark_dataframe_types_from_dataframe_types(types)
  
  #Process spark df types.
  st_types = c()
  for (i in 1:length(spark_types)){
    st_types_i = substr(spark_types[i],1, nchar(spark_types[i])-4)
    st_types = c(st_types, st_types_i)
  }
  st_types = casefold(st_types, FALSE)
  
  #Obtain spark dataframe columns.
  spark_df_cols = names(df)
  
  #Remove object from memory.
  rm(df_mod)
  
  #Create schema.
  exp = spark_dataframe_from_dataframe_give_expression(spark_df_cols, st_types)
  schema = eval(parse(text=exp))
  
  #Load df.
  spark_df_to_return = read.df(paste("./",df_name,".csv",sep=""), "csv", header="true", schema=schema)
  
  #Return df.
  return(spark_df_to_return)
}

#Defines a function that allows to create an spark dataframe from an R dataframe.
#spark_dataframe_from_dataframe <- function(df, df_name, row.names=FALSE){
  
  #Obtain df.
#  df_mod = df
  
  #Write on disk.
#  write.csv(df_mod, paste(df_name,".csv",sep=""), row.names = row.names)
  
  #Remove object from memory.
#  rm(df_mod)
  
  #Load df.
#  spark_df_to_return = read.df(paste("./",df_name,".csv",sep=""), "csv", header="true")
  
  #Update types.
#  spark_df_to_return = spark_dataframe_update_types_from_dataframe(spark_df_to_return ,df)
  
  #Return df.
#  return(spark_df_to_return)
#}

#Defines a function that for an spark df gives the unique values in a column.
spark_dataframe_column_give_unique_values <- function(spark_df, col){
  
  #Calculate unique values.
  values_1 = SparkR::distinct(SparkR::select(spark_df, col))
  values = SparkR::as.data.frame(values_1)
  SparkR::unpersist(values_1, blocking=TRUE)
  values = unique(values[,c(col)])
  values = sort(values)
  
  #Return.
  return(values)
}

#Defines a function that allows to perform a filter of an spark df rows by nan values in a column,
spark_dataframe_subset_by_column_nan_values <- function(spark_df, df_col, by_na =TRUE){
  
  #Subset df.
  if(by_na==TRUE){
    spark_df_mod = SparkR::filter(spark_df, SparkR::isNull(column(df_col)))
  }else{
    spark_df_mod = SparkR::filter(spark_df, SparkR::isNotNull(column(df_col)))
  }
  
  #Return
  return(spark_df_mod)
}

#Defines a function that allows to subset an spark df given a column and a vector of values.
#spark_dataframe_subset_by_column_values <- function(spark_df, spark_df_col, values, convert_base_df=FALSE){
  
  #Obtain sparK subset col
#  col = sparK_dataframe_give_spark_dataframe_subset_column(values, spark_df_col)
  
  #Perform left join.
#  spark_df_mod = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df,col,c(spark_df_col),c(spark_df_col)) 
  
  #Filter by existing values.
#  spark_df_mod = spark_dataframe_subset_by_column_nan_values(spark_df_mod, "Exists", FALSE)
  
  #Remove exist column.
#  spark_df_mod = SparkR::drop(spark_df_mod, "Exists")
  
  #Chech wether convert to base dataframee or not.
#  if(convert_base_df==TRUE){
#    spark_df_mod = SparkR::as.data.frame(spark_df_mod)
#  }
  
  #Return df.
#  return(spark_df_mod)
#}

#Defines a function that allows to subset an spark df given a column and a vector of values.
spark_dataframe_subset_by_column_values <- function(spark_df, spark_df_col, values, convert_base_df=FALSE){
  
  #Obtain df.
  df_mod = spark_df %>% SparkR::filter(column(spark_df_col) %in% values)
  
  #Chech wether convert to base dataframee or not.
  if(convert_base_df==TRUE){
    df_mod = SparkR::as.data.frame(df_mod)
  }
  
  #Return df.
  return(df_mod)
}

#
spark_dataframe_aggregate_by_columns_and_function_give_expression <- function(df_name, cols){
  
  #Obtain initial expression.
  spark_df_name = df_name
  exp = paste("SparkR::groupBy(",spark_df_name,sep="")
  
  #Append columns to the expression.
  for(i in 1:length(cols)){
    exp = paste(exp,",","'",cols[i],"'", sep="")
  }
  
  #End expression.
  exp = paste(exp,")",sep="")
  
  #Return.
  return(exp)
}

#Defines a function that helps the aggregations of an spark dataframe.
#spark_dataframe_aggregate_by_columns_and_function <- function(spark_df, cols_agg, col_y, fun_name, convert_base_df=FALSE){
  
  #Calcualte aggregations for one given column.
#  if(length(cols_agg)==1){
    
    #Calculate aggregation in regards to the selected function.
#    if(fun_name=='mean'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = mean(column(col_y)))
#    }else if(fun_name=='mean2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = mean2(column(col_y)))
#    }else if(fun_name=='max'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = max(column(col_y)))
#    }else if(fun_name=='max2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = max2(column(col_y)))
#    }else if(fun_name=='min'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = min(column(col_y)))
#    }else if(fun_name=='min2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = min2(column(col_y)))
#    }else if(fun_name=='sum'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1]), new_var = sum(column(col_y)))
#    }else{
      
#    }
#  }else if(length(cols_agg)==2){#Calcualte aggregations for two given column.
    
    #Calculate aggregation in regards to the selected function.
#    if(fun_name=='mean'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = mean(column(col_y)))
#    }else if(fun_name=='mean2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = mean2(column(col_y)))
#    }else if(fun_name=='max'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = max(column(col_y)))
#    }else if(fun_name=='max2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = max2(column(col_y)))
#    }else if(fun_name=='min'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = min(column(col_y)))
#    }else if(fun_name=='min2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = min2(column(col_y)))
#    }else if(fun_name=='sum'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2]), new_var = sum(column(col_y)))
#    }else{
      
#    }
#  }else if(length(cols_agg)==3){#Calcualte aggregations for two given column.
    #Calculate aggregation in regards to the selected function.
#    if(fun_name=='mean'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = mean(column(col_y)))
#    }else if(fun_name=='mean2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = mean2(column(col_y)))
#    }else if(fun_name=='max'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = max(column(col_y)))
#    }else if(fun_name=='max2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = max2(column(col_y)))
#    }else if(fun_name=='min'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = min(column(col_y)))
#    }else if(fun_name=='min2'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = min2(column(col_y)))
#    }else if(fun_name=='sum'){
#      df_agg = agg(groupBy(spark_df,cols_agg[1],cols_agg[2], cols_agg[3]), new_var = sum(column(col_y)))
#    }else{
#      
#    }
#  }else{
#    print("Too many calumns to calculate aggregation. Please select maximun 3 columns")
#  }
  
  #Process aggregation.
#  name = paste(col_y,fun_name,sep="_")
#  df_agg = withColumnRenamed(df_agg,"new_var",name)
  
  #Chech wether convert to base dataframee or not.
#  if(convert_base_df==TRUE){
#    df_agg = SparkR::as.data.frame(df_agg)
#  }
  
  #Return.
#  return(df_agg)
#}

#
spark_dataframe_aggregate_by_columns_and_function <- function(spark_df, cols_agg, col_y, fun_name, convert_base_df=FALSE){
  
  #Obtain df name.
  spark_df_name = "spark_df"
  
  #Obtain expression for aggregation.
  exp = spark_dataframe_aggregate_by_columns_and_function_give_expression(spark_df_name, cols_agg)
  #Perform aggregation.
  #Calculate aggregation in regards to the selected function.
  if(fun_name=='mean2'){
    df_agg = agg(eval(parse(text=exp)), new_var = mean(column(col_y)))
  }else if(fun_name=='max2'){
    df_agg = agg(eval(parse(text=exp)), new_var = max(column(col_y)))
  }else if(fun_name=='min2'){
    df_agg = agg(eval(parse(text=exp)), new_var = min(column(col_y)))
  }else if(fun_name=='sum2'){
    df_agg = agg(eval(parse(text=exp)), new_var = sum(column(col_y)))
  }else{
    
  }
  
  #Process aggregation.
  name = paste(col_y,fun_name,sep="_")
  df_agg = withColumnRenamed(df_agg,"new_var",name)
  
  #Chech wether convert to base dataframee or not.
  if(convert_base_df==TRUE){
    df_agg = SparkR::as.data.frame(df_agg)
  }
  
  #Return.
  SparkR::clearCache()
  SparkR::unpersist(df_agg, blocking=TRUE)
  return(df_agg)
}

#Defines a function that imputes missing values on a df column by an aggregation of values that df.
#spark_dataframe_correct_column_missing_values_by_dataframe_aggregations_beta <- function(spark_df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=FALSE){
  
  #Create folder for imputted data.
#  tryCatch({
#    dir.create("./imputed_data",)
#  },
#  error = function(e){
#    print("Folder already created")
#  }
#  )
  
  #Obtain time periods to correct data.
#  times = unique(df_agg_spark_df[,c(date_col)])
  
  #Impute iteratively.
#  for (i in 1:length(times)){
    
    #Obtain date as character.
#    date_i = as.character(times[i])
    
    #Print status,
#    print(paste("Imputting period: ",date_i,sep=""))
    
    #Subset df by time period.
#    df = spark_dataframe_subset_by_column_values(spark_df, date_col,c(date_i), TRUE)
    
    #Impute missing values in df.
#    df_imputted = dataframe_correct_column_missing_values_by_dataframe_agreggations(df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=replace)
    
    #Write df on disk.
#    write.csv(df_imputted,paste('./imputed_data/',date_i,'.csv',sep=''), row.names = FALSE)
    
    #Remove df objects from memory.
#    rm(df)
#    rm(df_imputted)
#  }
  
  #Obtain spark df from imputted data folder.
#  df_return = read.df("./imputed_data/", "csv", header="true")
  
  #Delete folder.
#  unlink("./imputed_data", recursive = TRUE)
  
  #Return
#  return(df_return)
#}

#Defines a function that obtains a timeUnit column from an spark dataframe.
spark_dataframe_date_column_calculate_spark_dataframe_timeUnit_column <- function(spark_df, df_col, timeUnit, return_df=FALSE){
  
  #Calcualte timeUnit column.
  if(timeUnit=="day"){
    spark_df_mod = withColumn(spark_df, timeUnit, SparkR::dayofweek(column(df_col))-1)  
    spark_df_mod = withColumn(spark_df_mod, "day", SparkR::cast(spark_df_mod$day, "integer")) 
  }else if(timeUnit=="month"){
    spark_df_mod = withColumn(spark_df, timeUnit, SparkR::month(column(df_col))) 
  }else if(timeUnit=="year"){
    spark_df_mod = withColumn(spark_df, timeUnit, SparkR::year(column(df_col))) 
  }else{
    
  }
  
  #Obtain column.
  if(return_df==FALSE){
    spark_df_mod = SparkR::select(spark_df_mod, timeUnit)  
  }else{
    
  }
  
  #Return,
  return(spark_df_mod)
  
}

#Defines a function that calculates from an spark df with date column, a column having the month_year column.
spark_dataframe_date_column_calculate_spark_dataframe_year_month_column <- function(spark_df, df_col, return_df=FALSE){
  
  #Obtain month and year columns.
  spark_df_mod = spark_dataframe_date_column_calculate_spark_dataframe_timeUnit_column(spark_df, df_col, "month", TRUE)
  spark_df_mod = spark_dataframe_date_column_calculate_spark_dataframe_timeUnit_column(spark_df_mod, df_col, "year", TRUE)
  spark_df_mod = withColumn(spark_df_mod, "year_month", SparkR::concat_ws(spark_df_mod$year, spark_df_mod$month, sep="_"))
  spark_df_mod$month <- NULL
  spark_df_mod$year <- NULL
  
  #Check condition.
  if(return_df==FALSE){
    spark_df_mod = SparkR::select(spark_df_mod, "year_month")  
  }else{
    
  }
  #Return spark df.
  return(spark_df_mod)
}


#Defines a function that imputes missing values on a df column by an aggregation of values that df in a monthly manner big data.
#spark_dataframe_correct_column_missing_values_monthly_by_dataframe_aggregations <- function(spark_df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=FALSE){
  
  #Create folder for imputted data.
#  if(!file.exists("imputed_data")){
#    tryCatch({
#      dir.create("./imputed_data",)
#    },
#    error = function(e){
    
#    }
#    )
#  }else{
    #Delete folder.
#    unlink("./imputed_data", recursive = TRUE)
    
    #Create folder
#    tryCatch({
#      dir.create("./imputed_data",)
#    },
#    error = function(e){
    
#    }
#    )
#  }
  
  #add months to aggregation.
#  df_agg_spark_df = dataframe_date_column_calculate_dataframe_timeUnit_column(df_agg_spark_df, date_col, "month",TRUE)
  
  #Obtain time periods to correct data (months).
#  times = unique(df_agg_spark_df[,c("month")])
  
  #Add months to spark df.
#  spark_df_mod = spark_dataframe_date_column_calculate_spark_dataframe_timeUnit_column(spark_df, date_col, "month", TRUE)
  
  #Impute iteratively.
#  for (i in 1:length(times)){
    
    #Obtain date as character.
#    date_i = as.character(times[i])
    
    #Print status of imputation.,
#    print(paste("Imputing ",'month ',date_i,sep=""))
    
    #Subset df by time period.
#    df = spark_dataframe_subset_by_column_values(spark_df_mod, "month", c(times[i]), TRUE)
    
    #Impute missing values in df.
#    df_imputted = dataframe_correct_column_missing_values_by_dataframe_agreggations(df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=replace)
#    df_imputted$month <- NULL
#    print(" - Finished Imputing")
    
    #Write df on disk.
#    print(" - Writting file")
#    write.csv(df_imputted,paste('./imputed_data/',date_i,'.csv',sep=''), row.names = FALSE)
    
    #Remove df objects from memory.
#    rm(df)
#    rm(df_imputted)
#  }
  
  #Obtain spark df from imputted data folder.
#  print("Loading imputed data")
#  df_return = read.df("./imputed_data/", "csv", header="true")
  
  #Return
#  return(df_return)
#}

#Defines a function that perform a left join between two spark dataframes having common columns.
spark_dataframe_left_join_spark_dataframe_by_identifier_columns <- function(spark_df1,spark_df2,cols1,cols2){
  
  #Perform join.
  spark_df_mod = merge(spark_df1, spark_df2, by.x = cols1, by.y = cols2, all.x=TRUE)
  
  #Obtain new columns names.
  newColsNames1 = paste(cols1,"x",sep="_")
  newColsNames2 = paste(cols2,"y",sep="_")
  
  #Remove repeated columns.
  spark_df_mod = withColumnRenamed(spark_df_mod, newColsNames1[1] ,cols1[1])
  if(length(cols1)==2){
    spark_df_mod = withColumnRenamed(spark_df_mod, newColsNames1[2] ,cols1[2]) 
  }else if(length(cols1)==3){
    spark_df_mod = withColumnRenamed(spark_df_mod, newColsNames1[2] ,cols1[2]) 
    spark_df_mod = withColumnRenamed(spark_df_mod, newColsNames1[3] ,cols1[3])
  }else{
    
  }
  spark_df_mod = SparkR::drop(spark_df_mod, newColsNames2[1])
  if(length(cols2)==2){
    spark_df_mod = SparkR::drop(spark_df_mod, newColsNames2[2])
  }else if(length(cols2)==3){
    SparkR::drop(spark_df_mod, newColsNames2[2])
    SparkR::drop(spark_df_mod, newColsNames2[3])
  }else{
    
  }
  
  #Return df.
  return(spark_df_mod)
  
}

#Defines a function that for an spark dataframe returns an identifier column.
spark_dataframe_column_row_id_from_n_row_value <- function(m, folder_name){
  
  #Create folder for session values.
  if(!file.exists(folder_name)){
    tryCatch({
      dir.create(paste("./",folder_name,sep=""))
    },
    error = function(e){
      
    }
    )
  }else{
    #Delete folder.
    unlink(paste("./",folder_name,sep=""), recursive = TRUE)
    
    #Create folder
    tryCatch({
      dir.create(paste("./",folder_name,sep=""))
    },
    error = function(e){
      
    }
    )
  }
  
  #Calcualte number of partitions.
  n_files = ceiling(m/1000000)
  
  #Create dataframes.
  if(n_files==1){
    
    #Create df column.
    row_ids = c(1:m)
    df_row_ids = data.frame(as.integer(row_ids))
    names(df_row_ids) = "row_id"
 
    #Write file on disk.
    file_name = paste("part",n_files,sep="_")
    print(paste(paste("./",folder_name,sep=""),"/",file_name,'.csv',sep=''))
    write.csv(df_row_ids, paste(paste("./",folder_name,sep=""),"/",file_name,'.csv',sep=''), row.names = FALSE)
    
    #Remove elements from memory.
    rm(row_ids)
    rm(df_row_ids)
    
  }else{
    
    #Create files until desired result. 
    for(i in 1:(n_files-1)){
      
      #Create df column.
      row_ids = seq((i-1)*1000000+1, i*1000000, by=1)
      df_row_ids = data.frame(as.integer(row_ids))
      names(df_row_ids) = "row_id"
 
      #Write file on disk.
      file_name = paste("part",i,sep="_")
      write.csv(df_row_ids, paste(paste("./",folder_name,sep=""),"/",file_name,'.csv',sep=''), row.names = FALSE)
      
      #Remove elements from memory.
      rm(row_ids)
      rm(df_row_ids)
    }
    
    #Create df column resting.
    row_ids = seq((n_files-1)*1000000+1, m, by=1)
    df_row_ids = data.frame(as.integer(row_ids))
    names(df_row_ids) = "row_id"
    
    #Write file on disk.
    file_name = paste("part",n_files,sep="_")
    write.csv(df_row_ids, paste(paste("./",folder_name,sep=""),"/",file_name,'.csv',sep=''), row.names = FALSE)
    
    #Remove elements from memory.
    rm(row_ids)
    rm(df_row_ids)
  }
  
  #Load data as spark df.
  spark_df = read.df(paste("./",folder_name,sep=""), "csv", header="true")
  spark_df = withColumn(spark_df, "row_id", SparkR::cast(spark_df$row_id, "integer"))
  spark_df = SparkR::coalesce(spark_df, 1) 
  spark_df = SparkR::orderBy(spark_df, "row_id")
  
  #Return.
  return(spark_df)
}

#Defines a method that reindex an spark_dataframe.
spark_dataframe_reindex <- function(spark_df, index_name){
  
  #Get index column.
  m = spark_dataframe_give_n_row(spark_df)
  idx_spark_df = spark_dataframe_column_row_id_from_n_row_value(m, index_name)
  
  #Get monotonically index.
  original_partitions = SparkR::getNumPartitions(spark_df)
  #print(original_partitions)
  spark_df = SparkR::coalesce(spark_df, 1)
  spark_df = withColumn(spark_df, "new_id", SparkR::monotonically_increasing_id())
  idx_spark_df = withColumn(idx_spark_df, "new_id", SparkR::monotonically_increasing_id())
  
  #Perform join,
  spark_df_mod = SparkR::join(idx_spark_df, spark_df, spark_df$new_id == idx_spark_df$new_id, "outer")
  spark_df_mod = SparkR::drop(spark_df_mod, "new_id")
  spark_df_mod = spark_dataframe_subset_by_column_nan_values(spark_df_mod, "row_id", FALSE)
  
  #Rename index column.
  spark_df_mod = withColumnRenamed(spark_df_mod, "row_id", index_name)
  
  #Come back again two number of partitions.
  spark_df_mod = SparkR::coalesce(spark_df_mod, original_partitions)
  
  #Return.
  return(spark_df_mod)
}

#Defines a function that allows to impute missing values on an spark df by using an agg from this spark df.
spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_aggregations <- function(spark_df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=FALSE){
  
  #Obtain na and non na parts in spark_df.
  spark_df_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, TRUE)
  spark_df_non_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, FALSE)
  
  #Correct missing values in na part.
  spark_df_na = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_na, df_agg_spark_df, c(date_col), c(date_col))
  spark_df_na = withColumnRenamed(spark_df_na, col_var_df_agg, paste(col_var_df,"new",sep="_"))
  #print(schema(spark_df_na))
  
  #Create new_col in df non na.
  spark_df_non_na = withColumn(spark_df_non_na, paste(col_var_df,"new",sep="_"), SparkR::column(col_var_df))
  
  #Perfom union of both spark dataframes.
  spark_df_mod = SparkR::union(spark_df_na, spark_df_non_na)
  
  
  #Check wether return new column or not.
  if(replace==FALSE){
    
  }else{
    spark_df_mod = withColumn(spark_df_mod, col_var_df , SparkR::column(paste(col_var_df,"new",sep="_")))
    spark_df_mod = SparkR::drop(spark_df_mod, paste(col_var_df,"new",sep="_"))
  }
  
  #Return
  #print(schema(spark_df_mod))
  #print(y)
  return(spark_df_mod)
}

#
spark_dataframe_correct_column_missing_values_by_spark_dataframe_monthly_aggregations <- function(spark_df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=FALSE){
  
  #Obtain year_month column.
  spark_df = spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df, date_col, TRUE)
  
  #Obtain na and non na parts in spark_df.
  spark_df_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, TRUE)
  spark_df_non_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, FALSE)
  
  #Correct missing values in na part.
  spark_df_na = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_na, df_agg_spark_df, c("year_month"), c("year_month"))
  spark_df_na = withColumnRenamed(spark_df_na, col_var_df_agg, paste(col_var_df,"new",sep="_"))
  #print(schema(spark_df_na))
  
  #Create new_col in df non na.
  spark_df_non_na = withColumn(spark_df_non_na, paste(col_var_df,"new",sep="_"), SparkR::column(col_var_df))
  
  #Perfom union of both spark dataframes.
  spark_df_mod = SparkR::union(spark_df_na, spark_df_non_na)
  
  #Remove yearm_month column.
  spark_df_mod = SparkR::drop(spark_df_mod, "year_month")
  
  #Check wether return new column or not.
  if(replace==FALSE){
    
  }else{
    spark_df_mod = withColumn(spark_df_mod, col_var_df , SparkR::column(paste(col_var_df,"new",sep="_")))
    spark_df_mod = SparkR::drop(spark_df_mod, paste(col_var_df,"new",sep="_"))
  }
  
  #Return
  return(spark_df_mod)
}

#Defines a function that gives for an sparkdf tits number of rows.
spark_dataframe_give_n_row <- function(spark_df){
  
  #Create count column.
  spark_df_mod = withColumn(spark_df, "count", 1)

  #Agg by count.
  spark_df_mod = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c("count"),"count", "sum2")
  
  #Convert sparkdf to dataframe.
  count =  SparkR::as.data.frame(spark_df_mod)
  count = count[1:1,2]

  #Return value.
  return(count)
  
}

#Defines a function that from a big spark df, creates a list with sub spark df that represents it.
list_spark_dataframes_from_spark_dataframe <- function(spark_df, idx_col, n){
  
  #Obtain list to seperate spark_df.
  m = spark_dataframe_give_n_row(spark_df)
  idx = c(1:m)
  
  #Obtain groups of indexes to split.
  ls_idx = list_vectors_from_vector(idx, n)
  ls_idx_bounds = list_vectors_give_vectors_bounds(ls_idx)
  
  #Remove objects from memory.
  rm(m)
  rm(idx)
  rm(ls_idx)
  
  ##Divide spark df.
  ls_spark_df = list()
  
  #Print process.
  print(paste("Creating slices : total ",length(ls_idx_bounds)))
  
  #Obtain sub dfs of spark df.
  for (i in 1:length(ls_idx_bounds)){
    #Print process.
    print(paste("creating slice ",i))
    
    #Subset spark dataframe by slice i.
    lb = ls_idx_bounds[[i]][1]
    ub = ls_idx_bounds[[i]][2]
    name = paste("group_",i,sep="")
    df_rn = withColumnRenamed(spark_df,idx_col,'idx')
    df = withColumn(df_rn, "cond_1", SparkR::ifelse(df_rn$idx>=lb,1,0))
    df = withColumn(df, "cond_1", SparkR::cast(df$cond_1, "integer"))
    df = withColumn(df, "cond_2", SparkR::ifelse(df_rn$idx<=ub,1,0))
    df = withColumn(df, "cond_2", SparkR::cast(df$cond_2, "integer"))
    df = withColumnRenamed(df,'idx',idx_col)
    df = withColumn(df, name, SparkR::column("cond_1")*SparkR::column("cond_2"))
    df = spark_dataframe_subset_by_column_values(df, name, c(1), FALSE)
    
    #Remove calculated columns.
    df = SparkR::drop(df, "cond_1")
    df = SparkR::drop(df, "cond_2")
    df = SparkR::drop(df, name)
    
    #Add to list.
    ls_spark_df[[i]] = df
    rm(df)
  }
  
  #Print process.
  print(paste("Finishing creating slices"))
  
  #Return
  return(ls_spark_df)
}

#Defines a method that converts an spark dataframe into a dataframe.
#It's is important to take care about memory capacity for loading.
dataframe_from_spark_dataframe <-function(spark_df){
  
  #
  spark_df_name = "new_df"
  
  #Create folder for session values.
  folder_name = "spark_dfs"
  if(!file.exists(folder_name)){
    tryCatch({
      dir.create(paste("./",folder_name,sep=""),)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Obtain columns names from spark_df.
  cols = SparkR::columns(spark_df)
  
  #Write spark_df on disk.
  path_to_file = paste("./",folder_name,"/",spark_df_name,sep="")
  write.df(spark_df, path_to_file, source="csv", "overwrite")
  
  #Load file.
  files = paste(paste("./",folder_name,"/",spark_df_name,"/",sep=""),list.files(paste("./",folder_name,"/",spark_df_name,"/",sep="")),sep="")
  files = paths_subset_by_strings(files, "csv", TRUE)
  files = files_subset_by_size(files, c(0), FALSE)
  
  #read df.
  df = ldply(files, read.csv, header = FALSE)

  #Assign colums names.
  names(df) = cols
  
  #Remove object from memory.
  rm(spark_df)
  
  #Remove create file in memory.
  unlink(path_to_file, recursive=TRUE)
  
  #Return.
  return(df)
}

#Defines a function that for a list of spark dfs and a df_nn aggregations, it calculates a new df with the nearest neighbor feature.
dataframe_k_nearest_neighbors_agreggations_from_list_spark_dataframes_dataframe_k_nearest_neighbors <- function(df_nn, list_df_r_mul_fil, cols1, cols2, cols_obj, agg_cols, feature_name, fun){
  
  #Create folder for session values.
  folder_name = "df_knn_aggs"
  if(!file.exists(folder_name)){
    tryCatch({
      dir.create(paste("./",folder_name,sep=""),)
    },
    error = function(e){
      
    }
    )
  }else{
    #Delete folder.
    unlink(paste("./",folder_name,sep=""), recursive = TRUE)
    
    #Create folder
    tryCatch({
      dir.create(paste("./",folder_name,sep=""),)
    },
    error = function(e){
      
    }
    )
  }
  
  #Print process.
  print(paste("Starting calculation knn aggregations"))
  
  #Iterate over spark list.
  for (i in 1:length(list_df_r_mul_fil)){
    
    #Print process.
    print(paste("working on slice ",i))
    
    #Obtain df_i in list.
    df_i = dataframe_from_spark_dataframe(list_df_r_mul_fil[[i]])
   
    #Calculate aggregations in df.
    df_i_agg = dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors(df_nn, df_i, cols1, cols2, cols_obj, agg_cols, feature_name, fun)
  
    #write df in disk.
    file_name = paste("df",i,sep="_")
    write.csv(df_i_agg, paste(paste("./",folder_name,sep=""),"/",file_name,'.csv',sep=''), row.names = FALSE)
    
    #Remove objects from memory.
    rm(df_i)
    rm(df_i_agg)
    
  }
  
  #Print process.
  print(paste("Finish calculating knn aggregations"))
  
  #Load all data.
  path = paste("./",folder_name,"/",sep="")
  df_agg = read_dataframes_stars_raster_objects_on_disk(path)
  print(head(df_agg))
  
  #Return.
  return(df_agg)
}

#Defines a function that extract the knn feature from y_m date, and df_nn with neighbors and an spark dataframe containing the moids data.
dataframe_k_nearest_neighbors_agreggations_month_from_spark_dataframe_dataframe_k_nearest_neighbors <- function(df_nn, spark_df_r_multi,cols1, cols2, cols_obj, agg_cols, feature_name, fun, y_m_date){
  
  #Print process.
  print(paste("Starting knn feature calculation"))
  
  #Filter dataframe by year-month.
  spark_df_r_multi_fil = spark_dataframe_subset_by_column_values(spark_df_r_multi, "year_month", c(y_m_date))
  spark_df_r_multi_fil = SparkR::drop(spark_df_r_multi_fil,"year_month") 
  
  #Obtain list of spark_df.S
  #ls_spark_df_r_multi_fil = list_spark_dataframes_from_spark_dataframe(spark_df_r_multi_fil, idx_spark_df_r_multi, 1)
  df_r_multi_fil = dataframe_from_spark_dataframe(spark_df_r_multi_fil)
  
  #Obtain df aggregations.
  #df_nn_agg_fil = dataframe_k_nearest_neighbors_agreggations_from_list_spark_dataframes_dataframe_k_nearest_neighbors(df_nn, ls_spark_df_r_multi_fil, cols1, cols2, cols_obj, agg_cols, feature_name, fun)
  df_nn_agg_fil = dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors(df_nn,df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun)
  
  #Remove objects from memory.
  rm(spark_df_r_multi_fil)
  #rm(ls_spark_df_r_multi_fil)
  
  #Print process.
  print(paste("Finishing knn feature calculation"))
  
  #Return.
  return(df_nn_agg_fil)
  
}

#Defines a function that creates a knn feature by using the an df_nn with aggregations and an spark dataframe containing the data.
spark_dataframe_k_nearest_neighbors_agreggations_monthly_from_spark_dataframe_dataframe_k_nearest_neighbors <- function(df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun){
  
  #Create directory.
  if(!file.exists("sparK_df_nn_aggs")){
    tryCatch({
      dir.create("./sparK_df_nn_aggs",)
    },
    error = function(e){
      
    }
    )
  }else{
    #Delete folder.
    unlink("./sparK_df_nn_aggs", recursive = TRUE)
    
    #Create folder
    tryCatch({
      dir.create("./sparK_df_nn_aggs",)
    },
    error = function(e){9
      
    }
    )
  }
  
  #Obtain year month column.
  df_r_multi_mod = spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df_r_multi,cols2[1], TRUE)
  
  #Obtain periods.
  times = spark_dataframe_column_give_unique_values(df_r_multi_mod, "year_month")
  
  #Calculates aggregations periodically(monthly).
  for(i in 1:length(times)){
    
    #Print status.
    print(paste("Working on period ",times[i],sep=""))
    
    #Obtain df aggregations for period.
    df_i = dataframe_k_nearest_neighbors_agreggations_month_from_spark_dataframe_dataframe_k_nearest_neighbors(df_nn, df_r_multi_mod, cols1, cols2, cols_obj, agg_cols, feature_name, fun, times[i])
    
    #Print status.
    print(paste("Writting on dik data of period ",times[i],sep=""))
    
    #Write file.
    write.csv(df_i,paste('./sparK_df_nn_aggs/',times[i],'.csv',sep=''), row.names = FALSE)
    
    #Remove df objects from memory.
    rm(df_i)
    
    #Print status.
    print(paste("Finishing work on period ",times[i],sep=""))
    
  }
  
  #Obtain spark df from imputted data folder.
  print("Loading spark's knn aggregated data")
  
  #Load data.
  df_return = read.df("./sparK_df_nn_aggs/", "csv", header="true")
  
  #Return
  return(df_return)
}

#Defines a function that convert a spark df into a sparkly df.
#Attention. An sparkly session must be opened out of the context of the cluster, and will be only available as local.
sparkly_dataframe_from_spark_dataframe <-function(spark_df, spark_df_name, sparklyr_local_session){
  
  #Create folder for session values.
  folder_name = "spark_dfs"
  if(!file.exists(folder_name)){
    tryCatch({
      dir.create(paste("./",folder_name,sep=""),)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Obtain columns names from spark_df.
  cols = SparkR::columns(spark_df)
  
  #Write spark_df on disk.
  path_to_file = paste("./",folder_name,"/",spark_df_name,sep="")
  #spark_df = SparkR::coalesce(spark_df,1)
  write.df(spark_df, path_to_file, source="parquet", "overwrite")
  
  #Load file as sparklyR.
  files = paste("./",folder_name,"/",spark_df_name,"/*.parquet",sep="")
  
  #Load spark_df as sparklydf.
  sparkly_df = sparklyr::spark_read_parquet(sparklyr_local_session, name=spark_df_name, path=files, memory = FALSE)
  
  #Remove object from memory.
  rm(spark_df)
  
  #Retunr df.
  return(sparkly_df)
}

#
modis_data_in_calendar_date_is_complete <- function(files_, tiles, date){
  
  #Obtain files in date date
  files_from_selected_date = modis_data_subset_by_dates(files_, date, date)
  
  #Check.
  if(length(tiles)==length(files_from_selected_date)){
    return(TRUE)
  }else{
    print(paste("The lenght of found files in the date ",date, " is : ",length(files_from_selected_date),sep=""))
    print(files_from_selected_date)
    return(FALSE)
  }
  
}

#
modis_data_in_year_month_is_complete <- function(files, tiles, year_month){
  
  #Obtain files.
  files_ = files
  
  #Filter by tiles.
  files_ = modis_data_subset_by_tiles(files_, tiles)
  
  #Filter by year_month.
  files_ = modis_data_subset_by_year_month(files_, year_month)
  
  #Obtain unique dates in files.
  dates = modis_data_give_unique_calendar_dates(files_)
  
  #Check condttions.
  cond = TRUE
  days = month_give_number_of_days(year_month_give_month(year_month))
  print(paste("Checking number of days in period ",year_month,sep=""))
  if(days!=length(dates)){
    print(paste("Period ",year_month," does not contain ",days," days",sep = ""))
    cond=FALSE
  }
  
  #Check per date.
  for (i in 1:length(dates)){
    print(paste("Checking rasters on period ",dates[i],sep=""))
    cond_i = modis_data_in_calendar_date_is_complete(files_,tiles, dates[i])
    if(cond_i==FALSE){
      cond = cond_i
    }
  }
  
  #Return.
  return(cond)
}

#
modis_data_in_year_months_is_complete <-function(path_modis_data, tiles){
  #Obtain all files.
  files = folder_give_subfolders_files(path_modis_data)
  
  #Obtain unique periods in files.
  year_months = modis_data_give_unique_year_months(files)
  
  #For each period check conditions.
  cond = c()
  for (i in 1:length(year_months)){
    cond_i = modis_data_in_year_month_is_complete(files, tiles, year_months[i])
    cond = c(cond,cond_i)
  }
  
  #Return.
  cond = all(cond)
  return(cond)
}

#
write_modis_dataframes_stars_raster_objects_aqua_and_terra_months_on_disk <- function(path_to_data, dataset, tiles, name_r1, name_r2, israel_boundaries, year_months, variables, calculate_utc_overpass_times=TRUE){
  
  #Obtain paths to preprocessed data.
  print("v1")
  path_modis_preprocessed_1 = paste(path_to_data,"/",dataset,"_modis_",name_r1,"/preprocessed", sep="")
  path_modis_preprocessed_2 = paste(path_to_data,"/",dataset,"_modis_",name_r2,"/preprocessed", sep="")

  #Obtain paths to postprocessed data.
  path_modis_postprocessed_1 = paste(path_to_data,"/",dataset,"_modis_",name_r1,"/postprocessed", sep="")
  path_modis_postprocessed_2 = paste(path_to_data,"/",dataset,"_modis_",name_r2,"/postprocessed", sep="")
  
  #Obtain all files in instruments.
  all_files_1 = folder_give_subfolders_files(path_modis_preprocessed_1)
  all_files_2 = folder_give_subfolders_files(path_modis_preprocessed_2)
  print(all_files_1)
  print(all_files_2)
  
  #Filter files by tiles.
  all_files_1 = modis_data_subset_by_tiles(all_files_1, tiles)
  all_files_2 = modis_data_subset_by_tiles(all_files_2, tiles)
    
  #Obtain all periods to extract data.
  print("v1.1")
  print(path_modis_preprocessed_1)
  print(path_modis_preprocessed_2)
  year_months_1 = modis_data_give_unique_year_months(all_files_1)
  print("v1.2")
  year_months_2 = modis_data_give_unique_year_months(all_files_2)
  print("v2")
  
  #Write files for each period.
  for (i in 1:length(year_months)){
    #Print process.
    print("v3")
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Obtain paths to periods.
    path_modis_data_preprocessed_1_period = paste(path_modis_preprocessed_1,"/",year_months[i],sep="")
    path_modis_data_preprocessed_2_period = paste(path_modis_preprocessed_2,"/",year_months[i],sep="")
    
    #Create folders in postprocessed folders.
    folder_create_subfolder(path_modis_postprocessed_1,year_months[i])
    
    #Define path to postprocessed data.
    path_modis_data_postprocessed_period = paste(path_modis_postprocessed_1,"/",year_months[i],sep="")
    
    #Subset files in year_month.
    files_i_1 = modis_data_subset_by_year_month(all_files_1, year_months[i])
    files_i_2 = modis_data_subset_by_year_month(all_files_2, year_months[i])
    
    #Obtain calendar dates in files.
    dates_in_files_from_selected_tiles_1 = modis_data_give_unique_calendar_dates(files_i_1)
    dates_in_files_from_selected_tiles_2 = modis_data_give_unique_calendar_dates(files_i_2)
   
    #Filter files by calendar dates of interest.
    files_from_selected_dates_1 = modis_data_subset_by_dates(files_i_1, dates_in_files_from_selected_tiles_1[1],dates_in_files_from_selected_tiles_1[length(dates_in_files_from_selected_tiles_1)])
    files_from_selected_dates_2 = modis_data_subset_by_dates(files_i_2, dates_in_files_from_selected_tiles_2[1],dates_in_files_from_selected_tiles_2[length(dates_in_files_from_selected_tiles_2)])
    unique_dates_in_files_from_selected_dates_1 = modis_data_give_unique_calendar_dates(files_from_selected_dates_1)
    unique_dates_in_files_from_selected_dates_2 = modis_data_give_unique_calendar_dates(files_from_selected_dates_2)
    
    #Obtain intersection of unions.
    unique_dates_in_files_from_selected_dates = intersect(as.character(unique_dates_in_files_from_selected_dates_1), as.character(unique_dates_in_files_from_selected_dates_2))
    unique_dates_in_files_from_selected_dates = as.Date(unique_dates_in_files_from_selected_dates)
    
    print("v4")
    #Write data.
    write_modis_dataframes_stars_raster_objects_aqua_and_terra_month_on_disk(name_r1, name_r2, files_from_selected_dates_1, files_from_selected_dates_2, path_modis_data_preprocessed_1_period, path_modis_data_preprocessed_2_period, israel_boundaries, unique_dates_in_files_from_selected_dates , variables, path_modis_data_postprocessed_period, calculate_utc_overpass_times)
    print("v5")  
  }
  print("Finishing writting files")
}

#
era5_data_in_year_month_is_complete <- function(files, year_month){
  
  #Filter by year_month.
  files = era5_data_subset_by_year_month(files, year_month)
  
  #Obtain unique dates in files.
  dates = era5_data_give_unique_calendar_dates(files)
  
  #Check condttions.
  cond = TRUE
  days = month_give_number_of_days(year_month_give_month(year_month))
  print(paste("Checking number of days in period ",year_month,sep=""))
  if(days!=length(dates)){
    print(paste("Period ",year_month," does not contain ",days," days",sep = ""))
    cond=FALSE
    print(dates)
  }
  
  #Return.
  return(cond)
}

#
era5_data_in_year_months_is_complete <-function(path_era5_data){
  
  #Obtain all files.
  files = folder_give_subfolders_files(path_era5_data)
  
  #Obtain unique periods in files.
  year_months = era5_data_give_unique_year_months(files)
  
  #For each period check conditions.
  cond =TRUE
  for (i in 1:length(year_months)){
    cond_i = era5_data_in_year_month_is_complete(files, year_months[i])
    cond = cond_i
  }
  
  #Return.
  return(cond)
}

#
write_era5_dataframes_stars_raster_objects_months_on_disk <- function(path_to_data, dataset, shapefile, year_months, variables, r_modis_template, agg_by_date=FALSE){
  
  #Obtain paths to preprocessed data.
  print("k1")
  path_era5_preprocessed = paste(path_data,"/",dataset,"_era5/preprocessed", sep="")
  
  #Obtain paths to postprocessed data
  path_era5_postprocessed = paste(path_data,"/",dataset,"_era5/postprocessed", sep="")
  
  #Obtain all files in instruments.
  print("k2")
  all_files = folder_give_subfolders_files(path_era5_preprocessed)
  all_files = paths_subset_by_strings(all_files, c("r_era5_temp"))
  
  #Obtain all periods to extract data.
  print(all_files)
  year_months_1 = era5_data_give_unique_year_months(all_files)
  #print(year_months_1)
  #print(year_months)
  #print(year_months_1)
  year_months = intersect(year_months_1, year_months)
  
  #extract year.
  year = unique(year_months_give_year(year_months))
  print(year)
  print("k3")
  #Write files for each period.
  for (i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Obtain paths to periods.
    print("v1")
    path_era5_preprocessed_period = paste(path_era5_preprocessed,"/",year,"/",year_months[i],sep="")
    print(path_era5_preprocessed_period)
    #Create folders in postprocessed folder.
    print("v2")
    folder_create_subfolder(path_era5_postprocessed,year_months[i])
    
    #Define path to postprocessed data.
    print("v3")
    path_era5_postprocessed_period = paste(path_era5_postprocessed,"/",year_months[i],sep="")
    print(path_era5_postprocessed_period)
    #Subset files in year_month.
    print("v4")
    files_i = era5_data_subset_by_year_month(all_files, year_months[i])
    print(files_i)
    #Obtain calendar dates in files.
    print("v5")
    dates_in_files = era5_data_give_unique_calendar_dates(files_i)
    print(dates_in_files)
    #Filter files by calendar dates of interest.
    print("v6")
    files_from_selected_dates = era5_data_subset_by_dates(files_i, dates_in_files[1],dates_in_files[length(dates_in_files)])
    print(files_from_selected_dates)
    print("v7")
    unique_dates_in_files_from_selected_dates = era5_data_give_unique_calendar_dates(files_from_selected_dates)
    
    #Write data.
    print("v8")
    write_era5_dataframes_stars_raster_objects_on_disk(files_from_selected_dates, path_era5_preprocessed_period,shapefile, unique_dates_in_files_from_selected_dates, variables, r_modis_template ,path_era5_postprocessed_period, agg_by_date)
   
    print("v9")
  }
  print("Finishing writting files")
}

#
modis_data_create_list_stars_rasters_from_files_shapefile_modis_template <- function(files_from_selected_dates,path_modis_data, israel_32636, unique_dates_in_files_from_selected_dates, variables, r_modis_template){
  
  #Obtan list of rasters.
  ls_r = modis_data_create_list_stars_rasters_imp(files_from_selected_dates,path_modis_data, israel_32636, unique_dates_in_files_from_selected_dates, variables)
  
  #Adjust each raster to r_modis_template.
  ls_r_new <- foreach(i = 1:length(ls_r)) %dopar%{
    st_warp(ls_r[[i]],r_modis_template, crs = st_crs(r_modis_template))
  }
  
  #Return list.
  return(ls_r_new)
}

#
modis_data_8_16_days_create_list_list_stars_rasters_aqua_and_terra_month <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, year_month, variables, r_modis_template){
  #Identifying satellite's data order.
  name_ls_r1 = name_r1
  name_ls_r2 = name_r2
  
  #Filter files by year month.
  files_from_selected_dates_r1_mod = modis_data_subset_by_year_month(files_from_selected_dates_r1, year_month)
  files_from_selected_dates_r2_mod = modis_data_subset_by_year_month(files_from_selected_dates_r2, year_month)
  
  #Find unique dates in year month.
  unique_dates_1 = modis_data_give_unique_calendar_dates(files_from_selected_dates_r1_mod)
  unique_dates_2 = modis_data_give_unique_calendar_dates(files_from_selected_dates_r2_mod)
  
  #Obtain firs satellite data.
  ls_r_multiband_r1 = modis_data_create_list_stars_rasters_from_files_shapefile_modis_template(files_from_selected_dates_r1_mod ,path_r1, israel_boundaries, unique_dates_1, variables, r_modis_template)
  print("Finish R1")
  
  #Obtain Second satellite data.
  ls_r_multiband_r2 = modis_data_create_list_stars_rasters_from_files_shapefile_modis_template(files_from_selected_dates_r2_mod ,path_r2, israel_boundaries, unique_dates_2, variables, r_modis_template)
  print("Finish R2")
  
  #Obtain list of two lists.
  ls_ls = list()
  ls_ls[[1]] = ls_r_multiband_r1
  ls_ls[[2]] = ls_r_multiband_r2
  
  #Return.
  return(ls_ls)
  
}

#
list_list_stars_rasters_aqua_and_terra_month_give_dataframe <- function(ls_ls){
  
  #Obtain dataframe per list.
  df_1 = list_stars_raster_objects_give_dataframe(ls_ls[[1]])
  df_2 = list_stars_raster_objects_give_dataframe(ls_ls[[2]])
  
  #Append dataframes.
  df = rbind(df_1, df_2)
  
  #Return.
  return(df)
  
}

#
write_modis_dataframes_8_16_days_stars_rasters_aqua_and_terra_month_on_disk <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, year_month, variables, r_modis_template, path_saving_modis_data){
  
  #Obtain ls_ls.
  ls_ls = modis_data_8_16_days_create_list_list_stars_rasters_aqua_and_terra_month(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries, year_month, variables, r_modis_template)
  
  #Create dataframe.
  df = list_list_stars_rasters_aqua_and_terra_month_give_dataframe(ls_ls)
  
  #write on disk.
  path = paste(path_saving_modis_data,"/df_r_modis_",year_month,".csv",sep="")
  write.csv(df,path, row.names = FALSE)
}

#
write_modis_dataframes_8_16_days_stars_rasters_aqua_and_terra_months_on_disk <- function(path_to_data, dataset, tiles, name_r1, name_r2, israel_boundaries, year_months, variables, r_modis_template){
  
  #Obtain paths to preprocessed data.
  path_modis_preprocessed_1 = paste(path_data,"/",dataset,"_modis_",name_r1,"/preprocessed", sep="")
  path_modis_preprocessed_2 = paste(path_data,"/",dataset,"_modis_",name_r2,"/preprocessed", sep="")
  
  #Obtain paths to postprocessed data.
  path_modis_postprocessed_1 = paste(path_data,"/",dataset,"_modis_",name_r1,"/postprocessed", sep="")
  path_modis_postprocessed_2 = paste(path_data,"/",dataset,"_modis_",name_r2,"/postprocessed", sep="")
  
  #Obtain all files in instruments.
  all_files_1 = folder_give_subfolders_files(path_modis_preprocessed_1)
  all_files_2 = folder_give_subfolders_files(path_modis_preprocessed_2)
  
  #Filter files by tiles.
  all_files_1 = modis_data_subset_by_tiles(all_files_1, tiles)
  all_files_2 = modis_data_subset_by_tiles(all_files_2, tiles)
  
  #Obtain all periods to extract data.
  year_months_1 = modis_data_give_unique_year_months(all_files_1)
  year_months_2 = modis_data_give_unique_year_months(all_files_2)
  year_months_data = intersect(year_months_1, year_months_2)
  year_months = intersect(year_months_data ,year_months)
  
  #Write files for each period.
  for (i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Obtain paths to periods.
    path_modis_data_preprocessed_1_period = paste(path_modis_preprocessed_1,"/",year_months[i],sep="")
    path_modis_data_preprocessed_2_period = paste(path_modis_preprocessed_2,"/",year_months[i],sep="")
    
    #Create folders in postprocessed folders.
    folder_create_subfolder(path_modis_postprocessed_1,year_months[i])
    
    #Define path to postprocessed data.
    path_modis_data_postprocessed_period = paste(path_modis_postprocessed_1,"/",year_months[i],sep="")
    
    #Subset files in year_month.
    files_i_1 = modis_data_subset_by_year_month(all_files_1, year_months[i])
    files_i_2 = modis_data_subset_by_year_month(all_files_2, year_months[i])
    
    #Write data.
    write_modis_dataframes_8_16_days_stars_rasters_aqua_and_terra_month_on_disk(name_r1, name_r2, files_i_1, files_i_2, path_modis_data_preprocessed_1_period, path_modis_data_preprocessed_2_period, israel_boundaries, year_months[i], variables, r_modis_template, path_modis_data_postprocessed_period)
  }
  print("Finishing writting files")
  
}

#
sparkly_dataframe_give_types <- function(sparkly_df){
  
  #Obtain types schema.
  schema = sdf_schema(sparkly_df)
  
  #Obtain names and types.
  names = c()
  types = c()
  for (i in 1:length(schema)){
    names = c(names,schema[[i]][1] )
    types = c(types,schema[[i]][2])
  }
  
  names = unlist(names)
  names = unname(names)
  types = unlist(types)
  types = unname(types)
  
  #Conveert to dataframe.
  df_types = data.frame(Variable_names=names, Data_types=types)
  
  #Return.
  return(df_types)
}

#
sparkly_dataframe_give_n_nan_percent <- function(sparkly_df){
  
  #Count nan values in columns.
  nan_sparkly_df = (sparkly_df %>% 
                      dplyr::mutate_all(is.na) %>%
                      dplyr::mutate_all(as.numeric) %>%
                      dplyr::summarise_all(sum) %>%
                      dplyr::collect())/sparklyr::sdf_nrow(sparkly_df)
  
  #Convert to dataframe.
  df = as.data.frame(t(nan_sparkly_df))
  names(df) = c("Nan_percent")
  rownames(df) = 1:nrow(df)
  
  #Return.
  return(df)
}

#
sparkly_dataframe_column_give_n_unique_values <-function(sparkly_df, col){
  
  #Calcualte unique values.
  colname = col
  colname = sym(colname)
  n <- sparkly_df %>% 
    sparklyr::select(colname) %>% sparklyr::distinct() %>% dplyr::count() %>% sparklyr::collect() %>%
    unlist %>% as.vector
  
  #Return.
  return(n)
  
}

#
sparkly_dataframe_give_unique_values <-function(sparkly_df){
  
  #Obtain names and ypes.
  df_types = sparkly_dataframe_give_types(sparkly_df)
  names = df_types[,c("Variable_names")]
  types = df_types[,c("Data_types")]
  
  #Obtain type per col.
  uniques = c()
  for(i in 1:length(names)){
    
    if(types[i]=="DoubleType"){
      unique_i = "real_variable"
    }else{
      unique_i = sparkly_dataframe_column_give_n_unique_values(sparkly_df, names[i])
    }
    uniques = c(uniques, unique_i)
  }
  
  #Return df types.
  df_uniques = data.frame(Unique_values=uniques)
  return(df_uniques)
}

#
sparkly_dataframe_give_info <- function(sparkly_df, as_sparklyR=FALSE, sc=NULL){
  
  #Obtain types.
  print("calculating types")
  df_types = sparkly_dataframe_give_types(sparkly_df)
  
  #Obtain percent nan in columns.
  print("calculating nan percents")
  df_nan_percent = sparkly_dataframe_give_n_nan_percent(sparkly_df)
  
  #Obtain count of unique values.
  print("calculating uniques")
  df_uniques = sparkly_dataframe_give_unique_values(sparkly_df)
  
  #Bind results.
  df_to_return = cbind(df_types, df_nan_percent)
  df_to_return = cbind(df_to_return, df_uniques)
  
  #Check condition.
  if(as_sparklyR==TRUE){
    df_to_return = sparklyr::sdf_copy_to(sc, df_to_return, "sparkly_df_info")
  }
  
  #Return.
  return(df_to_return)
}

#
#Check unique values in id and new_time columns.
#ids = distinct(select(df_agg, df_agg$id))
#times = distinct(select(df_agg, df_agg$new_time))
#n_ids = SparkR::collect(SparkR::select(df_agg, SparkR::countDistinct(df_agg$id)))
#n_times = SparkR::collect(SparkR::select(df_agg, SparkR::countDistinct(df_agg$new_time)))
#spark_dataframe_column_give_n_unique_values <- function(spark_df, column){
  
  #Calculate n unique values in column.
#  n = spark_dataframe_column_give_unique_values(spark_df, column)
#  n = length(n)
  
  #Return..
#  return(n)
  
#}

#
spark_dataframe_column_give_n_unique_values <- function(spark_df, column){
  #Calculate n of unique valuees.
  n = SparkR::collect(SparkR::select(spark_df, SparkR::countDistinct(SparkR::column(column))))
  n = n[1:1,1]
  #Return.
  return(n)
}

#
#spark_dataframe_give_info <- function(spark_df, spark_df_name, sc){
  
  #Convert spark df to sparkly_df.
#  print("Converting spark_df to sparkly_df")
#  sparkly_df = sparkly_dataframe_from_spark_dataframe(spark_df, spark_df_name, sc)
  
  #Calculate info.
#  print("Obtaining sparkly_df_info")
#  df_info = sparkly_dataframe_give_info(sparkly_df)
  
  #Convert df to sparkr df.
#  print("Converting sparkly_info into spark_df type")
  #name = paste(spark_df_name, "_info",sep="")
#  spark_df_mod = createDataFrame(df_info)
  
  #Return.
#  return(spark_df_mod)
#}

#
#spark_dataframe_column_give_n_nan_values <- function(spark_df, col){
  
  #Obtain n row.
#  n_row = spark_dataframe_give_n_row(spark_df)
  
  #Obtain n rows in nan values df.
#  spark_df_mod = spark_dataframe_subset_by_column_nan_values(spark_df ,col, by_na = TRUE)
#  n_row_mod = spark_dataframe_give_n_row(spark_df_mod)
#  if(is.null(n_row_mod[[1]])){
#    n_row_mod =0 
#  }
  
  #Calculate nan percent.
#  nan_percent = n_row_mod/n_row
  
  #Return df.
#  return(nan_percent)
  
#}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression <- function(cols, symbol_expresion){
  
  #Obtain initial expression.
  col_init = cols[1]
  exp = paste("SparkR::column(","'",col_init,"')",sep="")
  
  #Calculate complete expression.
  for (i in 2:length(cols)){
    exp_i = paste(symbol_expresion,"","SparkR::column(","'",cols[i],"')",sep="")
    exp = paste(exp, exp_i, sep="")
  }
  
  #Return.
  return(exp)
}

#
spark_dataframe_give_types <- function(spark_df){
  
  #Obtain columns.
  cols = SparkR::columns(spark_df)
  
  #Get types.
  types = SparkR::coltypes(spark_df)
  
  new_types = c()
  #Translate types to spark langaguage.
  for (i in 1:length(types)){
    new_type_i = spark_dataframe_type_from_dataframe_type(types[i])
    new_types = c(new_types, new_type_i)  
  }
  
  #Create df.
  df_types = data.frame(Variable_names=cols, Data_types=new_types)
  
  #Return.
  return(df_types)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column <- function(spark_df, cols){
  
  #Obtain df
  spark_df_mod = spark_df
  
  #change DateType columns to string.
  spark_df_mod_1 = SparkR::select(spark_df, cols)
  df_types = spark_dataframe_give_types(spark_df_mod_1)
  types = df_types[,c("Data_types")]
  for (i in 1:length(types)){
    if(types[i]=="DateType"){
      spark_df_mod = withColumn(spark_df_mod, cols[i], SparkR::cast(column(cols[i]), "String"))
    }
  }
  
  #Calculate binary conditions.
  names = c()
  for(i in 1:length(cols)){
    name = paste("cond_",i,sep="")
    spark_df_mod = withColumn(spark_df_mod, name, SparkR::ifelse(isNotNull(column(cols[i])),1,0))
    names = c(names,name)
  }
  
  #Obtain expresion for sum of condition columns.
  exp_conds = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression(names, "+")
  
  #Calculate sum of condition columns.
  spark_df_mod = SparkR::withColumn(spark_df_mod, 'sum_conds', eval(parse(text=exp_conds)))
  
  #Drop condtion columns.
  spark_df_mod = SparkR::drop(spark_df_mod, names)

  #Adjust null values to 0
  new_cols = c()
  for (i in 1:length(cols)){
    new_col = paste(cols[i],"_new",sep="")
    spark_df_mod = withColumn(spark_df_mod, new_col, SparkR::ifelse(isNotNull(column(cols[i])),column(cols[i]),0))
  }
  
  #Return date types columns to original type.
  spark_df_mod_2 = SparkR::select(spark_df, cols)
  df_types = spark_dataframe_give_types(spark_df_mod_2)
  types = df_types[,c("Data_types")]
  for (i in 1:length(types)){
    if(types[i]=="DateType"){
      spark_df_mod = withColumn(spark_df_mod, cols[i], SparkR::cast(column(cols[i]), "Date"))
    }
  }
  
  #Return spark df with modifications.
  return(spark_df_mod)
  
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_conds_columns <- function(spark_df, cols){
  
  #Obtain df
  spark_df_mod = spark_df

  #change DateType columns to string.
  df_types = spark_dataframe_give_types(spark_df_mod)
  types = df_types[,c("Data_types")]
  for (i in 1:length(types)){
    if(types[i]=="DateType"){
      spark_df_mod = withColumn(spark_df_mod, cols[i], SparkR::cast(column(cols[i]), "String"))
    }
  }
  
  #Calculate binary conditions.
  names = c()
  for(i in 1:length(cols)){
    name = paste(cols[i],"_new",sep="")
    spark_df_mod = withColumn(spark_df_mod, name, SparkR::ifelse(isNotNull(column(cols[i])),1,0))
    names = c(names,name)
  }
  
  #Return date types columns to original type.
  #change DateType columns to string.
  df_types = spark_dataframe_give_types(spark_df)
  types = df_types[,c("Data_types")]
  for (i in 1:length(types)){
    if(types[i]=="DateType"){
      spark_df_mod = withColumn(spark_df_mod, cols[i], SparkR::cast(column(cols[i]), "Date"))
    }
  }

  #Return spark df with modifications.
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_sum2 <- function(spark_df, cols, new_var_name, delete_cols = FALSE){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Modify dataframe columns.
  cols_mod = c()
  if(vector_string_contain_dot(names(spark_df_mod))){
    new_cols = c()
    for(i in 1:length(names(spark_df_mod))){
      if(string_contains_dot(names(spark_df_mod)[i])){
        new_col_i = string_char_replace_char(names(spark_df_mod)[i], "\\.", "_")
        new_cols = c(new_cols, new_col_i)
        cols_mod = c(cols_mod, new_col_i)
      }else{
        new_cols = c(new_cols, names(spark_df_mod)[i])
      }
    }
  }else{
    new_cols = names(spark_df_mod)
  }
  names(spark_df_mod) = new_cols
  
  #Modify argument columns.
  if(vector_string_contain_dot(cols)){
    cols2 = c()
    for(i in 1:length(cols)){
      if(string_contains_dot(cols[i])){
        cols2_i = string_char_replace_char(cols[i], "\\.", "_")
        cols2 = c(cols2, cols2_i)
      }else{
        cols2 = c(cols2, cols[i])
      }
    }
    cols = cols2
  }

  #Adjust spark df dataframe.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column(spark_df_mod, cols)
  
  #Obtain expression for sum.
  new_cols = paste(cols,"_new", sep="")
  exp_sum2 = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression(new_cols, "+")
  
  #Calculate sum
  spark_df_mod = SparkR::withColumn(spark_df_mod, new_var_name, eval(parse(text=exp_sum2)))
  spark_df_mod = withColumn(spark_df_mod, new_var_name, SparkR::ifelse(column(new_var_name)!=0,column(new_var_name),NA))
  
  #Delete new columns.
  spark_df_mod = SparkR::drop(spark_df_mod, "sum_conds")
  spark_df_mod = SparkR::drop(spark_df_mod, new_cols)
  

  #Check condition.
  if(delete_cols==TRUE){
    spark_df_mod = SparkR::drop(spark_df_mod, cols) 
  }
  
  #Return to normal modified columns.
  if(length(cols_mod)!=0){
    for (i in 1:length(cols_mod)){
      names(spark_df_mod)[names(spark_df_mod)==cols_mod[i]] = string_char_replace_char(cols_mod[i], "_", "\\.")
    }
  }
  
  #Return spark df.
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_mean2 <- function(spark_df, cols,new_var_name, delete_cols=FALSE){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Modify dataframe columns.
  cols_mod = c()
  if(vector_string_contain_dot(names(spark_df_mod))){
    new_cols = c()
    for(i in 1:length(names(spark_df_mod))){
      if(string_contains_dot(names(spark_df_mod)[i])){
        new_col_i = string_char_replace_char(names(spark_df_mod)[i], "\\.", "_")
        new_cols = c(new_cols, new_col_i)
        cols_mod = c(cols_mod, new_col_i)
      }else{
        new_cols = c(new_cols, names(spark_df_mod)[i])
      }
    }
  }else{
    new_cols = names(spark_df_mod)
  }
  names(spark_df_mod) = new_cols
  
  #Modify argument columns.
  if(vector_string_contain_dot(cols)){
    cols2 = c()
    for(i in 1:length(cols)){
      if(string_contains_dot(cols[i])){
        cols2_i = string_char_replace_char(cols[i], "\\.", "_")
        cols2 = c(cols2, cols2_i)
      }else{
        cols2 = c(cols2, cols[i])
      }
    }
    cols = cols2
  }
  
  #Adjust spark df dataframe.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column(spark_df_mod, cols)

  #Obtain expression for sum.
  new_cols = paste(cols,"_new", sep="")
  exp_sum2 = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression(new_cols, "+")
  
  #Calculate sum.
  spark_df_mod = SparkR::withColumn(spark_df_mod, new_var_name, eval(parse(text=exp_sum2)))
  spark_df_mod = withColumn(spark_df_mod, new_var_name, SparkR::ifelse(column(new_var_name)!=0,column(new_var_name),NA))
  
  #Calculate average.
  spark_df_mod = withColumn(spark_df_mod, new_var_name, SparkR::ifelse(isNotNull(column(new_var_name)),SparkR::column(new_var_name)/SparkR::column("sum_conds"),column(new_var_name)))
  
  #Delete new columns.
  spark_df_mod = SparkR::drop(spark_df_mod, "sum_conds")
  spark_df_mod = SparkR::drop(spark_df_mod, new_cols)
  
  #Check condition.
  if(delete_cols==TRUE){
    spark_df_mod = SparkR::drop(spark_df_mod, cols) 
  }
  
  #Return to normal modified columns.
  if(length(cols_mod)!=0){
    for (i in 1:length(cols_mod)){
      names(spark_df_mod)[names(spark_df_mod)==cols_mod[i]] = string_char_replace_char(cols_mod[i], "_", "\\.")
    }
  }
  
  #Return spark df.
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_max2_v1 <-function(spark_df, new_cols, new_col_var){
  
  #Calculate max. 
  if(length(new_cols)==1){
    spark_df_mod = SparkR::withColumn(spark_df, "max_1",column(new_cols[1]))
    max_col = paste("max_",length(new_cols),sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod,max_col,new_col_var)
    
  }else if(length(new_cols)==2){
    spark_df_mod = SparkR::withColumn(spark_df, "max_1", SparkR::ifelse(column(new_cols[1])>=column(new_cols[2]),column(new_cols[1]),column(new_cols[2])))
    max_col = paste("max_",length(new_cols)-1,sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod,max_col,new_col_var)
    
  }else{
    spark_df_mod = SparkR::withColumn(spark_df, "max_1", SparkR::ifelse(column(new_cols[1])>=column(new_cols[2]),column(new_cols[1]),column(new_cols[2])))
    for (i in 2:(length(new_cols)-1)){
      max_col_i = paste("max_",i,sep="")
      spark_df_mod = SparkR::withColumn(spark_df_mod, max_col_i, SparkR::ifelse(column(paste("max_",i-1,sep=""))>=column(new_cols[i+1]),column(paste("max_",i-1,sep="")),column(new_cols[i+1])))
      
    }
    max_col = paste("max_",length(new_cols)-1,sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod,max_col,new_col_var)
  }
  
  #Delete columns.
  spark_df_mod = SparkR::drop(spark_df_mod, "sum_conds")
  spark_df_mod = SparkR::drop(spark_df_mod, new_cols)
  for (i in 1:(length(new_cols)-2)){
    max_col_i = paste("max_",i,sep="")
    spark_df_mod = SparkR::drop(spark_df_mod, max_col_i)
  }
  
  #Return.
  return(spark_df_mod)
  
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_max2 <- function(spark_df, cols, new_var_name, delete_cols=FALSE){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Modify dataframe columns.
  cols_mod = c()
  if(vector_string_contain_dot(names(spark_df_mod))){
    new_cols = c()
    for(i in 1:length(names(spark_df_mod))){
      if(string_contains_dot(names(spark_df_mod)[i])){
        new_col_i = string_char_replace_char(names(spark_df_mod)[i], "\\.", "_")
        new_cols = c(new_cols, new_col_i)
        cols_mod = c(cols_mod, new_col_i)
      }else{
        new_cols = c(new_cols, names(spark_df_mod)[i])
      }
    }
  }else{
    new_cols = names(spark_df_mod)
  }
  names(spark_df_mod) = new_cols
  
  #Modify argument columns.
  if(vector_string_contain_dot(cols)){
    cols2 = c()
    for(i in 1:length(cols)){
      if(string_contains_dot(cols[i])){
        cols2_i = string_char_replace_char(cols[i], "\\.", "_")
        cols2 = c(cols2, cols2_i)
      }else{
        cols2 = c(cols2, cols[i])
      }
    }
    cols = cols2
  }
  
  #Adjust spark df dataframe.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column(spark_df_mod, cols)
  
  #Obtain expression for sum.
  new_cols = paste(cols,"_new", sep="")
  
  #Calculate max.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_max2_v1(spark_df_mod, new_cols, new_var_name)
  spark_df_mod = withColumn(spark_df_mod, new_var_name, SparkR::ifelse(column(new_var_name)!=0,column(new_var_name),NA))
  
  #Check condition.
  if(delete_cols==TRUE){
    spark_df_mod = SparkR::drop(spark_df_mod, cols) 
  }
  
  #Return to normal modified columns.
  if(length(cols_mod)!=0){
    for (i in 1:length(cols_mod)){
      names(spark_df_mod)[names(spark_df_mod)==cols_mod[i]] = string_char_replace_char(cols_mod[i], "_", "\\.")
    }
  }
  
  #Return spark df.
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column_min2 <- function(spark_df, cols){
  #Obtain df.
  print("l1")
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column(spark_df, cols)
  
  print("l2")
  #replace 0 by max in new columns..
  all_cols = names(spark_df_mod)
  cols_max = paste(cols,"new",sep="_")
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_max2(spark_df_mod, cols_max, "max2")
  for (i in 1:length(cols_max)){
    spark_df_mod = withColumn(spark_df_mod, cols_max[i], SparkR::ifelse(column(cols_max[i])!=0.0,column(cols_max[i]),column("max2")))
  }
  #Delete new var.
  print("l3")
  spark_df_mod = SparkR::drop(spark_df_mod, "max2")
  
  #Return.
  print("l4")
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_min2_v1 <-function(spark_df, new_cols, new_col_var){
  
  #Calculate min. 
  if(length(new_cols)==1){
    spark_df_mod = SparkR::withColumn(spark_df, "min_1",column(new_cols[1]))
    min_col = paste("min_",length(new_cols),sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod, min_col, new_col_var)
    
  }else if(length(new_cols)==2){
    spark_df_mod = SparkR::withColumn(spark_df, "min_1", SparkR::ifelse(column(new_cols[1])<=column(new_cols[2]),column(new_cols[1]),column(new_cols[2])))
    min_col = paste("min_",length(new_cols)-1,sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod,min_col,new_col_var)
    
  }else{
    spark_df_mod = SparkR::withColumn(spark_df, "min_1", SparkR::ifelse(column(new_cols[1])<=column(new_cols[2]),column(new_cols[1]),column(new_cols[2])))
    for (i in 2:(length(new_cols)-1)){
      min_col_i = paste("min_",i,sep="")
      spark_df_mod = SparkR::withColumn(spark_df_mod, min_col_i, SparkR::ifelse(column(paste("min_",i-1,sep=""))<=column(new_cols[i+1]),column(paste("min_",i-1,sep="")),column(new_cols[i+1])))
      
    }
    min_col = paste("min_",length(new_cols)-1,sep="")
    spark_df_mod = withColumnRenamed(spark_df_mod,min_col,new_col_var)
  }
  
  #Delete columns.
  spark_df_mod = SparkR::drop(spark_df_mod, "sum_conds")
  spark_df_mod = SparkR::drop(spark_df_mod, new_cols)
  for (i in 1:(length(new_cols)-2)){
    min_col_i = paste("min_",i,sep="")
    spark_df_mod = SparkR::drop(spark_df_mod, min_col_i)
  }
  
  #Return.
  return(spark_df_mod)
  
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns_min2 <- function(spark_df, cols, new_var_name, delete_cols=FALSE){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Modify dataframe columns.
  cols_mod = c()
  print("av1")
  if(vector_string_contain_dot(names(spark_df_mod))){
    new_cols = c()
    for(i in 1:length(names(spark_df_mod))){
      if(string_contains_dot(names(spark_df_mod)[i])){
        new_col_i = string_char_replace_char(names(spark_df_mod)[i], "\\.", "_")
        new_cols = c(new_cols, new_col_i)
        cols_mod = c(cols_mod, new_col_i)
      }else{
        new_cols = c(new_cols, names(spark_df_mod)[i])
      }
    }
  }else{
    new_cols = names(spark_df_mod)
  }
  names(spark_df_mod) = new_cols
  
  print("av2")
  #Modify argument columns.
  if(vector_string_contain_dot(cols)){
    cols2 = c()
    for(i in 1:length(cols)){
      if(string_contains_dot(cols[i])){
        cols2_i = string_char_replace_char(cols[i], "\\.", "_")
        cols2 = c(cols2, cols2_i)
      }else{
        cols2 = c(cols2, cols[i])
      }
    }
    cols = cols2
  }
  
  print("av3")
  #Adjust spark df dataframe.
  print(spark_df_mod)
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_sum_conds_column_min2(spark_df_mod, cols)
  
  print("av4")
  #Obtain expression for sum.
  new_cols = paste(cols,"_new", sep="")
  print("av5")
  
  #Calculate min.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_min2_v1(spark_df_mod, new_cols, new_var_name)
  spark_df_mod = withColumn(spark_df_mod, new_var_name, SparkR::ifelse(column(new_var_name)!=0,column(new_var_name),NA))
  print("av6")
  
  #Check condition.
  if(delete_cols==TRUE){
    spark_df_mod = SparkR::drop(spark_df_mod, cols) 
  }
  
  print("av7")
  #Return to normal modified columns.
  if(length(cols_mod)!=0){
    for (i in 1:length(cols_mod)){
      names(spark_df_mod)[names(spark_df_mod)==cols_mod[i]] = string_char_replace_char(cols_mod[i], "_", "\\.")
    }
  }
  
  print("av8")
  #Return spark df.
  return(spark_df_mod)
}

#
spark_dataframe_arithmetic_column_from_spark_dataframe_columns <- function(spark_df, cols, fun, new_var_name, delete_cols=FALSE){
  #Obtain df.
  spark_df_mod = spark_df
  
  #Apply new column calculation.
  if(fun=="mean2"){
    spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_mean2(spark_df_mod, cols, new_var_name, delete_cols=delete_cols)
    
  }else if(fun=="max2"){
    spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_max2(spark_df_mod, cols, new_var_name, delete_cols=delete_cols)
    
  }else if(fun=="min2"){
    spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_min2(spark_df_mod, cols, new_var_name, delete_cols=delete_cols)
    
  }else if(fun=="sum2"){
    spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_sum2(spark_df_mod, cols, new_var_name, delete_cols=delete_cols)
  }else{
    
  }
  
  #Return df.
  return(spark_df_mod)
}

#
spark_dataframe_give_nan_percent <- function(spark_df){
  
  #Obtain cols.
  cols = SparkR::columns(spark_df)
  
  #Obtain nan condtions spark df.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_conds_columns(spark_df, cols)
  
  #Obtain number of rows.
  n = spark_dataframe_give_n_row(spark_df_mod)
  
  #Perform aggregations.
  new_cols = paste(cols,"_new", sep="")
  spark_dfs = list()
  for (i in 1:length(new_cols)){
    spark_df_mod_agg_i = SparkR::agg(spark_df_mod, "a" = sum(SparkR::column(new_cols[i])))
    spark_df_mod_agg_i = withColumn(spark_df_mod_agg_i, "a" , column("a")/n)
    spark_dfs[i] = spark_df_mod_agg_i
  }
  
  #Bind spark df
  if(length(spark_dfs)==1){
    spark_df_return = spark_dfs[[1]]
  }else if(length(spark_dfs)==2){
    spark_df_return = SparkR::union(spark_dfs[[1]], spark_dfs[[2]])
  }else{
    spark_df_return = SparkR::union(spark_dfs[[1]], spark_dfs[[2]])
    
    #Perfrom cyclically.
    for (i in 3:length(spark_dfs)){
      spark_df_return = SparkR::union(spark_df_return, spark_dfs[[i]])
    } 
  }
  
  #Calcualte nan percent.
  spark_df_return = withColumn(spark_df_return, "a" , column("a")*(-1)+1)
  
  #Convert to df.
  df = SparkR::as.data.frame(spark_df_return)
  names(df) = "Nan_percent"
  
  #Return.
  return(df)
}

#
spark_dataframe_give_unique_values <- function(spark_df){
  
  #Obtain cols.
  cols = SparkR::columns(spark_df)
  
  #Obtain types.
  types = spark_dataframe_give_types(spark_df)
  types = types[,c("Data_types")]
  
  #Obtain type per col.
  uniques = c()
  for(i in 1:length(cols)){
    
    if(types[i]=="DoubleType"){
      unique_i = "real_variable"
    }else{
      print(paste("Calculating n_values in column : ", cols[i],sep=""))  
      unique_i = spark_dataframe_column_give_n_unique_values(spark_df, cols[i])
    }
    uniques = c(uniques, unique_i)
  }
  
  #Return df types.
  df_uniques = data.frame(Unique_values=uniques)
  return(df_uniques)
}

#
spark_dataframe_give_info <- function(spark_df, as_spark_df=TRUE){
  
  #Check wether dot is included in column names.
  cols_mod = c()
  if(vector_string_contain_dot(names(spark_df))){
    new_cols = c()
    for(i in 1:length(names(spark_df))){
      if(string_contains_dot(names(spark_df)[i])){
        new_col_i = string_char_replace_char(names(spark_df)[i], "\\.", "_")
        new_cols = c(new_cols, new_col_i)
        cols_mod = c(cols_mod, new_col_i)
      }else{
        new_cols = c(new_cols, names(spark_df)[i])
      }
    }
  }else{
    new_cols = names(spark_df)
  }
  
  #Obtain df.
  spark_df_mod = spark_df
  names(spark_df_mod) = new_cols
  
  #Obtain df types.
  df_types = spark_dataframe_give_types(spark_df_mod)
  
  #Obtain nan percents.
  print("calculating nan percent values in columns")
  df_nan_percent = spark_dataframe_give_nan_percent(spark_df_mod)
  
  #Obtain df unique values.
  df_unique_values = spark_dataframe_give_unique_values(spark_df_mod)
  
  #Bind dfs.
  df_to_return = cbind(df_types,df_nan_percent,df_unique_values)
  
  #Return to normal modified columns.
  if(length(cols_mod)!=0){
    for (i in 1:length(cols_mod)){
      df_to_return[,c("Variable_names")][df_to_return[,c("Variable_names")]==cols_mod[i]] = string_char_replace_char(cols_mod[i],"_", ".")
    }
  }
  
  #Check condition.
  if(as_spark_df==TRUE){
    df_to_return = createDataFrame(df_to_return)
  }
  
  #Return.
  return(df_to_return)
}

#
spark_dataframe_column_give_n_nan_values <- function(spark_df, col){
  
  #Select cols.
  spark_df = SparkR::select(spark_df, col)
  
  #Obtain cols.
  cols = SparkR::columns(spark_df)
  
  #Obtain nan condtions spark df.
  spark_df_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_conds_columns(spark_df, cols)
  
  #Obtain number of rows.
  n = spark_dataframe_give_n_row(spark_df_mod)
  
  #Perform aggregations.
  new_cols = paste(cols,"_new", sep="")
  spark_dfs = list()
  for (i in 1:length(new_cols)){
    spark_df_mod_agg_i = SparkR::agg(spark_df_mod, "a" = sum(SparkR::column(new_cols[i])))
    spark_df_mod_agg_i = withColumn(spark_df_mod_agg_i, "a" , column("a")/n)
    spark_dfs[i] = spark_df_mod_agg_i
  }
  
  #Bind spark dfs.
  if(length(spark_dfs)==1){
    spark_df_return = spark_dfs[[1]]
  }else if(length(spark_dfs)==2){
    spark_df_return = SparkR::union(spark_dfs[[1]], spark_dfs[[2]])
  }else{
    spark_df_return = SparkR::union(spark_dfs[[1]], spark_dfs[[2]])
    
    #Perfrom cyclically.
    for (i in 3:length(spark_dfs)){
      spark_df_return = SparkR::union(spark_df_return, spark_dfs[[i]])
    } 
  }
  
  #Calcualte nan percent.
  spark_df_return = withColumn(spark_df_return, "a" , column("a")*(-1)+1)
  
  #Convert to df.
  df = SparkR::as.data.frame(spark_df_return)
  names(df) = "Nan_percent"
  
  #Return value.
  val = df[1:1,1]
  
  #Return.
  return(val)
}

#
write_spark_dataframe <- function(spark_df, path_to_folder, name_spark_file_folder){
  #Obtain total path
  total_path = paste(path_to_folder,"/",name_spark_file_folder, sep="")
  
  #Write.
  write.df(spark_df, total_path, source="parquet","overwrite")
}

#
load_spark_dataframe <- function(path_to_spark_file_folder, schema=NULL){
  
  #load.
  if(is.null(schema)){
    read.df(path_to_spark_file_folder, "parquet", header="true")
  }else{
    read.df(path_to_spark_file_folder, "parquet", header="true", schema=schema)
  }
  
}

#


#
load_spark_dataframes <- function(path_to_folder_with_spark_folders){
  #Files.
  paths = folder_give_subfolders(path_to_folder_with_spark_folders)
  
  #Read all files.
  SparkR::read.parquet(paths)
  
}

#
write_sparkly_dataframe <- function(sparkly_df, path_to_folder, name_spark_file_folder){
  #Obtain total path
  total_path = paste(path_to_folder,"/",name_spark_file_folder, sep="")
  
  #Write.
  sparklyr::spark_write_parquet(sparkly_df, total_path, mode = "overwrite")
  
}

#
load_sparkly_dataframe <- function(sparklyr_local_session, path_to_spark_file_folder){
  
  #Load file as sparklyR.
  files = paste(path_to_spark_file_folder,"/*.parquet",sep="")
  
  #Load spark_df as sparklydf.
  sparkly_df = sparklyr::spark_read_parquet(sparklyr_local_session, path=files, memory = FALSE)
  
}

#
#dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template_v_2 <- function(df1, df2, vars, k){
  #Create folder for session values.
#  folder_name = "df_knn_calculation"
#  if(!file.exists(folder_name)){
#    tryCatch({
#      dir.create(paste("./",folder_name,sep=""),)
#    },
#    error = function(e){
      
#    }
#    )
#  }else{
#    #Delete folder.
#    unlink(paste("./",folder_name,sep=""), recursive = TRUE)
    
    #Create folder
#    tryCatch({
#      dir.create(paste("./",folder_name,sep=""),)
#    },
#    error = function(e){
      
#    }
#    )
#  }
  
  #Divide df_1 in lists.
#  l = ceiling(nrow(df1)/100)
#  ls_df_1 = list_dataframes_from_dataframe(df1, l)
  
  #Write subparts to disk.
  #Print process.
#  print("Starting knn calculation")
#  print(paste("There are ",length(ls_df_1)," slices",sep=""))
  
#  ls_r_new <- foreach(i = 1:length(ls_df_1)) %dopar%{
#    print(paste("Working on slice ",i,sep=""))
#    df_knn_i = dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template(ls_df_1[[i]], df2, vars, k)
    
    #write on disk.
#    path = paste(paste("./",folder_name,sep=""),"/","knn_",i,".csv",sep="")
#    write.csv(df_knn_i,path, row.names = FALSE)
    
    #remove file.
#    rm(df_knn_i)
    
#    finish = paste("yes_",i,sep="")
#  }
  
#  rm(ls_r_new)
  
  #Load all csvs.
#  files = folder_give_files(paste("./",folder_name,sep=""))
#  paths = paste("./",folder_name,"/",files,sep="")
  
  #read df.
#  df = ldply(paths, read.csv, header = TRUE)
  
  #Remove fiels in folder.
  #folder_delete_content(paste("./",folder_name,sep=""))
  
  #Print process status.
#  print("Finish knn calculation")
  
  #Return df.
#  return(df)
#}

#
list_give_index <- function(ls){
  #Obtain indexes.
  ls_idx = 1:length(ls)
  
  #Return.
  return(ls_idx)
}

#
dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template_v_2 <- function(ls_df1, idx_ls_df1, df2, vars, k){
  #Create folder for session values.
  folder_name = "df_knn_calculation"
  if(!file.exists(folder_name)){
    tryCatch({
      dir.create(paste("./",folder_name,sep=""))
    },
    error = function(e){
      
    }
    )
  }else{
    #Delete folder.
    #unlink(paste("./",folder_name,sep=""), recursive = TRUE)
    
    #Create folder
    #tryCatch({
    #  dir.create(paste("./",folder_name,sep=""),)
    #},
    #error = function(e){
      
    #}
    #)
  }
  
  #Write subparts to disk.
  #Print process.
  print("Starting knn calculation")
  print(paste("There are ",length(ls_df1)," slices",sep=""))
  
  ls_r_new <- foreach(i = 1:length(ls_df1)) %dopar%{
    print(paste("Working on slice ",idx_ls_df1[i],sep=""))
    df_knn_i = dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template(ls_df1[[i]], df2, vars, k)
    
    #write on disk.
    path = paste(paste("./",folder_name,sep=""),"/","knn_",idx_ls_df1[i],".csv",sep="")
    write.csv(df_knn_i,path, row.names = FALSE)
    
    #remove file.
    rm(df_knn_i)
    
    finish = paste("yes_",i,sep="")
  }
  
  rm(ls_r_new)
  
  #Load all csvs.
  files = folder_give_files(paste("./",folder_name,sep=""))
  paths = paste("./",folder_name,"/",files,sep="")
  
  #read df.
  df = ldply(paths, read.csv, header = TRUE)
  
  #Remove files in folder.
  v = idx_ls_df1[length(idx_ls_df1)]
  last_file = paste("./",folder_name,"/","knn_",v,".csv",sep="")
  
  if(file.exists(last_file)){
    folder_delete_content(paste("./",folder_name,sep=""))
  }
  
  #Print process status.
  print("Finish knn calculation")
  
  #Return df.
  return(df)
}

#
dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template_v_3 <- function(df1, df2, vars, k, n_rows=NULL){
  
  #Divide df_1 in lists.
  if(is.null(n_rows)){
    l = ceiling(nrow(df1)/100)
  }else if(n_rows==0){
    l = ceiling(nrow(df1)/100)
  }else{
    l = ceiling(nrow(df1)/n_rows)
  }
  
  #Create list of dfs.
  ls_df1 = list_dataframes_from_dataframe(df1, l)
  
  #Obtain lists.
  ls_df1_idx = list_give_index(ls_df1)
  
  #Perform algorithm.
  df = dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template_v_2(ls_df1, ls_df1_idx, df2, vars, k)
  
  #Return.
  return(df)
}

#SERVER->PC
spark_dataframe_melt <- function(df, id.vars, measure.vars, variable.name = "key", value.name = "value"){
  
  measure.vars.exploded <- purrr::map(
    measure.vars, function(c) list(lit(c), column(c))) %>% 
    purrr::flatten() %>% 
    (function(x) do.call(create_map, x)) %>% 
    SparkR::explode()
  id.vars <- id.vars %>% purrr::map(column)
  df_mod = do.call(SparkR::select, c(df, id.vars, measure.vars.exploded)) %>% SparkR::withColumnRenamed("key", variable.name) %>% SparkR::withColumnRenamed("value", value.name)
  return(df_mod)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_v1_from_spark_dataframe_k_nearest_neighbors <- function(spark_df_nn, time_col_name, neighbors_id_col_name){
  #Calculate columns.
  df_nn_mod_1 = SparkR::drop(spark_df_nn, "id")
  cols = SparkR::columns(df_nn_mod_1)
  
  #Apply modifications.
  df_nn_mod = spark_dataframe_melt(spark_df_nn, c("id"), measure.vars=cols, value.name = neighbors_id_col_name)
  df_nn_mod = SparkR::drop(df_nn_mod, "key")
  
  #Return.
  return(df_nn_mod)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_v1_from_spark_dataframe_k_nearest_neighbors <- function(spark_df_nn, time_col_name, neighbors_id_col_name){
  #Calculate columns.
  df_nn_mod_1 = SparkR::drop(spark_df_nn, "id")
  cols = SparkR::columns(df_nn_mod_1)
  
  #Apply modifications.
  df_nn_mod = spark_dataframe_melt(spark_df_nn, c("id"),measure.vars=cols, value.name = neighbors_id_col_name)
  df_nn_mod = SparkR::drop(df_nn_mod, "key")
  
  #Return.
  return(df_nn_mod)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_v2_from_spark_dataframe_k_nearest_neighbors <-function(spark_df_nn, spark_df_modis, time_col_name, neighbors_id_col_name, cols1, cols2){
  
  #Calculate aggreagations v1.
  spark_df_nn_mod = spark_dataframe_k_nearest_neighbors_agreggations_v1_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, time_col_name, neighbors_id_col_name)
  #Calculate join between the two spark dataframes.
  spark_df_modis_mod = SparkR::select(spark_df_modis, cols2[2], cols2[1])
  df_join = SparkR::join(spark_df_nn_mod, spark_df_modis_mod, spark_df_nn_mod[[cols1[2]]]==spark_df_modis_mod[[cols2[2]]])
  colnames(df_join)[3] = "R" 
  df_join = SparkR::drop(df_join, "R") 
  
  #Order join  spark dataframe.
  df_join = SparkR::orderBy(df_join, cols2[2], neighbors_id_col_name)
  
  #Return.
  return(df_join)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_v3_from_spark_dataframe_k_nearest_neighbors <- function(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols){
  
  #Obtain aggregations v2.
  spark_df_nn_mod = spark_dataframe_k_nearest_neighbors_agreggations_v2_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2)
  
  #Perform left join.
  spark_df = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_nn_mod, spark_df_r, c(cols1[2], cols1[1]), c(cols2[2], cols2[1]))
  id = cols2[2]
  id_name = paste(id,"_x", sep="")
  spark_df = withColumnRenamed(spark_df, id_name,id)
  #print(schema(spark_df))
  f_cols = c(cols2[2], neighbors_id_col_name, time_col_name, obj_cols)
  #print(f_cols)
  #print(asdasd)
  spark_df_mod = SparkR::select(spark_df, f_cols)
  #Order df.
  spark_df_mod = SparkR::orderBy(spark_df_mod, cols2[2], neighbors_id_col_name)
  
  #Return df.
  SparkR::clearCache()
  return(spark_df_mod)
  
}

#
spark_dataframe_get_columns_from_spark_dataframe <- function(spark_df1, spark_df2, commonCols, objCols){
  
  #Subset spark df2.
  cols2 = c(commonCols, objCols)
  spark_df2_mod = SparkR::select(spark_df2, cols2)
  
  #Perform join between dataframes.
  df_join = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df1, spark_df2_mod, commonCols, commonCols)
  
  #Return.
  return(df_join)
}

#
spark_dataframe_get_columns_from_spark_dataframe_v2 <- function(spark_df1, spark_df2, cols1, cols2, objCols){
  
  #Subset spark df2.
  cols2_mod = c(cols2, objCols)
  spark_df2_mod = SparkR::select(spark_df2, cols2_mod)
  
  #Perform join between dataframes.
  df_join = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df1, spark_df2_mod, cols1, cols2)
  
  #Return.
  return(df_join)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun){
  
  #Obtain aggregations v3.
  print("Working on aggregations per neighbors")
  df_nn_aggregations = spark_dataframe_k_nearest_neighbors_agreggations_v3_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, spark_df_r_multi, cols1[1], cols1[2], cols1, cols2, cols_obj)
  
  #Perform aggreagtions per obj columns.
  print(paste("There are ", length(cols_obj)," features",sep=""))
  print(paste("Working on feature ",1,sep=""))
  df_agg_1 = spark_dataframe_aggregate_by_columns_and_function(df_nn_aggregations, agg_cols ,cols_obj[1],fun)
  SparkR::unpersist(df_agg_1, blocking=TRUE)
  df_agg = df_agg_1
  if(length(cols_obj)>1){
    for (i in 2:length(cols_obj)){
      print(paste("Working on feature ",i,sep=""))
      df_agg_i = spark_dataframe_aggregate_by_columns_and_function(df_nn_aggregations, agg_cols ,cols_obj[i],fun)
      SparkR::unpersist(df_agg_i, blocking=TRUE)
      new_obj_col = paste(cols_obj[i],fun, sep ="_")
      df_agg = spark_dataframe_get_columns_from_spark_dataframe(df_agg, df_agg_i, agg_cols, new_obj_col)
      SparkR::unpersist(df_agg, blocking=TRUE)
    }
  }
  
  #Modify col names
  n_neighbors = length(SparkR::columns(spark_df_nn)) - 1 
  for (i in 1:length(cols_obj)){
    str_name = paste(cols_obj[i],fun, sep ="_")
    names(df_agg)[names(df_agg) == str_name] = paste(cols_obj[i], "neighbors",n_neighbors,fun, feature_name, sep="_")
  }
  
  #Return
  SparkR::clearCache()
  return(df_agg)
}

#
spark_dataframe_k_nearest_neighbors_agreggations_v1_from_spark_dataframe_k_nearest_neighbors_v2 <- function(spark_df_nn, spark_df_modis, cols1, cols2, objCols){
  
  #Calculate join between the two spark dataframes.
  id_duplicate_col_idx =length(names(spark_df_nn))
  spark_df_modis_mod = SparkR::select(spark_df_modis, cols2[2], cols2[1])
  df_join = SparkR::join(spark_df_nn, spark_df_modis_mod, spark_df_nn[[cols1[2]]]==spark_df_modis_mod[[cols2[2]]])
  colnames(df_join)[id_duplicate_col_idx+1] = "R" 
  df_join = SparkR::drop(df_join, "R") 
  
  #For each neighbor column, obtain lst_mean.
  df_mod = df_join
  neighbor_cols = colnames(df_join)[2:(length(colnames(df_join))-1)]
  print("Transfering  data to df_nn aggregations")
  for (i in 1:length(neighbor_cols)){
    #Print process.
    print(paste("Working on column : " ,neighbor_cols[i],sep=""))
    df_mod = spark_dataframe_get_columns_from_spark_dataframe_v2(df_mod, spark_df_modis, c(cols1[1], neighbor_cols[i]), c(cols2[1], cols2[2]), objCols)
    colnames(df_mod)[1] = "id"
    if(length(objCols)==1){
      colnames(df_mod)[length(colnames(df_mod))] = paste(colnames(df_mod)[length(colnames(df_mod))],"_",neighbor_cols[i],sep="") 
    }else{
      for(j in 1:length(objCols)){
        colnames(df_mod)[length(colnames(df_mod)) - (j-1)] = paste(colnames(df_mod)[length(colnames(df_mod)) - (j-1)],"_",neighbor_cols[i],sep="") 
      }
    }
    df_mod = SparkR::drop(df_mod, neighbor_cols[i])
  }
  
  #Return.
  SparkR::clearCache()
  return(df_mod)
    
}

#
spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_v2 <- function(spark_df_nn, spark_df_modis, cols1, cols2, objCols, feature_name, fun){
  #Obtain aggregations v1.
  df_nn_agg = spark_dataframe_k_nearest_neighbors_agreggations_v1_from_spark_dataframe_k_nearest_neighbors_v2(spark_df_nn, spark_df_modis, cols1, cols2, objCols)
  
  #Perform calculation per variable in lst data.
  n_neighbors = length(SparkR::columns(spark_df_nn)) - 1
  cols = names(df_nn_agg)
  df_nn_agg_mod = df_nn_agg
  for (i in 1:length(objCols)){
    fun_cols = paths_subset_by_string(cols, objCols[i])
    feature_name = paste(objCols[i], "neighbors",n_neighbors,fun, feature_name, sep="_")
    df_nn_agg_mod = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_mean2(df_nn_agg_mod, fun_cols, feature_name, TRUE)
  }
  #Return.
  SparkR::unpersist(df_nn_agg_mod, blocking=TRUE)
  return(df_nn_agg_mod)
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_give_expression <- function(objCols){
  #Obtain expression.
  exp = objCols[1]
  if(length(objCols)>1){
    for (i in 2:length(objCols)){
      exp = paste(exp, objCols[i], sep="-")
    }
  }
  
  #Return
  return(exp)
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun, y_m, path_folder, g=NULL){
  
  #print process.
  print(paste("Working on year_month : ",y_m, sep=""))
  
  #Subset df.
  spark_df_r_multi_mod = spark_dataframe_subset_by_column_values(spark_df_r_multi, "year_month", c(y_m))
  spark_df_r_multi_mod = SparkR::drop(spark_df_r_multi_mod, "year_month")
  
  #Create subfolder.
  n_neighbors = length(SparkR::columns(spark_df_nn)) - 1
  dataset_name = write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_give_expression(cols_obj)
  subfolder_name = paste(dataset_name,"neighbors",n_neighbors,fun, feature_name, sep="_")
  path_s = paste(path_folder,"/",subfolder_name, sep="")
  if(!file.exists(path_s)){
    tryCatch({
      dir.create(paste("./",path_s,sep=""),)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Save data on disk to improve performance.
  print("Rewritting spark_df on disk")
  #print(paste(path_s,"/",y_m,"/spark_df_r_multi_mod",sep=""))
  write_spark_dataframe(spark_df_r_multi_mod, paste(path_s,"/",y_m,sep=""), "spark_df_r_multi_mod")
  rm(spark_df_r_multi_mod)
  spark_df_r_multi_mod = load_spark_dataframe(paste(path_s,"/",y_m,"/spark_df_r_multi_mod",sep=""))
  
  #Decomposng the work.
  if(is.null(g)){
    g = 3
  }else{
    g=g
  }
  d = spark_dataframe_column_give_unique_values(spark_df_r_multi_mod, cols2[1])
  t = ceiling(length(d)/g)
  ls_d = list_vectors_from_vector(d, t)
  rm(d)
  rm(t)
  print(paste("There are : ",length(ls_d), " slices", sep=""))
  
  #Working on each list element.
  for (i in 1:length(ls_d)){
    
    #Print process.
    print(paste("Working on date : ",ls_d[[i]],sep=""))
    
    #Subset.
    date_i = as.character(ls_d[[i]])
    spark_df_r_multi_i = spark_dataframe_subset_by_column_values(spark_df_r_multi_mod, cols2[1], c(date_i))
    
    #Obtain df.
    spark_df_i = spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, spark_df_r_multi_i, cols1, cols2, cols_obj, agg_cols, feature_name, fun)
    c3 = names(spark_df_i)[3]
    spark_df_i = SparkR::select(spark_df_i, cols2[2], cols2[1], c3)
    
    #Write obtained spark.
    spark_df_i_path = paste(path_s,"/",y_m,sep="")
    write_spark_dataframe(spark_df_i, spark_df_i_path, paste("part_",i,sep=""))
    
    #rm files.
    rm(spark_df_r_multi_i)
    rm(spark_df_i)
    rm(spark_df_i_path)
    rm(date_i)
    
    #Print process.
    print(paste("Finish date : ",ls_d[[i]],sep=""))
  }
  
  rm(ls_d)
  rm(spark_df_r_multi_mod)
  unlink(paste(path_s,"/",y_m,"/spark_df_r_multi_mod",sep=""), recursive = TRUE)
  
  
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun, path_folder, g=NULL){
  
  #
  print("Starting feature calculation")
  
  #Obtain time column in dataframe spark_r_multi.
  spark_df_r_multi_mod = spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df_r_multi, cols2[1], TRUE)
  
  #Create folder of features.
  subfolder_name = "features"
  path_folder_knn_features = paste(path_folder,"/",subfolder_name, sep="")
  if(!file.exists(path_folder_knn_features)){
    tryCatch({
      dir.create(paste("./",path_folder_knn_features,sep=""),)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Obtain year_month values.
  y_ms = spark_dataframe_column_give_unique_values(spark_df_r_multi_mod, "year_month")
  
  #Print process.
  print(paste("There are : ",length(y_ms), " year_months", sep=""))
  
  #Calculate feature given every year_month.
  for(i in 1:length(y_ms)){
    #Work on year_month_i.
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month(spark_df_nn, spark_df_r_multi_mod, cols1, cols2, cols_obj, agg_cols, feature_name, fun, y_ms[i], path_folder_knn_features, g=g)
  }
  
  
  #Remove files.
  rm(spark_df_r_multi_mod)
  
  #Load all files
  n_neighbors = length(SparkR::columns(spark_df_nn)) - 1
  dataset_name = write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_give_expression(cols_obj)
  feature_folder_name = paste(dataset_name,"neighbors",n_neighbors,fun, feature_name, sep="_")
  path = paste(path_folder_knn_features,"/",feature_folder_name, sep="")
  df = load_spark_dataframes(path)

  #Write new file with consolidated data.
  write_spark_dataframe(df, path_folder_knn_features,paste(feature_folder_name,"_finished",sep=""))
  
  #Remove ancient folder.
  rm(n_neighbors)
  rm(dataset_name)
  rm(feature_folder_name)
  rm(df)
  unlink(path,recursive=TRUE)
}

#
severi_data_give_info <- function(files_severi){
  #Obtain important parts.
  files_names = substr(files_severi, 1, nchar(files_severi)-16)
  split_2 = substr(files_severi, nchar(files_severi)-14, nchar(files_severi))
  split_3 = strsplit(split_2, "\\.", )
  year = unname(substr(sapply(split_3, "[", 1),1,4))
  month = unname(substr(sapply(split_3, "[", 1),5,6))
  day = unname(substr(sapply(split_3, "[", 1),7,8))
  hh = unname(substr(sapply(split_3, "[", 1),9,10))
  mm = unname(substr(sapply(split_3, "[", 1),11,12))
  
  #Obtain dates.
  dates = as.Date(paste(year,month,day,sep="-"))
  
  #Obtain POSIXct date.
  hhmmss = paste(hh,":",mm,":00", sep = "")
  pd = paste(as.character(dates),hhmmss,sep = " ")
  string_pd = as.POSIXct(pd)
  POSIXct_date = as.POSIXct(string_pd)
  
  #Obtain list.
  info_list = list(files_names,year,month,day,hhmmss,dates, POSIXct_date)
  return(info_list)
}

#
severi_data_give_year_months <- function(files_severi){
  
  #First processing.
  info_list_severi = severi_data_give_info(files_severi)
  calendar_dates = info_list_severi[[6]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates,files = files_severi)
  
  #Obtain month column.
  df["year"] = substr(df[,c("date")] , 1,4)
  df["month"] = substr(df[,c("date")] , 6,7)
  
  #concatenate columns.
  df[,c("year_month")] = paste(as.character(df[,c("year")]),as.character(df[,c("month")]),sep="_")
  
  #Obtain year_months
  year_months <- df[,c("year_month")]
  return(year_months)
}

#
severi_data_give_unique_year_months <- function(files_severi){
  #Apply unique function.
  year_months = unique(severi_data_give_year_months(files_severi))
  return(year_months)
}

#
severi_data_subset_by_year_month <- function(files_severi, year_month){
  #First processing.
  info_list_severi = severi_data_give_info(files_severi)
  calendar_dates = info_list_severi[[6]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates,files = files_severi)
  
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

#
severi_data_give_unique_calendar_dates <- function(files_severi){
  info_list_severi = severi_data_give_info(files_severi)
  dates_calendar = unique(info_list_severi[[6]])
  return(dates_calendar)
}

#
severi_data_subset_by_dates <- function(files_severi, startime, endtime){
  #First processing.
  info_list_severi = severi_data_give_info(files_severi)
  calendar_dates = info_list_severi[[6]]
  
  #Seconf processing.
  df <- data.frame(date = calendar_dates ,files = files_severi)
  
  #df[,c("date")] = as.character(df[,c("date")])
  df = df[df$date >= startime & df$date <= endtime, ]
  files_ <- df$files
  return(files_)
}

#
severi_data_give_variables <- function(files_severi, path_to_data){
  #Get one file name.
  file = files_severi[1]
  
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

#
SpatialPolygons_bbox_from_shapefile <- function(shapefile){
  #Obtain bbox.
  bbox_shapefile = st_bbox(shapefile)
  
  #xmin.
  xl = floor(bbox_shapefile["xmin"])
  
  #xmax.
  xu = ceiling(bbox_shapefile["xmax"])
  
  #ymin.
  yl = floor(bbox_shapefile["ymin"])
  
  #ymax.
  yu = ceiling(bbox_shapefile["ymax"])
  
  #Obtain spatial object.
  raster_bb = as(extent(xl,xu,yl,yu), 'SpatialPolygons')
  
  #Return.
  return(raster_bb)
}

#
severi_obtain_raster_from_file_shapefile_modis_template <- function(file_path, variable, israel_32636, r_modis_template){
  
  #Obtain shapefile in WSG84.
  israel_WSG84 = st_transform(israel_32636, 4326)
  
  #Obtain raster part1.
  raster_severi = crop(raster(file_path, varname=variable), SpatialPolygons_bbox_from_shapefile(israel_WSG84))
  raster_severi = st_as_stars(raster_severi)
  raster_severi = stars_raster_object_reproject(raster_severi, new_crs= st_crs(israel_WSG84))
  raster_severi = raster_severi[israel_WSG84]
  raster_severi = st_warp(raster_severi, r_modis_template, crs = st_crs(r_modis_template))
  
  #Assign values of time layer.
  fn = strsplit(file_path, "/")
  fn = fn[[1]][length(fn[[1]])]
  time = severi_data_give_info(fn)[7][[1]][1]
  
  #Create multiband raster.
  raster_severi = create_date_t_band_in_stars(raster_severi,time,"time")
  
  #Return raster.
  return(raster_severi) 
}

#
severi_obtain_list_of_rasters_from_files_shapefile_modis_template <- function(files, variable, israel_32636, r_modis_template){
  #create list of rasters.
  list_of_rasters <- foreach(i = 1:length(files)) %dopar%{
    #create list of rasters.
    severi_obtain_raster_from_file_shapefile_modis_template(files[i], variable, israel_32636, r_modis_template)
  }
  
  #return.
  return(list_of_rasters)
}

#
severi_data_create_raster <- function(files_, path, shapefile, variable,r_modis_template){
  #Obtain complete path files.
  files_paths = modis_data_concatenate_path_and_files(files_,path)
  
  #Obtain list of rasters
  ls_r = severi_obtain_list_of_rasters_from_files_shapefile_modis_template(files_paths, variable,shapefile, r_modis_template)
  
  #Create raster.
  r = modis_data_concatenate_list_of_rasters_imp(ls_r)
  
  #return.
  return(r)
}

#
severi_data_create_multiband_raster <- function(files_,path,shapefile, unique_dates_calendar, variable, r_modis_template){
  #Create list of rasters.
  list_of_rasters <- foreach(i = 1:length(unique_dates_calendar)) %dopar%{#doparHERE
    f = severi_data_subset_by_dates(files_, unique_dates_calendar[i], unique_dates_calendar[i])
    t = severi_data_create_raster(f, path, shapefile, variable,r_modis_template)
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
write_severi_dataframe_stars_raster_object_on_disk <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_severi_data, agg_by_date=FALSE){
  
  #Create ls.
  r = severi_data_create_multiband_raster(files_,path,shapefile, dates, variable, r_modis_template)
  
  #Create df.
  df = stars_raster_object_give_dataframe(r)
  
  #Aggrefate wether condition is matched.
  if(agg_by_date!=FALSE){
    #Calculate date column.
    df_1 = dataframe_calculate_date_column_from_POSIXct_time_column(df, "time")
    
    #Aggregate.
    df_2 = dataframe_aggregate_by_columns_and_function(df_1, c("id","time_new"), variable, "mean2")
    df_2 = dataframe_mapping_dataframe_columns_values_by_common_column(df_2, df_1, c("id"), c("x","y")) 
    
    #Order.
    new_var = paste(variable,"mean2", sep="_")
    df_2 = df_2[, c("id","x","y","time_new",new_var)]
    df = df_2
    
    #Change name.
    names(df) = c("id","x","y","time",new_var)
    
    #rm.
    rm(df_1)
    rm(df_2)
    
  }else{
    
  }
  rm(r)
  
  #Write df on disk.
  path_save = paste(path_saving_severi_data, "/df_r_severi_",dates,".csv",sep="")
  write.csv(df,path_save, row.names = FALSE)
  rm(df)
}

#
write_severi_dataframe_stars_raster_object_on_disk_v2 <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_severi_data, agg_by_date=FALSE, n_files_to_treat = 1){
  
  #Obtain list to work.
  x = ceiling(length(files_)/n_files_to_treat)
  ls_files_ = list_vectors_from_vector(files_, x)
  
  #Print process.
  print("y1")
  print(paste("There are ",length(ls_files_)," parts", sep=""))
  
  #Write per file.
  for (i in 1:length(ls_files_)){
    
    #Raster per file.
    print("y2")
    r = severi_data_create_multiband_raster(ls_files_[[i]],path,shapefile, dates, variable, r_modis_template)
    
    #Create df.
    df = stars_raster_object_give_dataframe(r)
    
    #Write df on disk.
    part_i = paste("part_",i, sep="")
    path_save = paste(path_saving_severi_data, "/df_r_severi_",dates,"_",part_i,".csv",sep="")
    
    #Print process.
    print("y3")
    print(paste("working on ",part_i, sep=""))
    write.csv(df,path_save, row.names = FALSE)
    rm(df)
    rm(r)
  }
  
  #Load df.
  print(paste("Creating df of date ", dates,sep=""))
  files_to_read = folder_give_files(path_saving_severi_data)
  files_to_read = paths_subset_by_strings(files_to_read, c("part"),TRUE)
  df = read_dataframes_selected_stars_raster_objects_on_disk(files_to_read,path_saving_severi_data)
  files_to_remove = folder_give_files(path_saving_severi_data)
  files_to_remove = paths_subset_by_strings(files_to_remove, c('part'),TRUE)
  folder_delete_selected_files(files_to_remove, path_saving_severi_data)
  print("y4")
  #Aggrefate wether condition is matched.
  if(agg_by_date!=FALSE){
    #Calculate date column.
    df_1 = dataframe_calculate_date_column_from_POSIXct_time_column(df, "time")
    
    #Aggregate.
    df_2 = dataframe_aggregate_by_columns_and_function(df_1, c("id","time_new"), variable, "mean2")
    df_2 = dataframe_mapping_dataframe_columns_values_by_common_column(df_2, df_1, c("id"), c("x","y")) 
    
    #Order.
    new_var = paste(variable,"mean2", sep="_")
    df_2 = df_2[, c("id","x","y","time_new",new_var)]
    df = df_2
    
    #Change name.
    names(df) = c("id","x","y","time",new_var)
    
    #rm.
    rm(df_1)
    rm(df_2)
    
  }else{
    
  }
  print("y5")
  #Save last dataframe.
  path_save = paste(path_saving_severi_data, "/df_r_severi_",dates,".csv",sep="")
  write.csv(df,path_save, row.names = FALSE)
  
  #Remove df.
  rm(df)
}

#
write_severi_dataframes_stars_raster_objects_on_disk <- function(files_,path,shapefile, dates, variable, r_modis_template, path_saving_severi_data, agg_by_date=FALSE, n_files_to_treat =1){
  #Write dataframes by dates.
  for (i in 1:length(dates)){
    print(paste("working on date ",dates[i], sep=""))
    date = dates[i]
    
    #Filter by dates.
    print(date)
    f_r = severi_data_subset_by_dates(files_, date, date)
    unique_dates = severi_data_give_unique_calendar_dates(f_r)
    
    #Write df.
    write_severi_dataframe_stars_raster_object_on_disk_v2(f_r, path, shapefile, unique_dates, variable, r_modis_template, path_saving_severi_data, agg_by_date, n_files_to_treat)
  }
  
}

#
write_severi_dataframes_stars_raster_objects_months_on_disk <- function(path_to_data, dataset, shapefile, year_months, variables, r_modis_template, agg_by_date=FALSE, n_files_to_treat=1){
  
  #Obtain paths to preprocessed data.
  print("v1")
  path_severi_preprocessed = paste(path_data,"/",dataset,"_severi/preprocessed", sep="")
  
  #Obtain paths to postprocessed data.
  path_severi_postprocessed = paste(path_data,"/",dataset,"_severi/postprocessed", sep="")
  
  #Obtain all files in instruments.
  all_files = folder_give_subfolders_files(path_severi_preprocessed)
  all_files = paths_subset_by_strings(all_files, c("NET"), TRUE)
  
  
  #Obtain all periods to extract data.
  year_months_1 = severi_data_give_unique_year_months(all_files)
  year_months = intersect(year_months_1,year_months)
  
  #Write files for each period.
  print("v2")
  for (i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months,sep=""))
    
    #Obtain paths to periods.
    print("v3")
    path_severi_preprocessed_period = paste(path_severi_preprocessed,"/",year_months[i],sep="")
    
    #Create folders in postprocessed folder.
    folder_create_subfolder(path_severi_postprocessed,year_months[i])
    
    #Define path to postprocessed data.
    path_severi_postprocessed_period = paste(path_severi_postprocessed,"/",year_months[i],sep="")
    
    #Subset files in year_month.
    print("v4")
    files_i = severi_data_subset_by_year_month(all_files, year_months[i])
    
    #Obtain calendar dates in files.
    dates_in_files = severi_data_give_unique_calendar_dates(files_i)
    dates_in_files = sort(dates_in_files)
    
    #Filter files by calendar dates of interest.
    files_from_selected_dates = severi_data_subset_by_dates(files_i, dates_in_files[1],dates_in_files[length(dates_in_files)])
    unique_dates_in_files_from_selected_dates = severi_data_give_unique_calendar_dates(files_from_selected_dates)
    
    #Write data.
    print("v5")
    write_severi_dataframes_stars_raster_objects_on_disk(files_from_selected_dates, path_severi_preprocessed_period,shapefile, unique_dates_in_files_from_selected_dates, variables, r_modis_template ,path_severi_postprocessed_period, agg_by_date, n_files_to_treat)
    
  }
  print("Finishing writting files")
}

#
severi_data_in_year_month_is_complete <- function(files, year_month){
  
  #Filter by year_month.
  files = severi_data_subset_by_year_month(files, year_month)
  
  #Obtain unique dates in files.
  dates = severi_data_give_unique_calendar_dates(files)
  
  #Check condttions.
  cond = TRUE
  days = month_give_number_of_days(year_month_give_month(year_month))
  print(paste("Checking number of days in period ",year_month,sep=""))
  if(days!=length(dates)){
    print(paste("Period ",year_month," does not contain ",days," days",sep = ""))
    cond=FALSE
    print(dates)
  }
  
  #Return.
  return(cond)
}

#
severi_data_in_year_months_is_complete <- function(path_severi_data){
  
  #Obtain all files.
  files = folder_give_subfolders_files(path_severi_data)
  
  #Obtain unique periods in files.
  year_months = severi_data_give_unique_year_months(files)
  
  #For each period check conditions.
  cond =TRUE
  for (i in 1:length(year_months)){
    cond_i = severi_data_in_year_month_is_complete(files, year_months[i])
    cond = cond_i
  }
  
  #Return.
  return(cond)
}

#
year_months_give_year <- function(year_months){
  #
  years = substr(year_months, 1, 4)
  return(years)
}

#
#write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5_dataset_processing <- function(paths, dataset, cols_obj){
  
  #Obtain df and processed.
#  path_i = paths
#  df = load_spark_dataframe_from_csv_files(path_i)
  #print("v2_1")
  
  #Perform modifications.
#  df = spark_dataframe_guess_correct_schema(df)
#  SparkR::unpersist(df, blocking=TRUE)
  #print("v2_2")
  
  #If lst_modis.
#  if(length(paths_subset_by_strings(dataset, c("lst_modis")))!=0){
    
    #Obtain variables of interest.
    #print(cols_obj)
    #print(dataset)
    #print(schema(df))
    #print(asdadsadsa)
#    df_vars = c("id", "x", "y", "time", "LST_Day_1km_aqua", "LST_Night_1km_aqua","LST_Day_1km_terra", "LST_Night_1km_terra")
#    df =  SparkR::select(df, df_vars) 
#    SparkR::unpersist(df, blocking=TRUE)
    
    #Perform arithmetic summary for overpass times.
#    var = cols_obj[1]
#    dataset_fun = c = substr(var, 5, nchar(var))
    
    #Calculate new column for LST in regards to overpass times.
    #print("v2_3")
#    df = spark_dataframe_arithmetic_column_from_spark_dataframe_columns(df, c("LST_Day_1km_aqua", "LST_Night_1km_aqua","LST_Day_1km_terra", "LST_Night_1km_terra"), dataset_fun, var)
#    SparkR::unpersist(df, blocking=TRUE)
    #Get variable of interest.
#    df_last_vars = c("id", "x", "y", "time", var)
#    df_i =  SparkR::select(df, df_last_vars)
#    SparkR::unpersist(df_i, blocking=TRUE)
    
    #Return desired df.
    #print("v2_4")
#    return(df_i)
    
#  }else{
#    df_i = df
    #Return desired df.
#    return(df_i)
#  }
#}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5_dataset_processing <- function(paths, dataset, cols_obj, aggregate_modis=TRUE){
  
  #Obtain df and processed.
  path_i = paths
  df = load_spark_dataframe_from_csv_files(path_i)
  #print("v2_1")
  
  ##print(path_i)
  #print(dataset)
  #print(dataset)
  #print(cols_obj)
  #print(aggregate_modis)
  #print(asdasdasdasd)
  
  #Perform modifications.
  df = spark_dataframe_guess_correct_schema(df)
  SparkR::unpersist(df, blocking=TRUE)
  #print("v2_2")
  print("v1")
  
  #If lst_modis.
  if(length(paths_subset_by_strings(dataset, c("lst_modis")))!=0){
    print("v1.1")
    if(aggregate_modis==TRUE){
      #Obtain variables of interest.
      #print(cols_obj)
      #print(dataset)
      #print(schema(df))
      #print(asdadsadsa)
      print("v1.2")
      df_vars = c("id", "x", "y", "time", "LST_Day_1km_aqua", "LST_Night_1km_aqua","LST_Day_1km_terra", "LST_Night_1km_terra")
      df =  SparkR::select(df, df_vars) 
      SparkR::unpersist(df, blocking=TRUE)
      
      #Perform arithmetic summary for overpass times.
      print("v1.3")
      var = cols_obj[1]
      dataset_fun = c = substr(var, 5, nchar(var))
      dataset_fun = gsub('_','',dataset_fun)
      
      #Calculate new column for LST in regards to overpass times.
      #print("v2_3")
      print("v1.4")
      df = spark_dataframe_arithmetic_column_from_spark_dataframe_columns(df, c("LST_Day_1km_aqua", "LST_Night_1km_aqua","LST_Day_1km_terra", "LST_Night_1km_terra"), dataset_fun, var)
      print("v1.5")
      #df_k = spark_dataframe_subset_by_column_values(df, "id", c(15392))
      print("v1.6")
      #print(showDF(df_k))
      #print(adasdadasd)
      
      SparkR::unpersist(df, blocking=TRUE)
      #Get variable of interest.
      df_last_vars = c("id", "x", "y", "time", var)
      df_i =  SparkR::select(df, df_last_vars)
      print("v1.7")
      SparkR::unpersist(df_i, blocking=TRUE)
      
      #Return desired df.
      #print("v2_4")
      return(df_i)
    }
    else{
      df_i = df
      return(df_i)
    }
    
  }else{
    df_i = df
    #Return desired df.
    return(df_i)
  }
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5 <- function(spark_df_nn, cols1, cols2, cols_obj, agg_cols, feature_name, fun, dataset,files, path_write, path_data, g=NULL, part_i=NULL){
  
  #Create folder give path.
  path_feature_year_month = path_write
  print(path_write)
  if(!file.exists(path_write)){
    tryCatch({
      dir.create(path_feature_year_month, recursive = TRUE)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Decompose the work.
  if(is.null(g)){
    g = 1
  }else{
    g=g
  }
  t = ceiling(length(files)/g)
  ls_files = list_vectors_from_vector(files, t)
  rm(t)
  print("herenow")
  print(files)
  print(paste("There are : ",length(ls_files), " slices", sep=""))
  
  #Check condition.
  if(!is.null(part_i)){
    lb = part_i
  }else{
    lb = 1
  }
  
  #Calculate aggregations in month.
  for(i in lb:length(ls_files)){
    
    #Print process.
    date  = project_postprocessed_subfolder_month_files_give_dates(ls_files[[i]])
    print("Working on dates")
    print(date)
    
    #Obtain df.
    #print("v1")
    path_i = paste(path_data,"/",ls_files[[i]],sep="")
    print(path_i)
    
    #Obtain df.
    #print("v2")
    #print(path_i)
    #print(dataset)
    #print(cols_obj)
    do_aggregate = TRUE
    if(cols_obj[1] %in% c("LST_Day_1km_aqua","LST_Night_1km_aqua","LST_Day_1km_terra","LST_Night_1km_terra")){
      do_aggregate=FALSE
    }
    
    
    print("asdadasdasd_0")
    df_i = write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5_dataset_processing(path_i, dataset, cols_obj, do_aggregate)
    #print(asdadasdasd)
    print("asdadasdasd_1")
    #print(asdadasdasd)
    
    #Obtain aggregations.
    #print("v3")
    spark_df_i = spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, df_i, cols1, cols2, cols_obj, agg_cols, feature_name, fun)
    SparkR::unpersist(spark_df_i, blocking=TRUE)
    print("asdadasdasd_3")
    #Write.
    #print("v4")
    spark_df_i = SparkR::coalesce(spark_df_i,1)
    write_spark_dataframe(spark_df_i, path_feature_year_month, paste("spark_df_feature_part_",i,sep=""))
    SparkR::clearCache()
    rm(df)
    rm(df_i)
    rm(spark_df_i)
    rm(path_i)
    unlink(paste(path_feature_year_month,"/spark_df_part_",i,sep=""), recursive = TRUE)
    
    #Print process.
    print("Finish work on dates")
    print(date)
  }
  rm(files)
  rm(ls_files)
}


#
contains_at_least_one_yyyy_dd <- function(ym_dates){
  
  #
  cond = FALSE
  
  for(i in 1:length(ym_dates)){
    
    #
    if(grepl("_0", ym_dates[i] ,fixed = TRUE)){
      cond = TRUE
      i = length(ym_dates)
    }
    
  }
  
  #
  return(cond)
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_v5 <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun, dataset, path_to_data, path_folder, year_months=NULL, g=NULL, part_i =NULL, year_to_write){
  
  #Write process.
  print("Starting feature calculation")
  print("v1")
  #Subset by months.
  if(length(year_months)!=0){
    spark_df_r_multi_mod = spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df_r_multi, "time", TRUE)
    spark_df_r_multi_mod = spark_dataframe_subset_by_column_values(spark_df_r_multi_mod, "year_month", year_months)
    spark_df_r_multi_mod = SparkR::drop(spark_df_r_multi_mod, "year_month")
  }else{
    spark_df_r_multi_mod = spark_df_r_multi
  }
  
  #Stage 1.Create folder.
  n_neighbors = length(SparkR::columns(spark_df_nn)) - 1
  variable_of_treatment = write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_give_expression(cols_obj)
  if(dataset=="lst_severi"){
    variable_of_treatment = paste(variable_of_treatment,"severi",sep="_")
  }
  subfolder_name_2 = paste(variable_of_treatment,"neighbors",n_neighbors,fun, feature_name, sep="_")
  path_folder_k_nearest_neighbors_features = paste(path_folder,"/features/", toString(year_to_write),"/",subfolder_name_2, sep="")
  
  #Create folder 2.
  if(!file.exists(path_folder_k_nearest_neighbors_features)){
    tryCatch({
      dir.create(path_folder_k_nearest_neighbors_features, recursive = TRUE)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  print("v2")
  #Stage 2.Obtain periods to execute the analysis.
  #Obtain dates in spark_df_multi.
  spark_df_r_multi_dates = spark_dataframe_column_give_unique_values(spark_df_r_multi_mod, "time")
  print("v2-1")
  #spark_df_r_multi_dates = c("2022-01-01", "2022-01-02")
  spark_df_r_multi_year_months_v1 = dates_give_unique_year_months(spark_df_r_multi_dates)
  print("v2-2")
  #Obtain path to dataset postprocessed files.
  path_postprocessed = paste(path_to_data,"/",dataset,"/postprocessed", sep="")
  print("v2-3")
  #Obtain year months in files.
  print(path_postprocessed)
  folder_v2_year_months = project_postprocessed_subfolders_months_give_year_months(path_postprocessed)
  folder_v2_year_months = paths_subset_by_strings(folder_v2_year_months, c(year_to_write,"_"))
  folder_v2_year_months <- gsub('/','',folder_v2_year_months)
  
  print("v2-4")
  cond_yyyy_mm = contains_at_least_one_yyyy_dd(folder_v2_year_months)
  if(cond_yyyy_mm==FALSE){
    
    ##Subset year_months to use in procesdure.
    year_months_v2 = intersect(folder_v2_year_months, spark_df_r_multi_year_months_v1)
    
  }else{
    
    ##Subset year_months to use in procesdure.
    year_months_v2 = string_dates_yyyy_dd_subset_by_string_dates_yyyy_d(folder_v2_year_months, spark_df_r_multi_year_months_v1)
  }
  year_months_v2 = sort(year_months_v2)
  
  print("v2-5")
  print(year_months_v2)
  print("v3")
  #Stage 3.Apply procedure by year_months in spark_df.
  SparkR::clearCache()
  #Check wether writting from different point.
  already_update = FALSE
  #Calculate aggregations in month.
  for(i in 1:length(year_months_v2)){
    #Print status.
    print("v4")
    print(paste("Working on period ", year_months_v2[i], sep=""))
    year = year_months_give_year(year_months_v2[i])
    
    
    #
    if(grepl("TD_min2", cols_obj, fixed = TRUE)==TRUE){
      
      #
      year = paste(year,"_TD_min2",sep="")
    }
    
    #
    if(grepl("TD_max2", cols_obj, fixed = TRUE)==TRUE){
      
      #
      year = paste(year,"_TD_max2",sep="")
    }
    
    #
    if(grepl("TD_mean2", cols_obj, fixed = TRUE)==TRUE){
      
      #
      year = paste(year,"_TD_mean2",sep="")
    }
    
    path_postprocessed_year_month_i = paste(path_postprocessed,"/",year,"/", year_months_v2[i],sep="")
    path_to_write_feature_i = paste(path_folder_k_nearest_neighbors_features,"/", year_months_v2[i],sep="")
    
    #Obtain files.
    print("HERE")
    print("HOLA_1")
    print(path_postprocessed)
    
  
    if(cond_yyyy_mm==FALSE){
      
      ##Subset year_months to use in procesdure.
      spark_df_r_multi_dates_i = dates_subset_by_year_months(spark_df_r_multi_dates, year_months_v2[i])
      
    }else{
      
      ##Subset year_months to use in procesdure.
      spark_df_r_multi_dates_i = dates_subset_by_year_months(spark_df_r_multi_dates, string_date_yyyy_dd_to_yyyy_d(year_months_v2[i]))
    }
    
    #
    print(paste(path_postprocessed,"/",year,"/",year_months_v2[i], sep=""))
    files_month_i = folder_give_files(paste(path_postprocessed,"/",year,"/",year_months_v2[i], sep=""))
    print("path files_month_i")
    print(paste(path_postprocessed,"/",year,"/",year_months_v2[i], sep=""))
    #Subset files given spark_df_dates.
    #spark_df_r_multi_dates_i = dates_subset_by_year_months(spark_df_r_multi_dates, string_date_yyyy_dd_to_yyyy_d(year_months_v2[i]))
    print("HOLA_2")
    print("printing spark_df_r_multi_dates_i")
    print(spark_df_r_multi_dates_i)
    print("printing files_month_i")
    print(files_month_i)
    files_month_i = project_postprocessed_subfolder_month_files_subset_by_dates(files_month_i, spark_df_r_multi_dates_i)
    print(files_month_i)
    print("HOLA_3")
    #Write features per month.
    #Check condition.
    if(!is.null(part_i)){
      if(already_update==FALSE){
        already_update = TRUE
      }else{
        part_i = NULL
      }
    }
    
    print(path_to_write_feature_i)
    
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5(spark_df_nn, cols1, cols2, cols_obj, agg_cols, feature_name, fun, dataset ,files_month_i, path_to_write_feature_i, path_postprocessed_year_month_i, g, part_i)
    
    #Printing process.
    rm(files_month_i)
    rm(spark_df_r_multi_dates_i)
    print(paste("Finish work on period ", year_months_v2[i], sep=""))
  }
  
}

#
dataframe_column_has_nan_from_dataframe_path <- function(df_path, df_col){
  
  #Read dataframe.
  df = read.csv(df_path, header = TRUE, sep = ",")
  
  #Calculate # of null values.
  df_1 = dataframe_subset_by_column_values(df, df_col, c(NA))
  na_num = nrow(df_1)
  has_nan = FALSE
  
  #Condition.
  if(na_num!=0){
    has_nan = TRUE
  }
  
  #Return.
  rm(df)
  rm(df_1)
  return(has_nan)
}

#
folder_dataframe_column_has_nan <- function(folder_path, df_col){
  
  #Obtain files.
  files = folder_give_files(folder_path)
  print(paste("Total files in folder ",folder_path,":", length(files), sep=" "))
  
  #Check conditions.
  conds = c()
  for(i in 1:length(files)){
    print(paste("Checking missing values on file :", files[i], sep=""))
    f_i = paste(folder_path, files[i],sep ="/")
    cond_i = dataframe_column_has_nan_from_dataframe_path(f_i, df_col)
    
    #Print condition whether there is a dataframe with specified column in nan.
    if(cond_i==TRUE){
      print(paste("Missing values in file", files[i], sep=""))
    }
    conds = c(conds,cond_i)
  }
  
  #Return.
  return(conds)
}

#
project_postprocessed_folder_dataframes_column_has_nan <- function(folder_path, df_col){
  
  #Obtain subfolders in folder.
  subfolders = folder_give_subfolders(folder_path)
  
  #Work iteratively.
  conds = list()
  for(i in 1:length(subfolders)){
    conds_f_i = folder_dataframe_column_has_nan(subfolders[i], df_col)
    conds = append(conds,conds_f_i)
  }
  
  #Return.
  return(conds)
}

#
create_dates_from_dates <- function(str_date_1, str_date_2){
  
  # defining start date
  start_date <- as.Date(str_date_1)
  
  # defining end date
  end_date <- as.Date(str_date_2)
  
  # generating range of dates
  range <- seq(start_date, end_date,"days")
  
  #return.
  return(range)
}

#
dataframe_from_stars_raster_object_template_and_str_dates <- function(r_temp, date_col, str_date_1, str_date_2, val_col_name = NULL){
  
  #Obtain dates.
  dates = create_dates_from_dates(str_date_1, str_date_2)
  
  #Obtain from r_temp the associated dataframe.
  df_temp = stars_raster_object_give_dataframe_template(r_lst_modis_temp)
  
  #Obtain first df.
  df_1 =  data.frame(df_temp)
  df_1[date_col] = dates[1]
  
  #Create for each date in dates a dataframe.
  for (i in 2:length(dates)){
    #Create df_i.
    df_i =  data.frame(df_temp)
    df_i[date_col] = dates[i]
    
    #bind dataframes.
    df_1 = rbind(df_1, df_i)
    
    #Remove df_i.
    rm(df_i)
  }
  
  #Create value column with null values.
  if(!is_null(val_col_name)){
    df_1[val_col_name] = NaN
  }
  
  #Return.
  return(df_1)
}

#
spark_dataframe_from_stars_raster_object_template_and_str_dates <- function(r_temp, date_col, str_date_1, str_date_2, val_col_name = NULL){
  
  #Obtain df.
  df = dataframe_from_stars_raster_object_template_and_str_dates(r_temp, date_col, str_date_1, str_date_2, val_col_name = val_col_name)
  
  #Spark dataframe from dataframe.
  name = ""
  if(!is_null(val_col_name)){
    name = val_col_name
  }else{
    name = "dataframe_from_template_and_dates"
  }
  spark_df_name = paste("new_dataframe_", name, sep ="")
  spark_df = spark_dataframe_from_dataframe(df, spark_df_name) 
  
  #Return.
  return(spark_df)
  
}

#
spark_dataframe_correct_incomplete_date_column_values <- function(spark_df_1, r_temp, date_col, str_date_1, str_date_2, val_col_name = NULL){
  
  #Obtain spark df for correction.
  spark_df_2 = spark_dataframe_from_stars_raster_object_template_and_str_dates(r_temp, date_col, str_date_1, str_date_2, val_col_name)
  
  #names df_1
  names_df_1 = names(spark_df_1)
  
  #Select columns in spark_df_2
  spark_df_2 = spark_df_2[ ,names_df_1]
  
  #Concatenate dataframes.
  spark_df = SparkR::union(spark_df_1, spark_df_2)
  
  
  #Return.
  return(spark_df)
}

#
write_NaN_dataframes_from_stars_raster_object_template_and_str_dates <- function(r_temp, date_col, str_date_1, str_date_2, path_folder_to_write, filename, val_col_name = NULL, is_modis_lst = FALSE){
  
  #Obtain dates.
  dates = create_dates_from_dates(str_date_1, str_date_2)
  
  #Obtain from r_temp the associated dataframe.
  df_temp = stars_raster_object_give_dataframe_template(r_lst_modis_temp)
  
  #Create for each date in dates a dataframe.
  for (i in 1:length(dates)){
    
    #Create df_i.
    df_i =  data.frame(df_temp)
    df_i[date_col] = dates[i]
    
    #Create desired columns in the case of modis lst.
    if(is_modis_lst==TRUE){
      
      #Creation of variables.
      df_i["LST_Day_1km_aqua"] = NaN
      df_i["LST_Night_1km_aqua"] = NaN
      df_i["Day_view_time_aqua"] = NaN
      df_i["Night_view_time_aqua"] = NaN
      df_i["Day_view_time_utc_aqua"] = NaN
      df_i["Night_view_time_utc_aqua"] = NaN
      df_i["LST_Day_1km_terra"] = NaN
      df_i["LST_Night_1km_terra"] = NaN
      df_i["Day_view_time_terra"] = NaN
      df_i["Night_view_time_terra"] = NaN
      df_i["Day_view_time_utc_terra"] = NaN
      df_i["Night_view_time_utc_terra"] = NaN
    }
    
    #Create desired column.
    if(!is_null(val_col_name)){
      df_i[val_col_name] = NaN
    }
  
    #Name.
    name_i = paste(filename, "_",dates[i], ".csv",sep="")
    path_i = paste(path_folder_to_write,"/",name_i, sep="")

    #Write df.
    write.csv(df_i,path_i, row.names = FALSE)
    
    #Remove df_i.
    rm(df_i)
  }
  
}

#
#spark_dataframe_correct_column_missing_values_by_spark_dataframe_monthly_aggregations <- function(spark_df, date_col, col_var_df, df_agg_spark_df, col_var_df_agg, replace=FALSE){
  
  #Obtain year_month column.
#  print("part_1")
#  spark_df = spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df, date_col, TRUE)
  
  #Obtain na and non na parts in spark_df.
#  print("part_2")
#  spark_df_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, TRUE)
#  spark_df_non_na = spark_dataframe_subset_by_column_nan_values(spark_df, col_var_df, FALSE)
  
  #Correct missing values in na part.
#  print("part_3")
#  spark_df_na = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_na, df_agg_spark_df, c("year_month"), c("year_month"))
#  spark_df_na = withColumnRenamed(spark_df_na, col_var_df_agg, paste(col_var_df,"new",sep="_"))
  #print(schema(spark_df_na))
  
  #Create new_col in df non na.
#  print("part_4")
#  spark_df_non_na = withColumn(spark_df_non_na, paste(col_var_df,"new",sep="_"), SparkR::column(col_var_df))
  
  #Perfom union of both spark dataframes.
#  print("part_5")
#  spark_df_mod = SparkR::union(spark_df_na, spark_df_non_na)
  
  
  #Check wether return new column or not.
#  if(replace==FALSE){
    
#  }else{
#    spark_df_mod = withColumn(spark_df_mod, col_var_df , SparkR::column(paste(col_var_df,"new",sep="_")))
#    spark_df_mod = SparkR::drop(spark_df_mod, paste(col_var_df,"new",sep="_"))
#  }
  
  #Return
  #print(schema(spark_df_mod))
  #print(y)
#  print("part_6")
#  return(spark_df_mod)
#}


#
spark_dataframe_calculate_column_temperature_kelvin_from_column_temperature_celsius <- function(spark_df, col_celsius, replace=TRUE){
  
  #Apply conversion.
  if(replace==TRUE){
    spark_df_mod = withColumn(spark_df, col_celsius, SparkR::column(col_celsius)+273.15)
  }else{
    new_col_name = paste(col_celsius, "_kelvin", sep="")
    spark_df_mod = withColumn(spark_df, new_col_name, SparkR::column(col_celsius)+273.15)
  }
  
  #Return.
  return(spark_df_mod)
}

#
spark_dataframe_column_calculate_spark_dataframe_columns_dummies <- function(spark_df, spark_df_col, return_df=TRUE){
  
  #Obtain unique values from dataframe column.
  col_vals = spark_dataframe_column_give_unique_values(spark_df, spark_df_col)
  col_vals = sort(col_vals)
  
  #For each value create dummie column.
  spark_df_mod = spark_df
  names = c()
  for (i in 1:length(col_vals)){
    name_i = paste("is_",spark_df_col,"_",toString(col_vals[i]), sep="")
    names = c(names, name_i)
    #print(i)
    spark_df_mod = SparkR::withColumn(spark_df_mod, name_i, SparkR::ifelse(SparkR::column(spark_df_col)==toString(col_vals[i]),1,0))
    #showDF(spark_df_mod)
    #print(asdsad)
  }
  
  #Check condition of return.
  if(return_df==FALSE){
    spark_df_mod = SparkR::select(spark_df_mod, names)  
  }else{
    
  }
  
  #Return df.
  return(spark_df_mod)
  
}

#
folder_rename_files = function(folder_path, str_to_be_replaced, str_used_to_replace){
  
  #Rename files.
  files = folder_give_files(folder_path)
  paths = paste(folder_path, files, sep="/")
  #print(files)
  
  #Renamed files.
  new_files = gsub(str_to_be_replaced, str_used_to_replace, files)
  #print(new_files)
  new_paths = paste(folder_path, new_files, sep="/")
  
  #Copy instructions in R.
  file.copy(from = paths, to = new_paths)
  
}


#
#path_bin_modis_aqua_data <- "/media/qnap/Projects/P061.IL.TA.Dynamic/0.raw/MYD11A1_Israel"
#files_bin_modis_aqua_data = folder_give_subfolders_files(path_bin_modis_aqua_data)
#length(files_bin_modis_aqua_data)
folder_subfolders_files_move_to_folder <- function(path_folder, path_to_destination, remove=FALSE){
  
  #Obtain subfolders pahts from folder.
  sf = folder_give_subfolders(path_folder)
  
  #Write process.
  print("Starting process")
  
  #Give files for each subfolder.
  for (i in 1:length(sf)){
    files_i = folder_give_files(sf[i])
    
    #Move files to new folder destination.
    print(paste("Working on folder: ",sf[i], sep=""))
    files_move_to_folder(files_i, sf[i], path_to_destination, remove)
    
  }
  
  #Write process.
  print("Finish process")
  
}


#
#Working with bin data.s
date_from_julian_day_and_year <- function(jd, year){
  
  # #Calculate date.
  date = paste(year,"-01-01", sep="")
  
  if(is.na(jd)==TRUE){
    my_date <- "NA"
    
  }
  else{
    my_date <- as.Date(jd-1, origin = date)
  }
  
  #my_date = as.Date(paste0(year, '-', jd), '%Y-%j')
  
  #Return date.
  return(my_date)
}

#
dataframe_calculate_date_column_from_julian_day_column_and_year <- function(df, df_julian_day_col, year, df_date_col_name, remove_jd=FALSE){
  
  #Calculate df_date column.
  df_date_col = date_from_julian_day_and_year(df[[df_julian_day_col]],year)
  df_mod = df
  df_mod[df_date_col_name] = df_date_col
  
  #Return.
  if(remove_jd==TRUE){
    df_mod[df_julian_day_col] <- NULL
  }
  
  return(df_mod)
}

#
obtain_dataframe_from_Bin_data_create_single_band_raster_from_date_and_stars_raster_template <- function(df, df_date_column, date, r_templeate){
  
  #Create sf layer.
  df_mod =  df[df[[df_date_column]]==date,]
  df_mod = st_as_sf(df_mod, coords = c('x', 'y'), crs = st_crs(r_templeate))
  
  #Rasterize df,
  r_templeate[[1]][] = NA
  r_df_mod = st_rasterize(df_mod, r_templeate)
  
  #Create time band layer.
  r_df_mod = create_date_t_band_in_stars(r_df_mod, date, "time")
  
  #Return.
  return(r_df_mod)
}


#
obtain_dataframe_from_Bin_data_create_multiband_band_raster_from_stars_raster_template  <- function(df, df_date_column, r_templeate){
  
  #Obtain df_date_column values.
  dates = sort(unique(df[,c(df_date_column)]))
  dates = dates[!is.na(dates)]
  
  #Obtain rasters.
  list_of_rasters <- foreach(i = 1:length(dates)) %dopar%{
    
    print(paste("working on date :", dates[i], sep=""))
    obtain_dataframe_from_Bin_data_create_single_band_raster_from_date_and_stars_raster_template(df, df_date_column, dates[i], r_templeate)
  }
  
  #Append all rasters.
  list_of_rasters = compact(list_of_rasters)
  
  #Create UTCs column.
  #list_of_rasters = list_stars_raster_objects_calculate_utc_overpass_time_rasters(list_of_rasters)
  #
  
  #Create multiband raster.
  r_multi = modis_data_concatenate_list_of_rasters_imp(list_of_rasters)
  
  #Return.
  return(r_multi)
  
}  

#
obtain_modis_dataframe_from_Bin_data  <- function(path_rds, path_grid_layer, year, r_templeate, date_column ="time", julian_day_name_column="jd"){
  
  #Obtain Bin data.
  #Process df with data.
  path_df = path_rds
  print(paste("Reading Bin data : ", path_df, sep=""))
  df_Bin_data = as.data.frame(readRDS(path_df))
  
  #Process vector layer.
  grid = st_read(path_grid_layer)
  x_col = st_coordinates(grid)[,c("X")]
  y_col = st_coordinates(grid)[,c("Y")]
  grid = st_drop_geometry(grid)
  grid["x"] = x_col
  grid["y"] = y_col
  
  #Merge info from grid and id column of df.
  print("Finding x-y coordinates for cell ids from grid layer")
  df = dataframe_left_join_dataframe_by_identifier_columns(df_Bin_data, grid, c("id"), c("id"))
  cols = c(names(df_Bin_data),c("x", "y"))
  df = df[,c(cols)]
  
  #Calculating date in df.
  df = dataframe_calculate_date_column_from_julian_day_column_and_year(df, julian_day_name_column, year, date_column, TRUE)
  #print(head(df))
  
  #Obtain df from multiband raster.
  print("Rasterizing")
  r_multi = obtain_dataframe_from_Bin_data_create_multiband_band_raster_from_stars_raster_template(df, date_column, r_templeate)
  rm(df)
  
  #Create final df in regards multiband raster.
  print("Creating final df from raster")
  df_r_multi = stars_raster_object_give_dataframe(r_multi)
  
  #Return
  return(df_r_multi)
}    

#
#write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_modify_columnStructure <-function(df, dataset){
  
  #Applty modifications to data.
#  df_mod = df
#  cols_df_mod = names(df_mod)
#  df_mod = df_mod[cols_df_mod[! cols_df_mod %in% c("Emissivity","QC_Day","QC_Night","Day_view_angl","Night_view_angl")]]
  
  #Correct solar times columns.
#  df_mod["Day_view_time"] = df_mod["Day_view_time"]/10
#  df_mod["Night_view_time"] = df_mod["Night_view_time"]/10
  
  #Apply modifications in data.
  #mod col names.
#  cols = names(df_mod)
#  cols = cols[! cols %in% c("id","x","y","time")]
#  new_cols = paste(cols,"_",dataset,sep="")
#  for(i in 1:length(cols)){
#    colnames(df_mod)[colnames(df_mod) == cols[i]] <- new_cols[i]  
#  }
  
  
  
  #Return.
#  return(df_mod)
  
#}
write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_modify_columnStructure <- function(df, modis_dataset_type){
  
  #Applty modifications to data.
  df_mod = df
  cols_df_mod = names(df_mod)
  df_mod = df_mod[cols_df_mod[! cols_df_mod %in% c("Emissivity","QC_Day","QC_Night","Day_view_angl","Night_view_angl")]]
  
  #Correct solar times columns.
  df_mod["Day_view_time"] = df_mod["Day_view_time"]/10
  df_mod["Night_view_time"] = df_mod["Night_view_time"]/10
  
  #Apply modifications in data.
  #mod col names.
  cols = names(df_mod)
  cols = cols[! cols %in% c("id","x","y","time")]
  new_cols = paste(cols,"_",modis_dataset_type,sep="")
  for(i in 1:length(cols)){
    colnames(df_mod)[colnames(df_mod) == cols[i]] <- new_cols[i]  
  }
  
  #Return.
  return(df_mod)
  
}



#
write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_i_calculate_utc_overpass_time_columns <- function(df_i, r_modis_temp){
  
  #Apply modifications to df_i.
  df_i_mod = df_i
  
  #Reproject.
  id = df_i_mod["id"]
  x = df_i_mod["x"]
  y = df_i_mod["y"]
  df_i_mod_columns = data.frame(id=id,x=x,y=y)
  df_i_mod = dataframe_give_dataframe_reprojected(df_i_mod, c("x","y"), st_crs(r_modis_temp), 4326)
  
  #Obtain utc columns.
  vars = names(df_i)
  df_i_mod = dataframe_EPGS_4326_calculate_utc_overpass_time(df_i_mod, "Day_view_time_aqua")
  df_i_mod = dataframe_EPGS_4326_calculate_utc_overpass_time(df_i_mod, "Night_view_time_aqua")
  df_i_mod = dataframe_EPGS_4326_calculate_utc_overpass_time(df_i_mod, "Day_view_time_terra")
  df_i_mod = dataframe_EPGS_4326_calculate_utc_overpass_time(df_i_mod, "Night_view_time_terra")
  
  #Go back to initial crs.
  df_i_mod["x"] = NULL
  df_i_mod["y"] = NULL
  df_i_mod = dataframe_left_join_dataframe_by_identifier_columns(df_i_mod, df_i_mod_columns, c("id"), c("id"))
  df_i_mod = df_i_mod[order(df_i_mod[,c("id")],df_i_mod[,c("time")]),]
  rownames(df_i_mod) <- NULL 
  
  #Return df_i.
  return(df_i_mod)
  
}

#
write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_i_write_on_path_on_disk <- function(df_i, path_folder, date){
  
  #Write file in folder.
  path = paste(path_folder,"/df_r_modis_",date,".csv",sep="")
  write.csv(df_i,path, row.names = FALSE)
  
  #Return df_i.
  rm(df_i_mod)
  
}

#
dataframe_subset_by_column_year_month_values_from_column_date <- function(df, date_col, ym_col_vals){
  
  #
  df_mod = dataframe_date_column_calculate_dataframe_year_month_column(df, date_col, TRUE)
  
  #
  df_mod = dataframe_subset_by_column_values(df_mod, "year_month", ym_col_vals)
  
  #
  df_mod["year_month"] = NULL
  
  #
  return(df_mod)
  
}

#
write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_ym <- function(df, path_modis_postprocessed, r_modis_temp){
  
  #Obtain dates in df.
  times = unique(df[["time"]])
  
  #Create folder.
  tryCatch({
    dir.create(path_modis_postprocessed)
  },
  error = function(e){
    
  }
  )
  
  #Write for all periods.
  for (i in 1:length(times)){
    
    #Print process.
    print(paste("Working on date ",times[i],sep=""))
    
    #Subset df by period.
    df_i = dataframe_subset_by_column_values(df, "time", times[i])
    
    #For df_i calculate utc times columns.
    #Print process.
    paste("Calculating utc columns in df ",times[i],sep="")
    print(names(df_i))
    df_i =  write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_i_calculate_utc_overpass_time_columns(df_i, r_modis_temp)
    
    #For df_i write on dkis.
    paste("Writing df ",times[i]," on disk",sep="")
    print(names(df_i))
    write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_i_write_on_path_on_disk(df_i, path_modis_postprocessed, times[i])
    
    #remove df.
    rm(df_i)
    
  }
  
}

#
#rite_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk <-function(df, path_data, dataset, r_modis_temp){
  
  #Adjust structure of dataframe.
#  df_mod = write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_modify_columnStructure(df, dataset)
  
  #Create folders.
#  path_modis_postprocessed = paste(path_data,"/","lst","_modis_","aqua","/postprocessed", sep="")
  
  #Create folder for imputted data.
#  tryCatch({
#    dir.create(path_modis_postprocessed)
#  },
#  error = function(e){
    
#  }
#  )
  
  #Obtain all periods to extract data.
#  times = unique(df_mod[["time"]])
#  year_months = dates_give_unique_year_months(times) 
  
  #Write files for each period.
#  for (i in 1:length(year_months)){
    #Print process.
#    print(paste("Working in period ",year_months[i],sep=""))
    
    #Define path to postprocessed data.
#    path_modis_data_postprocessed_period = paste(path_modis_postprocessed,"/",year_months[i],sep="")
    
    #Subset df in year_month.
#    df_ym_i = dataframe_subset_by_column_year_month_values_from_column_date(df_mod, "time",year_months[i])
    
    #Write dfs per periods in year month df.
#    write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_ym(df_ym_i, path_modis_data_postprocessed_period, r_modis_temp)
    
    #remove df.
#    rm(df_ym_i)
    
#  }
  
  #
#  rm(df_mod)
#}

#
write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk <- function(df_aqua, df_terra, path_data, r_modis_temp){
  
  #Adjust structure of dataframe.
  print("starting procedure")
  df_aqua_mod = write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_modify_columnStructure(df_aqua, "aqua")
  df_aqua_mod["time"] = format(df_aqua_mod[,c("time")], "%Y-%m-%d")
  df_terra_mod = write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_modify_columnStructure(df_terra, "terra")
  df_terra_mod["time"] = format(df_terra_mod[,c("time")], "%Y-%m-%d")
  
  #merge dataframes.
  print("Merging aqua and terra data")
  tn = Sys.time()
  if(nrow(df_aqua_mod)>=nrow(df_terra_mod)){
    df_mod = dataframe_left_join_dataframe_by_identifier_columns(df_aqua_mod, df_terra_mod, c("id", "x","y","time"), c("id", "x","y","time"))
  }else{
    df_mod = dataframe_left_join_dataframe_by_identifier_columns(df_terra_mod, df_aqua_mod, c("id", "x","y","time"), c("id", "x","y","time"))
  }
  te = Sys.time() - tn
  print(te)#
  print(names(df_mod))
  
  #rm.
  rm(df_aqua_mod)
  rm(df_terra_mod)
  
  #Create folders.
  path_modis_postprocessed = paste(path_data,"/","lst","_modis_","aqua","/postprocessed", sep="")
  
  #Create folder for imputted data.
  tryCatch({
    dir.create(path_modis_postprocessed)
  },
  error = function(e){
    
  }
  )
  
  #Obtain all periods to extract data.
  times = unique(df_mod[["time"]])
  year_months = dates_give_unique_year_months(times) 
  
  #Write files for each period.
  for (i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Define path to postprocessed data.
    path_modis_data_postprocessed_period = paste(path_modis_postprocessed,"/",year_months[i],sep="")
    
    #Subset df in year_month.
    df_ym_i = dataframe_subset_by_column_year_month_values_from_column_date(df_mod, "time",year_months[i])
    
    #Write dfs per periods in year month df.
    print(names(df_ym_i))
    write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_ym(df_ym_i, path_modis_data_postprocessed_period, r_modis_temp)
    
    #remove df.
    rm(df_ym_i)
    
  }
  
  #
  rm(df_mod)
}

#
write_modis_RDS_preprocessed_dataframes_objects_on_disk <- function(path_terra, path_aqua, path_centoids, years, r_temp){
  
  #Write dataframes as RDS in disk.
  files_mod = folder_give_files(path_terra)
  files_myd = folder_give_files(path_aqua)
  
  #paths.
  paths_mod = paste(path_terra,files_mod,sep="/")
  paths_myd = paste(path_aqua,files_myd,sep="/")
  
  #Write df per year.
  for(i in 1:length(years)){
    year_i = years[i]
    paths_mod_i = paths_subset_by_string(paths_mod, year_i)
    paths_myd_i = paths_subset_by_string(paths_myd, year_i)
    
    print(paste("Working in year:", year_i))
    
    #Obtain df.
    print(paste("Writing df terra", year_i))
    df_bin_terra = obtain_modis_dataframe_from_Bin_data(paths_mod_i, path_centoids, year_i, r_temp)
    #Create RDS.
    p_terra = paste("/media/qnap/Projects/P071.Juan_David.IL.TA/Data/data/lst_modis_terra/storage/df_modis_lst_1km_",year_i,".rds",sep='')
    saveRDS(df_bin_terra, p_terra)
    rm(df_bin_terra)
    
    #Obtain df.
    print(paste("Writingh df aqua", year_i))
    df_bin_aqua = obtain_modis_dataframe_from_Bin_data(paths_myd_i, path_centoids, year_i, r_temp)
    #Create RDS.
    p_aqua = paste("/media/qnap/Projects/P071.Juan_David.IL.TA/Data/data/lst_modis_aqua/storage/df_modis_lst_1km_",year_i,".rds",sep='')
    saveRDS(df_bin_aqua, p_aqua)
    rm(df_bin_aqua)
    
  }
}

#
write_modis_dataframes_stars_raster_objects_from_Bin_data_on_disk <- function(years, path_data, r_temp){
  
  #
  for(i in 1:length(years)){
    
    year_i = years[1]
    
    #Paths to load data.
    p_storage_aqua = paste(path_data,"/lst_modis_aqua/storage/df_modis_lst_1km_",year_i,".rds",sep="")
    p_storage_terra = paste(path_data,"/lst_modis_terra/storage/df_modis_lst_1km_",year_i,".rds",sep="")
    #print(p_storage_aqua)
    #print(asdasd)
    #load dfs.
    print("starting lecture procedure")
    print(paste("Reading rds df aqua ", year_i, sep=""))
    df_aqua = as.data.frame(readRDS(p_storage_aqua))
    
    print(paste("Reading rds df terra ", year_i, sep=""))
    df_terra = as.data.frame(readRDS(p_storage_terra))
    #print(df_aqua)
    
    #Paths postprocessed to write dfs
    write_modis_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk(df_aqua, df_terra, path_data, r_temp)
    
    #Rm.
    rm(df_aqua)
    rm(df_terra)
  }
  
}

#
sparkly_dataframe_give_n_row <- function(d) {
  n <- nrow(d)
  if(!is.na(n)) {
    return(n)
  }
  d %>% 
    ungroup() %>%
    transmute(constant = 1.0) %>% 
    summarize(tot = sum(constant)) %>%
    pull()
}

#
sparkly_dataframe_rename_columns <-function(sparkly_df, cols, new_cols){
  
  #
  df_mod = sparkly_df
  
  #
  df_mod_cols = colnames(df_mod)
  
  #Obtain vector with all names including news.
  new_names = df_mod_cols
  for(i in 1:length(cols)){
    new_names = replace(new_names,new_names==cols[i],new_cols[i])
  }
  
  #Rename columns in sparklyr df.
  cols_1 = new_names 
  cols_2 = df_mod_cols
  exp_init = "sparklyr::select(df_mod,"
  exp_1 = paste(cols_1[1],"=",cols_2[1],sep="")
  exp = paste(exp_init,exp_1,sep="")
  
  #
  if(length(cols_2>1)){
    for(i in 2:length(cols_2)){
      exp_i = paste(",",cols_1[i],"=",cols_2[i],sep="")
      exp = paste(exp,exp_i,sep="")
    }
  }
  exp_end = paste("df_mod = ",exp,")",sep="")
  eval(parse(text = exp_end))
  
  #Return.
  return(df_mod)
  
}

#
sparkly_dataframe_drop_columns <-function(sparkly_df, cols){
  
  #
  df_mod = sparkly_df
  df_colnames = colnames(df_mod)
  df_colnames = df_colnames[!df_colnames %in% cols]
  
  #
  df_mod = df_mod[df_colnames]
  return(df_mod)
}

#
#
ml_create_string_formula <- function(x,y){
  
  #
  x_vars = x
  y_var = y
  
  #
  exp_init = y_var
  exp = paste(exp_init," ~ ",x_vars[1]," ",sep="")
  if(length(x_vars)>1){
    for(i in 2:length(x_vars))
      exp = paste(exp,"+ ",x_vars[i]," ",sep="")
  }
  
  #
  return(exp)
}

#
sparkly_dataframe_raster_impute_missing_values <- function(df, model, target_col, predictors){
  
  #
  sparkly_df_mod = df
  
  print("Starting procedure")
  #Divide spark_df on na and non-naa parts.
  sparkly_df_na = sparkly_df_mod %>% sparklyr::filter(is.na(rlang::sym(target_col)))#
  sparkly_df_non_na = sparkly_df_mod %>% sparklyr::filter(!is.na(rlang::sym(target_col)))
  
  #Predict on na df.
  type_model = class(model)[3]
  
  if(type_model=="ml_model_prediction"){
    print("Predicting in na values")
    sparkly_df_pred = ml_predict(model, sparkly_df_na)
    
  }
  else{
    
    print("Predicting in na values")
    sparkly_df_pred <- ml_transform(
      model,
      ft_r_formula(sparkly_df_na, eval(parse(text = ml_create_string_formula(predictors,target_col))))
    )
    
  }
  
  
  #Impute missing values.
  new_df_1 = sparkly_df_non_na
  new_df_2 = sparkly_dataframe_drop_columns(sparkly_df_pred, c(target_col))
  new_df_2 = sparkly_dataframe_rename_columns(new_df_2, c("prediction"), c(target_col))
  new_df_2 = sparkly_dataframe_drop_columns(new_df_2, c("label"))
  new_df_2 = sparkly_dataframe_drop_columns(new_df_2, c("features"))
  new_df_2 = new_df_2[colnames(new_df_1)]
  
  print("Filling na values")
  new = dplyr::union_all(new_df_1, new_df_2)
  
  print("Finishing procedure")
  
  #Return df.
  return(new)
}

#
sparkly_dataframe_subset_by_column_values <- function(sparkly_df, spark_df_col, values, convert_base_df=FALSE){
  
  #Obtain df.
  df_mod = sparkly_df %>% sparklyr::filter(rlang::sym(spark_df_col) %in% values)
  
  #Chech wether convert to base dataframee or not.
  if(convert_base_df==TRUE){
    df_mod = sparklyr::collect(df_mod)
    df_mod = as.data.frame(df_mod)
  }
  
  #Return df.
  return(df_mod)
  
}

#Create function that imputes values through trained model.
spark_dataframe_impute_missing_values <- function(spark_df, model, target_col){
  
  #Obtain df.
  spark_df_mod = spark_df
  
  #Divide spark_df on na and non-naa parts.
  #
  spark_df_na = spark_dataframe_subset_by_column_nan_values(spark_df_mod, target_col, TRUE)
  spark_df_na = SparkR::drop(spark_df_na, target_col)
  
  #
  spark_df_non_na = spark_dataframe_subset_by_column_nan_values(spark_df_mod, target_col, FALSE)
  
  #Predict on na df.
  spark_df_pred = SparkR::predict(model, spark_df_na)
  spark_df_pred = withColumnRenamed(spark_df_pred,target_col,"prediction")
  
  #Append both dataframes.
  spark_df_imputed = SparkR::union(spark_df_na, spark_df_non_na)
  
  #Return df.
  return(spark_df_imputed)
}

#
sparkly_dataframe_column_give_unique_values <- function(sparkly_df, col){
  
  #
  vals = sparkly_df %>% sparklyr::select(col) %>% sparklyr::distinct() %>% sparklyr::collect() %>% as.data.frame() %>% as.vector
  vals = vals[[1]]
  
  #
  return(vals)
}

#
spark_dataframe_calculate_column_temperature_celsius_from_column_temperature_kelvin <- function(spark_df, col_kelvin, replace=TRUE){
  
  #Apply conversion.
  if(replace==TRUE){
    spark_df_mod = withColumn(spark_df, col_kelvin, SparkR::column(col_kelvin)-273.15)
  }else{
    new_col_name = paste(col_kelvin, "_celsius", sep="")
    spark_df_mod = withColumn(spark_df, new_col_name, SparkR::column(col_kelvin)-273.15)
  }
  
  #Return.
  return(spark_df_mod)
}

#
write_sparkly_dataframe_stars_raster_object_from_sparkly_dataframe_and_dates <- function(df, path_sparkly_df_folder, var_name, day_time_col ,days_of_selection){
  
  
  print("starting procedure")
  #
  vars = c("id", "x", "y", day_time_col, var_name)
  
  #
  sparkly_df_mod = df
  sparkly_df_mod = sparkly_df_mod[vars]
  
  print("subseting by dates of selection")
  #
  sparkly_df_mod = sparkly_dataframe_subset_by_column_values(sparkly_df_mod, day_time_col, days_of_selection)
  
  print("Writting df on disk")
  print(paste("Writting on : ",path_sparkly_df_folder,sep=""))
  spark_write_csv(sparkly_df_mod, path_sparkly_df_folder , mode = "overwrite")
  print("Procedure finished")
}


#
read_stars_raster_object_from_sparkly_dataframe_stars_raster_object_and_dates <- function(path_sparkly_df_folder, r_temp, var_name){
  
  print("starting procedure")
  print("Reading files")
  files = folder_give_files(path_sparkly_df_folder)
  files = paths_subset_by_strings(files, c("_SUCCESS"), FALSE)
  csv_list <- lapply(paste(path_sparkly_df_folder,files,sep="/"), read.csv)
  df <- do.call(rbind, csv_list)
  df <- df[order(df[,c("time")],decreasing=FALSE),]
  
  print("Creation of raster")
  r_sparkly_df_mod = stars_raster_object_from_dataframe_v2(df, r_temp, var_name)
  
  print("Procedure finished")
  #
  return(r_sparkly_df_mod)
}

#
get_legend<-function(myggplot){
  tmp <- ggplot_gtable(ggplot_build(myggplot))
  leg <- which(sapply(tmp$grobs, function(x) x$name) == "guide-box")
  legend <- tmp$grobs[[leg]]
  return(legend)
}

#
dataframe_column_give_unique_values <- function(df, col){
  
  #
  vals = sort(unique(as.vector(df[,c(col)])))
  
  #Return.
  return(vals)
}

#
read_csv_dataframes_from_ims_folder_storage <- function(path_ims_storage, vars_in_common){
  
  #
  print("Reading files")
  
  #
  fnames <- folder_give_files(path_ims_storage)
  paths = paste(path_ims_storage, fnames, sep="/")
  
  #Working only in files containing data.
  paths_data = c()
  for(i in 1:length(sizes)){
    
    if(sizes[i]>=5){
      paths_data = c(paths_data,paths[i])
    }
  }
  paths = paths_data
  csv <- lapply(paths, read.csv)
  names_csv = c("datetime_hour", "period", "stationId", "longitude", "latitude", vars_in_common)
  
  #
  print(names(csv[[1]]))
  
  new_csv = list()
  print("Binding files by common columns")
  for(i in 1:length(csv)){
    
    print(paste("Binding file: ", paths[i],sep=""))
    new_csv[[i]] = csv[[i]][,c(names_csv)]
  }
  df <- do.call(rbind, new_csv)
  
  #
  return(df)
  
}

#
read_csv_dataframes_from_ims_folder_storage_v2_downloading_from_r <- function(path_ims_storage, vars_in_common){
  
  #
  print("Reading files")
  
  #
  print("Part1")
  fnames <- folder_give_files(path_ims_storage)
  paths = paste(path_ims_storage, fnames, sep="/")
  sizes = files_give_sizes(paths)
  
  #Working only in files containing data.
  paths_data = c()
  for(i in 1:length(sizes)){
    if(sizes[i]>=5){
      paths_data = c(paths_data,paths[i])
    }
  }
  paths = paths_data
  #
  print("Part2")
  csv <- lapply(paths, read.csv)
  names_csv = c("datetime", "stationId", vars_in_common)
  new_csv = list()
  #csv = list()
  #for(i in 1:length(paths)){
  #  print(paste("Reading path : ",paths[i],sep=""))
  #  csv[[i]] = read.csv(paths[i])
  #  print(head(csv[[i]]))
  #}

  #
  print("Part3")
  print("Binding files by common columns")
  for(i in 1:length(csv)){
    print(paste("Binding file: ", paths[i],sep=""))
    if(length(names(csv[[i]]))>2){
      tryCatch({
        new_csv[[i]] = csv[[i]][,c(names_csv)]
      },
      error = function(e){
        
      }
      )
    }
  }
  
  #
  print("Part4")
  df <- do.call(rbind, new_csv)
  
  #
  return(df)
}

#
write_ims_dataframe_stars_raster_object_month_on_disk <- function(path_postprocessed_period, df_r_temp_mod, df_data_ims, period, vars, func){
  
  #Subset df by periods.
  times = dataframe_column_give_unique_values(df_data_ims, "period")
  ym = dates_give_year_months(times, TRUE)
  df_dates = data.frame(date = times, year_month=ym)
  df_dates_period = dataframe_subset_by_column_values(df_dates, "year_month", period)
  #print(df_dates)
  df_dates_period = df_dates_period[,c("date")]
  
  #Subset df ims data.
  df_data_ims_mod = dataframe_subset_by_column_values(df_data_ims, "period", df_dates_period)
  
  #Perform joins.
  df_r_temp_mod_2 = df_r_temp_mod
  for(i in 1:length(df_dates_period)){
    print(paste("Working in date ",df_dates_period[i],sep=""))
    df_r_temp_mod_2["time"] = df_dates_period[i]
    
    print("v1")
    df_k = dataframe_subset_by_column_values(df_r_temp_mod_2, "id", c(9152))
    print(df_k)
    
    print("v2")
    #df_k = dataframe_subset_by_column_values(df_data_ims_mod, "id", c(9152))
    #print(df_k)
    
    df_new = dataframe_left_join_dataframe_by_identifier_columns(df_r_temp_mod_2, df_data_ims_mod, c("stationId", "time"), c("stationId","period"))
    df_new = df_new[,c("id","x","y","time",vars)]
    info = dataframe_give_info(df_new)
 
    #Write df on disk.
    path = paste(path_postprocessed_period,"/df_r_ims_",df_dates_period[i],".csv",sep="")
    print("v3")
    df_k = dataframe_subset_by_column_values(df_new, "id", c(9152))
    #print(df_k)
    
    #Aggrefate over all the stations falling in the same pixel grid.
    #print(head(df_new))
    name_new = paste("TD_",func,sep="")
    print("f1")
    df_new = dataframe_aggregate_by_columns_and_function(df_new, c("id","time"), name_new, "mean2")
    print("f2")
    TD_column = df_new[paste(name_new,"mean2",sep="_")]
    df_new[paste(name_new,"mean2",sep="_")] = NULL
    print("f3")
    df_new[name_new] = TD_column
    print("f4")
    df_new[sapply(df_new, is.infinite)] <- NA
    print("f5")
    df_k = dataframe_subset_by_column_values(df_new, "id", c(9152))
    print("f6")
    print(df_k)
    
    print(path)
    write.csv(df_new, path, row.names = FALSE)
    #print(sdasdasd)
    
    #
    rm(df_new)
  }
  
  #Rm.
  rm(df_r_temp_mod_2)
  rm(df_data_ims_mod)
  rm(df_dates)
  rm(df_dates_period)
  
}

#
write_ims_dataframes_stars_raster_object_months_on_disk <-function(df_ims_data, df_r_temp, df_vector_layer_stations, path_to_ims_data, vars, func, year_months_selected=NULL){
  
  #
  if(!file.exists(path_to_ims_data)){
    tryCatch({
      dir.create(path_to_ims_data)
    },
    error = function(e){
      
    }
    )
  }else{
  
  }
  
  #
  print("v1")
    
  #Define paths.
  print("Starting procedure")
  path_storage_data = paste(path_to_ims_data,"storage",sep="/")
  path_postprocessed_data = paste(path_to_ims_data,"postprocessed",sep="/")
  
  #
  if(!file.exists(path_storage_data)){
    tryCatch({
      dir.create(path_storage_data)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  
  #
  if(!file.exists(path_postprocessed_data)){
    tryCatch({
      dir.create(path_postprocessed_data)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  
  #
  print("Calculating daily aggregations")
  df_1 = dataframe_aggregate_by_columns_and_function(df_ims_data, c("stationId", "period"), vars[1], func)
  #print("c1")
  if(length(vars)>=2){
    for(i in 2:length(vars)){
      #print("c3")
      df_i = dataframe_aggregate_by_columns_and_function(df_1, c("stationId", "period"), vars[i], func)
      #print("c4"
      df_1 = dataframe_left_join_dataframe_by_identifier_columns(df_1, df_i, c("stationId", "period"), c("stationId", "period"))
      #print("c5")
    }
  }
  df = df_1
  
  #Obtain df_r_temp base.
  #print("c5")
  
  print("l0")
  df_k = dataframe_subset_by_column_values(df_r_temp, "id", c(9152))
  print(df_k)
  
  print("l01")
  df_k = dataframe_subset_by_column_values(df_vector_layer_stations, "id", c(9152))
  print(df_k)
  
  df_r_temp = dataframe_mapping_dataframe_column_values_by_common_column(df_r_temp, df_vector_layer_stations, "id", "stationId")
  
  
  
  print("l1")
  df_k = dataframe_subset_by_column_values(df_r_temp, "id", c(9152))
  print(df_k)
  times = dataframe_column_give_unique_values(df, "period")
  year_months = dates_give_unique_year_months(times, TRUE)
  
  #print("c6")
  if(is.null(year_months_selected)){
    
  }else{
    year_months = intersect(year_months,year_months_selected)
  }
  
  #Create dataframe per period.
  #print("c7")
  for(i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Path
    path_postprocessed_period = paste(path_postprocessed_data,year_months[i],sep="/")
    
    #Create folders in preprocessed folder.
    folder_create_subfolder(path_postprocessed_data,year_months[i])
    
    #Write IMS dataframes per period.
    print(path_postprocessed_period)
    write_ims_dataframe_stars_raster_object_month_on_disk(path_postprocessed_period, df_r_temp, df, year_months[i], paste(vars,func,sep="_"), func)
    #print("c9")
  }
  
  #rm.
  rm(df)
  rm(df_1)
  print("Finishing writting files")
}

#
ims_data_give_variables <- function(files, path_storage_ims){
  
  #
  files = folder_give_files(path_storage_ims)
  paths = paste(path_storage_ims, files, sep="/")
  names_dfs = names(read.csv(file=paths[1],nrows=1))
  for(i in 2:length(paths)){
    names_dfs_i = names(read.csv(file=paths[i],nrows=1))
    names_dfs = intersect(names_dfs,names_dfs_i)
  }

  #return.
  return(names_dfs)
  
}

#
sparkly_dataframe_subset_by_column_nan_values <-function(sparkly_df, df_col, by_na =TRUE){
  
  #
  sparkly_df_mod = sparkly_df
  
  if(by_na!=TRUE){
    sparkly_df_mod = sparkly_df_mod %>% sparklyr::filter(!is.na(rlang::sym(df_col)))
    
  }else{
    sparkly_df_mod = sparkly_df_mod %>% sparklyr::filter(is.na(rlang::sym(df_col)))
    
  }
  
  #
  return(sparkly_df_mod)
  
}


#
spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations <-function(spark_df, var, func){
  
  #
  spark_df_mod = spark_df
  
  #
  name = paths_subset_by_strings(names(spark_df_mod), var, TRUE)
  
  #Correct daily.
  spark_df_agg = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c("time"), name, func)
  name_2 = paths_subset_by_strings(names(spark_df_agg), var, TRUE)
  spark_df_corrected_daily = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_aggregations(spark_df_mod, "time", name, spark_df_agg, name_2, TRUE)
  
  #Correct montly.
  spark_df_agg_monthly_agg_modis_lst = spark_dataframe_aggregate_by_columns_and_function(spark_dataframe_date_column_calculate_spark_dataframe_year_month_column(spark_df_mod, "time", TRUE), c("year_month"), name, func)
  name_3 = paths_subset_by_strings(names(spark_df_agg_monthly_agg_modis_lst), var, TRUE)
  spark_df_corrected_monthly = spark_dataframe_correct_column_missing_values_by_spark_dataframe_monthly_aggregations(spark_df_corrected_daily, "time", name, spark_df_agg_monthly_agg_modis_lst, name_3, TRUE)
  
  
  #
  spark_df_mod = spark_df_corrected_monthly
  
  #
  return(spark_df_mod)
  
}

#
#read_spark_dataframes_k_nearest_neigbors_features <- function(path_features, variable, func, correct_missing_values=FALSE){
  
  #Obtain paths.
#  files = folder_give_files(path_features)
  #print(files)
#  files = paths_subset_by_strings(files, variable, TRUE)
  #print(files)
#  paths = paste(path_features, files, sep="/")
  #print(paths)
  
  #Order paths
#  new_paths = c()
#  for(i in 1:length(paths)){
#    path_i = paths_subset_by_strings(paths, paste("neighbors",i,func, sep='_'), TRUE)
#    new_paths = c(new_paths,path_i)
#  }
  
  #Create list.
#  features = list()
#  for(i in 1:length(new_paths)){
    
    #
#    print(paste("Reading feature ", i, sep=""))
    
    #
#    path_spark_df_target_feature_i = new_paths[i]
#    spark_df_target_feature_i = load_spark_dataframes(path_spark_df_target_feature_i)
    
#    if(correct_missing_values==TRUE){
#      spark_df_target_feature_i = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations(spark_df_target_feature_i, variable, func)
#    }
    
    #Append feature.
#    features[[i]] = spark_df_target_feature_i
#  }
  
  #Create spark dataframe with all features.
#  spark_df = features[[1]]
  
#  if(length(features)>=2)
#    for(i in 2:length(features)){
#      sparK_df_i = features[[i]]
#      name_i = names(features[[i]])[3]
#      print(paste("Binding feature ", name_i, sep=""))
#      spark_df = spark_dataframe_get_columns_from_spark_dataframe_v2(spark_df, sparK_df_i, c("time","id"), c("time", "id"), c(name_i))
#    }
  
  #Return.
#  return(spark_df)
  
#}

#
write_spark_dataframes_features_corrected_column_missing_values <- function(path_feature, variable, func, selected_paths=NULL){
  
  #Obtain paths.
  files = folder_give_files(path_feature)
  #print(files)
  files = paths_subset_by_strings(files, variable, TRUE)
  #print(files)
  paths = paste(path_feature, files, sep="/")
  
  #Order paths
  new_paths = c()
  for(i in 1:length(paths)){
    path_i = paths_subset_by_strings(paths, paste("neighbors",i,func, sep='_'), TRUE)
    new_paths = c(new_paths,path_i)
  }
  
  
  #
  if(is.null(selected_paths)==FALSE){
    
    new_paths = intersect(new_paths,selected_paths)
  }
  
  #
  for(i in 1:length(new_paths)){
    
    #
    print(paste("Reading feature ", i, sep=""))
    
    #
    path_spark_df_target_feature_i = new_paths[i]
    spark_df_target_feature_i = load_spark_dataframes(path_spark_df_target_feature_i)
    spark_df_target_feature_i = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations(spark_df_target_feature_i, variable, func)
    
    #Overwrite feature.
    new_path_i = paste(new_paths[i],"_imputed",sep="")
    print(paste("writting imputed feature ", new_path_i, sep=""))
    write.df(spark_df_target_feature_i, new_path_i, source="parquet", "overwrite")
  }
  
}

#
dataframe_column_give_unique_values <- function(df, col){
  
  #
  vals = sort(unique(df[,c(col)]))
  
  #Return.
  return(vals) 
}

#
read_csv_dataframes_from_ims_folder_bin_folder <- function(path_ims_data, path_ims_metadata, df_ims_stations_metadata_complement=NULL){
  
  #Read data.
  df_stations_bin = as.data.frame(read_csv(path_ims_data))
  colnames(df_stations_bin)[which(colnames(df_stations_bin) == 'datetime')] <- 'datetime_hour'
  df_stations_bin[,c("stationId")] <- as.integer(df_stations_bin[,c("stationId")]) 
  df_stations_metadata = as.data.frame(read_csv(path_ims_metadata))
  
  #Complete metada dataframe.
  stations_missing = dataframe_column_give_unique_values(df_ims_stations_metadata_complement, "stationId")
  df_stations_metadata_na = dataframe_subset_by_column_values(df_stations_metadata, "stationId", stations_missing)
  df_stations_bin = dataframe_mapping_dataframe_columns_values_by_common_column(df_stations_bin, df_stations_metadata, c("stationId"), c("latitude", "longitude"))
  df_stations_bin_na_lat = dataframe_subset_by_column_values(df_stations_bin, "latitude", c(NA))
  df_stations_bin_na_lat["latitude"] = NULL
  df_stations_bin_na_lat["longitude"] = NULL
  df_stations_bin_na_lat = dataframe_mapping_dataframe_columns_values_by_common_column(df_stations_bin_na_lat, df_ims_stations_metadata_complement, c("stationId"), c("latitude", "longitude"))
  df_stations_bin_non_na_lat = df_stations_bin[!is.na(df_stations_bin[,c("latitude")]),]
  df_stations = dplyr::bind_rows(df_stations_bin_non_na_lat, df_stations_bin_na_lat)
  
  #Add period column.
  time = as.Date(as.POSIXct(df_stations[,c("datetime_hour")]))
  df_stations["period"] = time
  
  #Order
  common_vars = c("datetime_hour", "period", "stationId","longitude", "latitude")
  names_all = names(df_stations)
  vars = names_all[-which(names_all %in% common_vars)]
  df_stations = df_stations[,c(common_vars, vars)]
  df_stations[,c("datetime_hour")] <- as.character(df_stations[,c("datetime_hour")]) 
  
  #
  return(df_stations)
}

#
write_spark_dataframe_on_disk <- function(spark_df, dataframe_name){
  
  #
  path = paste("/media/qnap/Projects/P071.Juan_David.IL.TA/data/dataframes",dataframe_name,sep="")
  
  #
  write.df(spark_df, path)
  
}

#
dataframe_ims_data_preprocessed_correct_stations_without_x_y_coordinates <- function(df, df_stations_missed_metadata){
  
  #Correct
  df_stations_bin_na_lat = dataframe_subset_by_column_values(df, "latitude", c(NA))
  df_stations_bin_na_lat["latitude"] = NULL
  df_stations_bin_na_lat["longitude"] = NULL
  df_stations_bin_na_lat = dataframe_mapping_dataframe_columns_values_by_common_column(df_stations_bin_na_lat, df_stations_missed_metadata, c("stationId"), c("latitude", "longitude"))
  df_stations_bin_non_na_lat = df[!is.na(df[,c("latitude")]),]
  df_stations = dplyr::bind_rows(df_stations_bin_non_na_lat, df_stations_bin_na_lat)
  df_stations_info = dataframe_give_info(df_stations)
  df = df_stations
  
  #Return
  return(df)
}


#MOD
read_spark_dataframes_k_nearest_neigbors_features <- function(path_features, variables, func, correct_missing_values=FALSE, type="csv", selected_paths=NULL){
  
  
  variable = variables[1] 
  
  #Obtain paths.
  print(path_features)
  files = folder_give_files(path_features)
  
  #print("v1")
  #print(files)
  files = paths_subset_by_strings(files, variables, TRUE)
  #print(files)
  #print("v2")
  paths = paste(path_features, files, sep="/")
  #print(paths
  #print("v3")
  print(paths)
  #print(asdadasd)
  
  
  #Order paths
  new_paths = c()
  for(i in 1:length(paths)){
    path_i = paths_subset_by_strings(paths, paste("neighbors",i,func, sep='_'), TRUE)
    new_paths = c(new_paths,path_i)
  }
  
  #
  if(is.null(selected_paths)==FALSE){
    
    new_paths = intersect(new_paths,selected_paths)
  }
  
  #Create list.
  features = list()
  for(i in 1:length(new_paths)){
    
    #
    path_spark_df_target_feature_i = new_paths[i]
    
    if(type=="parquet"){
      print(paste("Reading feature ", path_spark_df_target_feature_i, sep=""))
      spark_df_target_feature_i = load_spark_dataframes(path_spark_df_target_feature_i)
      
      if(correct_missing_values==TRUE){
        spark_df_target_feature_i = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations(spark_df_target_feature_i, variable, func)
      }
      
    }
    else{
      new_path_i = paste(path_spark_df_target_feature_i,"/*",sep="")
      #new_path_i = path_spark_df_target_feature_i
      print(paste("Reading feature ", new_path_i, sep=""))
      spark_df_target_feature_i = read.df(new_path_i, "parquet", header="true")
      
      if(correct_missing_values==TRUE){
        spark_df_target_feature_i = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations(spark_df_target_feature_i, variable, func)
      }
    }
    
    #Append feature.
    features[[i]] = spark_df_target_feature_i
  }
  
  #Create spark dataframe with all features.
  spark_df = features[[1]]
  
  if(length(features)>=2)
    for(i in 2:length(features)){
      sparK_df_i = features[[i]]
      name_i = names(features[[i]])[3]
      print(paste("Binding variable ", name_i, sep=""))
      spark_df = spark_dataframe_get_columns_from_spark_dataframe_v2(spark_df, sparK_df_i, c("time","id"), c("time", "id"), c(name_i))
    }
  
  #Return.
  return(spark_df)
  
}

#
sparkly_dataframe_select_columns <- function(df, cols){
  
  #
  df_mod = df
  #
  df_name = "df_mod"
  exp_init = paste("sparklyr::select(",df_name,",",sep="")
  exp_init
  
  #
  exp_1 = paste("'",cols[1],"'",sep="")
  
  #
  if(length(cols)==1){
    exp = exp_1
  }
  else{
    for(i in 2:length(cols)){
      if(i==2){
        exp_i = paste("'",cols[i],"'",sep="")
        exp = paste(exp_1, exp_i,sep=",") 
      }
      else{
        exp_i = paste("'",cols[i],"'",sep="")
        exp = paste(exp, exp_i,sep=",") 
      }
    }
  }
  
  #
  exp = paste(exp_init,exp,sep="")
  
  #
  exp_end = ")"
  exp = paste(exp,exp_end,sep="")
  
  #Return.
  print(exp)
  df_to_return = eval(parse(text=exp))
  
  #
  return(df_to_return)
}



#
rewrite_nearest_neigbors_features_with_corrected_missing_values <- function(paths_nearest_neigbors_features,func){
  
  #
  for(i in paths_nearest_neigbors_features){
    
    #
    print(paste("Reading variable : ", i, sep=""))
    
    #
    spark_df_target_feature_i = load_spark_dataframes(i)
    
    #
    var_i = names(spark_df_target_feature_i)
    var_i = var_i[!var_i == 'time']
    var_i = var_i[!var_i == 'id']
    
    #
    spark_df_target_feature_i = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_and_montly_aggregations(spark_df_target_feature_i, var_i, func)
    
    #
    new_path_i = paste(i, "corrected_missing_values", sep="_")
    
    #
    print(paste("writing variable : ", new_path_i, sep=""))
    
    write.df(spark_df_target_feature_i,new_path_i, mode="overwrite")
    
  }
  
}

#
h2o_dataframe_subset_by_column_nan_values <- function(h2o_df, df_col, by_na =TRUE){
  
  #
  h2o_df_mod = h2o_df
  
  print("1")
  if(by_na!=TRUE){
    
    #
    mask <- is.na(h2o_df_mod[, df_col])
    h2o_df_mod <- h2o_df_mod[!mask, ]
    print("2")
    
  }else{
    print("3")
    mask <- is.na(h2o_df_mod[, df_col])
    print("3.1")
    h2o_df_mod <- h2o_df_mod[mask, ]
    print("3.2")
    print("4")
  }
  print("5")
  
  #
  return(h2o_df_mod)
}

#
#h2o_grid_get_results <- function(h2oGrid, train_set, test_set){
  
  #
#  n = length(h2oGrid@model_ids)
  
  #
#  orderPresented = c()
#  models = c()
#  id = c()
#  rmse_train = c()
#  rmse_test = c()
  
  #
#  for (i in 1:n){
    
    #
#    model_i = h2o.getModel(h2oGrid@model_ids[[i]])
#    model_i_id = h2oGrid@model_ids[[i]]
#    perf_i_train = h2o.performance(model = model_i, newdata = train_set)
#    perf_i_train = h2o.rmse(perf_i_train)
#    perf_i_test = h2o.performance(model = model_i, newdata = test_set)
#    perf_i_test = h2o.rmse(perf_i_test)
    
    #
#    orderPresented = c(orderPresented,i)
#    models = c(models, model_i)
#    id = c(id, model_i_id)
#    rmse_train = c(rmse_train, perf_i_train)
#    rmse_test = c(rmse_test, perf_i_test)
#  }
  
  #
#  dl = data.frame(orderPresented=orderPresented,id=id,rmse_train=rmse_train, rmse_test=rmse_test)
#  dl = dl[order(dl[,c("rmse_test")]),]
  
  #Show two best models.
#  dl_ids = dl[["orderPresented"]][1:3]
  
#  for (j in dl_ids){
#    model_j = h2o.getModel(h2oGrid@model_ids[[j]])
#    print(model_j)
#    print("---------------------------------------------------------------------")
#  }
#}


#
h2o_grid_get_results <- function(h2oGrid, train_set, test_set){
  
  print("v1")
  #
  n = length(h2oGrid@model_ids)
  
  #
  orderPresented = c()
  models = c()
  id = c()
  rmse_train = c()
  rmse_test = c()
  
  print("v2")
  
  #
  for (i in 1:n){
    #
    print("v2.1")
    model_i = h2o.getModel(h2oGrid@model_ids[[i]])
    model_i_id = h2oGrid@model_ids[[i]]
    perf_i_train = h2o.performance(model = model_i, newdata = train_set)
    perf_i_train = h2o.rmse(perf_i_train)
    perf_i_test = h2o.performance(model = model_i, newdata = test_set)
    perf_i_test = h2o.rmse(perf_i_test)
    #
    print("v2.2")
    orderPresented = c(orderPresented,i)
    models = c(models, model_i)
    id = c(id, model_i_id)
    rmse_train = c(rmse_train, perf_i_train)
    rmse_test = c(rmse_test, perf_i_test)
  }
  
  #
  print("v3")
  print(orderPresented)
  print(id)
  print(rmse_train)
  print(rmse_test)
  dl = data.frame(orderPresented=orderPresented,id=id,rmse_train=rmse_train, rmse_test=rmse_test)
  dl = dl[order(dl[,c("rmse_test")]),]
  print(dl)
  
  print("v4")
  
  #Show two best models.
  if(dim(dl)[1]>=3){
    dl_ids = dl[["orderPresented"]][1:3]
  }
  else{
    dl_ids = dl[["orderPresented"]][1:dim(dl)[1]]
  }
  
  #
  print("v5")
  print("Results best two models: ")
  
  #
  for (j in dl_ids){
    model_j = h2o.getModel(h2oGrid@model_ids[[j]])
    print(model_j)
    print("---------------------------------------------------------------------")
  }
}

#
h2o_dataframe_raster_impute_missing_values <- function(h2o_df, model, target_col, predictors){
  
  #
  print("v1")
  order_names_h2o_df = names(h2o_df)
  
  #
  h2o_df_mod = h2o_df
  
  #print("Starting procedure")
  #Divide spark_df on na and non-naa parts.
  h2o_df_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, TRUE)
  h2o_df_non_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, FALSE)
  
  #Subset by predictors
  print("v2")
  cols = c(predictors, target_col)
  h2o_df_na_to_predict <- h2o_df_na[,c(cols)]
  names(h2o_df_na_to_predict)
  
  #Predict on na df.
  print("v3")
  predictions =  h2o.predict(object = model, newdata = h2o_df_na_to_predict)
  
  #Impute missing values.
  print("Filling na values")
  print("v4")
  h2o_df_na[target_col] <- NULL
  print("v4.1")
  h2o_df_na["predictions"] <- predictions
  print("v4.2")
  names(h2o_df_na)[names(h2o_df_na) == "predictions"] <- target_col
  print("v4.3")
  #print(names(h2o_df_na))
  #print(order_names_h2o_df)
  #print(adasdasdaa)
  h2o_df_na <- h2o_df_na[,order_names_h2o_df]
  print("v4.4")
  
  #
  print("v5")
  print("Finishing procedure")
  new = h2o.rbind(h2o_df_non_na, h2o_df_na)
  
  #Return df.
  return(new)
  
}

#
#The data could be extensive and large so it is important to guarantee a lot of ram memory.
read_dataframe_era5_stars_raster_object_from_Bin_data <- function(path_to_era5_data, var, year, israel_32636, r_temp){
  
  #
  files = folder_give_files(path_to_era5_data) 
  paths_sub = paths_subset_by_strings(files, c(var))
  paths_sub = paths_subset_by_strings(paths_sub, c(year))
  print(paste("The ncdf file associated is : ",paths_sub[1], sep=""))
  
  #Process data.
  print("Reading raster")
  israel_WSG84 = st_transform(israel_32636, 4326)
  r = era5_data_create_raster_v2(paths_sub[1], path_to_era5_data, israel_32636, var, r_temp)
  times = st_dimensions(r)$time$values
  dates = as.Date(times) 
  df_times_dates = data.frame(time=times ,date= dates)
  
  #
  print("Aggregating raster by dates")
  
  #
  unique_dates = unique(dates)
  dates_means = list()
  for(i in 1:length(unique_dates)) {
    print(paste("Woring in date : ", unique_dates[i],sep=""))
    sel = which(df_times_dates$date == unique_dates[i])
    s = r[,,,sel]
    r_i = st_apply(s, 1:2, mean, na.rm = TRUE)
    r_i = create_date_t_band_in_stars(r_i, unique_dates[i], "time")
    dates_means[[i]] = r_i
    rm(r_i)
    rm(s)
    rm(sel)
  }
  r = list_of_rasters = modis_data_concatenate_list_of_rasters(dates_means)
  r = setNames(r, c(paste(var, "mean",sep="_")))
  
  #
  print("Creating dataframe")
  df_r = stars_raster_object_give_dataframe(r)
  rm(r)
  rm(df_times_dates)
  rm(times)
  rm(dates)
  rm(paths_sub)
  
  #return
  return(df_r)
  
}

#
#
write_era5_dataframe_stars_raster_objects_from_Bin_data_on_disk <- function(path, df_data, period){
  
  #Subset df by periods.
  times = dataframe_column_give_unique_values(df_data, "time")
  ym = dates_give_year_months(times, TRUE)
  df_dates = data.frame(date = times, year_month=ym)
  print("v1")
  df_dates_period = dataframe_subset_by_column_values(df_dates, "year_month", period)
  #print(df_dates)
  df_dates_period = df_dates_period[,c("date")]
  print("v2")
  #Subset df ims data.
  df_data_mod = dataframe_subset_by_column_values(df_data, "time", df_dates_period)
  
  #
  print("v3")
  for(i in 1:length(df_dates_period)){
    print(paste("Working in date ", df_dates_period[i],sep=""))
    
    #Write df on disk.
    print("v4")
    df_i = dataframe_subset_by_column_values(df_data_mod, "time", df_dates_period[i])
    df_k = dataframe_subset_by_column_values(df_i, "id", c(38967))
    print(df_k)
    df_i_info = dataframe_give_info(df_i)
    print(df_i_info)
    path_i = paste(path,"/df_r_era5_",df_dates_period[i],".csv",sep="")
    print(path_i)
    write.csv(df_i, path_i, row.names = FALSE)
  }
  
  #
  rm(df_data_mod)
  rm(df_dates_period)
  rm(times)
  rm(ym)
  
}

#
write_era5_dataframes_stars_raster_objects_from_Bin_data_on_disk <- function(df_era5_from_bin_data, path_to_era5_variable_data, year_months_selected=NULL){
  
  #
  df_mod = df_era5_from_bin_data
  
  #Define paths.
  print("Starting procedure")
  path_postprocessed_data = paste(path_to_era5_variable_data,"postprocessed",sep="/")
  #
  times = dataframe_column_give_unique_values(df_mod, "time")
  year_months = dates_give_unique_year_months(times, TRUE)
  
  #print("c6")
  if(is.null(year_months_selected)){
    
  }else{
    year_months = intersect(year_months,year_months_selected)
  }
  
  #
  year = unique(year_months_give_year(year_months))[1]
  print(paste("Working on yeaer : ", year))
  
  #
  path_postprocessed_data_year = paste(path_postprocessed_data, year,sep="/")
  tryCatch({
    dir.create(path_postprocessed_data_year)
  },
  error = function(e){
    print("Folder already created")
  }
  )
  
  #Create dataframe per period.
  #print("c7")
  for(i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Path
    path_postprocessed_data_year_period = paste(path_postprocessed_data_year,year_months[i],sep="/")
    
    
    #Create folders in preprocessed folder.
    tryCatch({
      dir.create(path_postprocessed_data_year_period)
    },
    error = function(e){
      print("Folder already created")
    }
    )
    
    #Write IMS dataframes per period.
    print(path_postprocessed_data_year_period)
    write_era5_dataframe_stars_raster_objects_from_Bin_data_on_disk(path_postprocessed_data_year_period,df_mod, year_months[i])
    #print("c9")
  }
  
  #rm.
  rm(df)
  rm(df_1)
  print("Finishing writting files")
  
  
}

#
write_era5_dataframe_stars_raster_object_preprocessed_on_disk <- function(df, var , year, path_data){
  
  #Create folder for imputted data.
  print("Creating folders")
  path_variable =  paste(path_data,paste(var,"era5",sep="_"),sep = "/")
  tryCatch({
    dir.create(path_variable)
  },
  error = function(e){
    print("Folder already created")
  }
  )
  
  #
  path_variable_preprocessed =  paste(path_variable,"preprocessed",sep = "/")
  tryCatch({
    dir.create(path_variable_preprocessed)
  },
  error = function(e){
    print("Folder already created")
  }
  )
  
  #
  path_variable_preprocessed_year =  paste(path_variable_preprocessed,year,sep = "/")
  tryCatch({
    dir.create(path_variable_preprocessed)
  },
  error = function(e){
    print("Folder already created")
  }
  )
  
  #
  print("Writting files")
  file_name = paste(var, "_",year,".csv",sep="")
  paht_file = paste(path_variable_preprocessed_year, file_name)
  write.csv(df,paht_file=path, row.names=FALSE)
  
}

#
obtain_severi_dataframe_from_Bin_data <- function(path_rds_severi, path_grid_severi_points_RDS, path_grid_severi_polygons_RDS, path_grid_modis_lst_shp, year_data, r_temp ,agg_data=TRUE, func="mean2"){
  
  #
  r_templeate = r_temp
  r_templeate[[1]][] = NA
  
  #Obtain Bin data.
  #Process df with data.
  path_df = path_rds_severi
  print(paste("Reading Bin data : ", path_df, sep=""))
  df_Bin_data = as.data.frame(readRDS(path_df))
  
  #Obtain grids.
  grid_modis = st_read(path_grid_modis_lst_shp)
  grid_severi = readRDS(path_grid_severi_points_RDS)
  grid_severi = st_transform(grid_severi, st_crs(grid_modis))
  grid_severi_polygons = readRDS(path_grid_severi_polygons_RDS)
  grid_severi_polygons["id"] = NULL
  grid_severi_polygons = st_transform(grid_severi_polygons, st_crs(grid_modis))
  colnames(grid_severi_polygons)[which(names(grid_severi_polygons) == "gid")] <- "id"
  
  #Process grid of values for severi data in severi grid..
  x_col = st_coordinates(grid_severi)[,c("X")]
  y_col = st_coordinates(grid_severi)[,c("Y")]
  grid = st_drop_geometry(grid_severi)
  grid = as.data.frame(grid_severi)
  grid["x"] = x_col
  grid["y"] = y_col
  grid = grid[,c("gid","x","y")]
  
  #Merge info from grid and id column of df.
  print("Finding x-y coordinates for cell ids from grid layer")
  df = dataframe_left_join_dataframe_by_identifier_columns(df_Bin_data, grid, c("id"), c("gid"))
  cols = c("id","x", "y", "lst", "month", "day", "hour")
  df = df[,c(cols)]
  
  #Calculating date in df.
  df["year"] = year_data
  df <- df %>% mutate(date = make_date(year, month, day))
  df["year"] = NULL
  df["month"] = NULL
  df["day"] = NULL
  
  #Aggregate df in hours by a function.
  if(agg_data==TRUE){
    print("Aggregating hourly data in days")
    df_agg = dataframe_aggregate_by_columns_and_function(df, c("id", "date"), "lst", func)
    df_final = dataframe_left_join_dataframe_by_identifier_columns(df_agg, grid, c("id"), c("gid"))
    
  }else{
    df_final = df
  }
  
  #Extract var.
  var = "LST_mean2"
  colnames(df_final)[which(names(df_final) == "lst_mean2")] <- var
  
  #Extract ids and dates from df_final.
  ids = dataframe_column_give_unique_values(df_final, "id")
  dates = dataframe_column_give_unique_values(df_final, "date")
  dates = as.character(dates)
  
  #Create df_severi.
  df_severi <- data.frame(matrix(ncol = 5, nrow = 0))
  x <- c("id", "x", "y", "time", var)
  colnames(df_severi) <- x
  
  #
  print("Creating severi dataframe")
  for (i in dates){
    
    #
    i = as.Date(i)
    
    #
    print(paste("Working on date : ", i, sep=""))
    
    #
    df_i = dataframe_subset_by_column_values(df_final, "date", i)
    df_i_polygons = merge(x = grid_severi_polygons, y = df_i, by = "id", all.x = FALSE)
    df_i_polygons["id"] = NULL
    df_i_polygons["date"] = NULL
    df_i_polygons["x"] = NULL
    df_i_polygons["y"] = NULL
    
    #
    r_i_df_mod = st_rasterize(df_i_polygons, r_templeate)
    df_severi_i = stars_raster_object_give_dataframe(r_i_df_mod)
    df_severi_i["time"] = i
    
    #
    df_severi = rbind(df_severi,df_severi_i)
    
    #
    rm(df_severi_i)
    rm(df_i)
    rm(df_i_polygons)
  }
  
  #
  rm(df_final)
  
  #
  print("Finishing procedure")
  return(df_severi)
}

#
write_severi_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_ym <- function(df, path_severi_data_postprocessed_period){
  
  #Obtain dates in df.
  times = unique(df[["time"]])
  
  #Write for all periods.
  for (i in 1:length(times)){
    
    #Print process.
    print(paste("Working on date ",times[i],sep=""))
    
    #Subset df by period.
    print(times[i])
    df_i = dataframe_subset_by_column_values(df, "time", as.Date(times[i]))
    
    #For df_i write on dkis.
    paste("Writing df ",times[i]," on disk",sep="")
    print(names(df_i))
    print(head(df_i))
    path = paste(path_severi_data_postprocessed_period,"/df_r_severi_",times[i],".csv",sep="")
    print(path)
    write.csv(df_i,path, row.names = FALSE)
    
    #remove df.
    rm(df_i)
    
  }
  
}

#
write_severi_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk <- function(df_severi_data, path_data){
  
  #
  df_mod = df_severi_data
  
  
  #Adjust structure of dataframe.
  print("starting procedure")
  
  #Obtain all periods to extract data.
  times = unique(df_mod[["time"]])
  year_months = dates_give_unique_year_months(times) 
  year = unique(year_months_give_year(year_months))
  year = year[1]
  
  #
  path_severi_postprocessed = paste(path_data,"/","lst","_severi","/postprocessed", sep="")
  tryCatch({
    dir.create(path_severi_postprocessed)
  },
  error = function(e){
    
  }
  )
  
  #Path
  path_postprocessed_data_year = paste(path_severi_postprocessed, year,sep="/")
  
  #Create folders in preprocessed folder.
  tryCatch({
    dir.create(path_postprocessed_data_year)
  },
  error = function(e){
    print("Folder already created")
  }
  )
  
  #Write files for each period.
  for (i in 1:length(year_months)){
    #Print process.
    print(paste("Working in period ",year_months[i],sep=""))
    
    #Define path to postprocessed data.
    path_severi_data_postprocessed_period = paste(path_postprocessed_data_year,"/",year_months[i],sep="")
    
    #Create folders in preprocessed folder.
    tryCatch({
      dir.create(path_severi_data_postprocessed_period)
    },
    error = function(e){
      print("Folder already created")
    }
    )
    
    #Subset df in year_month.
    df_ym_i = dataframe_subset_by_column_year_month_values_from_column_date(df_mod, "time",year_months[i])
    
    #Write dfs per periods in year month df.
    print(names(df_ym_i))
    write_severi_dataframes_stars_raster_objects_from_Bin_data_dataframe_df_ym(df_ym_i, path_severi_data_postprocessed_period)
    
    #remove df.
    rm(df_ym_i)
    
  }
  
  #
  rm(df_mod)
}

#
write_severi_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk_along_years = function(paths_rds_severi, path_grid_severi_points_RDS, path_grid_severi_polygons_RDS, path_grid_modis_lst_shp, r_temp ,agg_data=TRUE, func="mean2", years, path_write_data){
  
  #
  for(i in years){
    
    #Obtain df with data.
    path_i = paths_subset_by_strings(paths_severi, c(i))
    df_i = obtain_severi_dataframe_from_Bin_data(path_i, path_grid_severi_points_RDS, path_grid_severi_polygons_RDS, path_grid_modis_lst_shp, i, r_temp, agg_data, func)
    
    #Write dataframes.
    write_severi_dataframes_stars_raster_objects_from_Bin_data_dataframe_on_disk(df_i, path_write_data)
    
    #
    rm(path_i)
    rm(df_i)
    
  }
}

#
write_modis_dataframes_stars_raster_objects_from_Bin_data_on_disk_along_years <- function(path_terra, path_aqua, path_centoids, years_a, r_temp, path_data){
  
  #Write RDS files/
  for(i in years_a){
    
    #Write RDS files/
    write_modis_RDS_preprocessed_dataframes_objects_on_disk(path_terra, path_aqua, p_centroids, c(toString(i)), r_temp)
    
    #Write modis dataframes in postprocessed folders.
    write_modis_dataframes_stars_raster_objects_from_Bin_data_on_disk(c(toString(i)), path_data, r_temp)
    
    
  }
  
}

#
#
write_ims_dataframes_stars_raster_objects_from_Bin_data_on_disk_along_years <- function(df, df_r_multiband_temp_elev, df_vector_layer_israel_stations, years, path_write, var, func){
  
  #
  for(i in years){
    
    #
    df_i = dataframe_date_column_calculate_dataframe_timeUnit_column(df, "period", "year", TRUE)
    df_i = dataframe_subset_by_column_values(df_i,"year", c(i))
    df_i["year"] = NULL
    
    #
    path_write_i = paste(path_write,toString(i),sep="/")
    write_ims_dataframes_stars_raster_object_months_on_disk(df_i, df_r_multiband_temp_elev, df_vector_layer_israel_stations, path_write_i, c(var), func)
    
    #
    rm(df_i)
    rm(path_write_i)
    
  }
  
}

#
#
write_era5_vars_from_Bin_data_on_disk <- function(path_bin_data, path_folder_vars, vars, years, israel_32636, r_lst_modis_temp){
  
  #
  for(i in vars){
    print(paste("working on var :",i,sep=""))  
    
    for(j in years){
      print(paste("working on year :",j,sep="")) 
      #Retriev data.
      print("v1")
      df_i_j = read_dataframe_era5_stars_raster_object_from_Bin_data(path,i,toString(j),israel_32636, r_lst_modis_temp)
      print("v2")
      
      #Create folder if it does not exist.
      path_folder_var = paste(path_folder_vars,paste(i,"_era5",sep=""),sep="/")
      print(paste("Trying to create folder  :",path_folder_var,sep=""))
      if(!file.exists(path_folder_var)){
        tryCatch({
          dir.create(path_folder_var)
        },
        error = function(e){
          
        }
        )
      }
      
      #
      path_folder_var_postprocessed = paste(path_folder_var, "postprocessed",sep="/")
      print(paste("Trying to create folder  :",path_folder_var_postprocessed,sep=""))
      if(!file.exists(path_folder_var_postprocessed)){
        tryCatch({
          dir.create(path_folder_var_postprocessed)
        },
        error = function(e){
          
        }
        )
      }
      
      #
      path_folder_var_preprocessed = paste(path_folder_var, "preprocessed",sep="/")
      print(paste("Trying to create folder  :",path_folder_var_preprocessed,sep=""))
      if(!file.exists(path_folder_var_preprocessed)){
        tryCatch({
          dir.create(path_folder_var_preprocessed)
        },
        error = function(e){
          
        }
        )
      }
      
      
      #Create other folder.
      path_folder_var_preprocessed_year = paste(path_folder_var, "preprocessed",j,sep="/")
      print(paste("Trying to create folder  :",path_folder_var_preprocessed_year,sep=""))
      if(!file.exists(path_folder_var_preprocessed_year)){
        tryCatch({
          dir.create(path_folder_var_preprocessed_year)
        },
        error = function(e){
          
        }
        )
      }
      
      #
      print("v3")
      var_name = paste(i,"_",j,".csv",sep="")
      file_path = paste(path_folder_var_preprocessed_year, var_name,sep="/")
      
      #Write file.
      print("v4")
      print(paste("Writing file on preprocessed folder :",file_path,sep=""))
      write.csv(df_i_j,file=file_path, row.names=FALSE)
      
      #Write Calculated dataframes.
      print("v5")
      print("Writing dataframes on postprocessed folder") 
      write_era5_dataframes_stars_raster_objects_from_Bin_data_on_disk(df_i_j, path_folder_var)
      
      #Remove object.
      rm(df_i_j)
      
    }
    
  }
  
}

#
#
write_spark_dataframes_features_to_k_neighbours_year_on_disk <-function(spark_df, variable_in_spark_df, dataset_in_folder ,k, year, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, starting_neighbour){
  
  #
  print("Reading dataframe df_knn")
  df_knn = read.csv(path_df_knn, header = TRUE, sep = ",")
  
  #Loop.
  print("Writting nearest neighbours features")
  for(i in (starting_neighbour+1):k){
    
    #Change df knn. 
    print(i)
    df_knn_mod = df_knn[,1:i]
    print("Converting df_knn to spark df")
    spark_df_knn_mod = spark_dataframe_from_dataframe(df_knn_mod, "df_knn_new")
    print("Starting writting of features")
    
    #Write features.
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_v5(spark_df_knn_mod, spark_df, c("time", "neighbor_id"), c("time", "id"), c(variable_in_spark_df), c("time", "id"), dimensions,"mean2", dataset_in_folder, path_data, path_data_k_nearest_neighbors, year_months = NULL, g=31, part_i =1, year)
    
  }
}

#
#
#write_spark_dataframes_features_to_k_neighbours_along_years_on_disk <- function(path_data_dataset_postprocessed, variable_in_spark_df, dataset_in_folder ,k, years, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors){
  
  #Obtain files.
#  paths_data_dataset_postprocessed = paste(path_data_dataset_postprocessed, folder_give_files(path_data_dataset_postprocessed),sep="/")
  
  #Working yearly.
#  for(i in years){
    
    #
#    print(paste("Working in year : ", i, sep=""))
    
    #
#    path_i = paths_subset_by_strings(paths_data_dataset_postprocessed, i)
#    path_i = paste(path_i,"/*/*",sep="")
    
    #
#    df_i = read.df(path_i, "csv", header="true")
#    df_i = spark_dataframe_guess_correct_schema(df_i)
    
    #Writting features.
#    write_spark_dataframes_features_to_k_neighbours_year_on_disk(df_i, variable_in_spark_df, dataset_in_folder ,k, i, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors)
    
    #
#    rm(df_i)
#  }
  
#}

#
write_spark_dataframes_features_to_k_neighbours_along_years_on_disk <- function(path_data_dataset_postprocessed, variable_in_spark_df, dataset_in_folder ,k, years, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour){
  
  #Obtain files.
  paths_data_dataset_postprocessed = paste(path_data_dataset_postprocessed, folder_give_files(path_data_dataset_postprocessed),sep="/")
  
  #Working yearly.
  for(i in years){
    
    #
    print(paste("Working in year : ", i, sep=""))
    
    #
    path_i = paths_subset_by_strings(paths_data_dataset_postprocessed, i)
    path_i = paste(path_i,"/*/*",sep="")
    
    #
    if(grepl("ims", path_data_dataset_postprocessed, fixed = TRUE)==TRUE){
      
      #
      path_i = paths_subset_by_strings(path_i, c(variable_in_spark_df))
      
      #
    }else{
      path_i = path_i
      
    }
    print(path_i)
    
    df_i = read.df(path_i, "csv", header="true")
    df_i = spark_dataframe_guess_correct_schema(df_i)
    
    #Writting features.
    print(names(df_i))
    write_spark_dataframes_features_to_k_neighbours_year_on_disk(df_i, variable_in_spark_df, dataset_in_folder ,k, i, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour)
    
    #
    rm(df_i)
  }
  
}

#
#EXAMPLE LIST PARAMS.
#l_path_data_dataset_postprocessed_1 = c(path_post_ims, path_post_ims, path_post_ims, path_post_lst,path_post_lst,path_post_lst)
#l_dataset_in_f_1 = c("ims", "ims", "ims", "lst_modis_aqua","lst_modis_aqua","lst_modis_aqua")
#l_var_1 = c("TD_min2", "TD_max2", "TD_mean2", "LST_Night_1km_aqua", "LST_Day_1km_aqua", "LST_mean2")
#l_dim_1 = c("x_y","x_y","x_y","x_y","x_y","x_y")
#l_path_data_k_nearest_neighbors_1 = c(knn_stations_xy,knn_stations_xy,knn_stations_xy, knn_total_xy,knn_total_xy,knn_total_xy)

#
#l_path_data_dataset_postprocessed_2 = c(path_post_ims, path_post_ims, path_post_ims, path_post_lst,path_post_lst,path_post_lst)
#l_dataset_in_f_2 = c("ims", "ims", "ims", "lst_modis_aqua","lst_modis_aqua","lst_modis_aqua")
#l_var_2 = c("TD_min2", "TD_max2", "TD_mean2", "LST_Night_1km_aqua", "LST_Day_1km_aqua", "LST_mean2")
#l_dim_2 = c("elevation","elevation","elevation","elevation","elevation","elevation")
#l_path_data_k_nearest_neighbors_2 = c(knn_stations_elev,knn_stations_elev,knn_stations_elev, knn_total_elev,knn_total_elev,knn_total_elev)

#
#l_path_data_dataset_postprocessed = c(l_path_data_dataset_postprocessed_1,l_path_data_dataset_postprocessed_2)
#l_dataset_in_f = c(l_dataset_in_f_1,l_dataset_in_f_2)
#l_var = c(l_var_1,l_var_2)
#l_dim = c(l_dim_1,l_dim_2)
#l_path_data_k_nearest_neighbors = c(l_path_data_k_nearest_neighbors_1,l_path_data_k_nearest_neighbors_2)

#
#myBeautyList = list(l_path_data_dataset_postprocessed, l_dataset_in_f, l_var, l_dim, l_path_data_k_nearest_neighbors)
#
write_spark_dataframes_features_to_k_neighbours_along_years_and_listDatasetParams_on_disk <- function(listParams, years, path_data, path_data_k_nearest_neighbors){
  
  #Working yearly.
  for(i in years){
    #
    print(paste("Working in year : ", i, sep=""))
    
    #Read list.
    for(j in 1:length(listParams[[1]])){
      
      #
      path_data_dataset_postprocessed = listParams[[1]][j]
      path_data = path_data
      path_data_k_nearest_neighbors = path_data_k_nearest_neighbors
      path_df_knn= listParams[[5]][j]
      dataset_in_f = listParams[[2]][j]
      var = listParams[[3]][j]
      dim = listParams[[4]][j]
      k = listParams[[6]][j]
      st_k = listParams[[7]][j]
      
      #
      print(path_data_dataset_postprocessed)
      print(path_data)
      print(path_data_k_nearest_neighbors)
      print(path_df_knn)
      print(dataset_in_f)
      print(var)
      print(dim)
      
      #
      write_spark_dataframes_features_to_k_neighbours_along_years_on_disk(path_data_dataset_postprocessed, var, dataset_in_f, k, c(i), dim, path_df_knn, path_data, path_data_k_nearest_neighbors, st_k)
      
    }
  }
}


#Possibility for revision of this method. (see the one commented).
#
#sparklyr_tune_n_neighbours_in_cv_model <- function(sparkly_df, x_init, y, ml_cross_validator_model, paths_nearest_neigbours_variables, with_subfolders=FALSE, path_saved_results, first_time=FALSE){
  
  #
#  sparkly_df_mod = sparkly_df
#  sparkly_df_mod = sparkly_dataframe_subset_by_column_nan_values(sparkly_df_mod, y, FALSE)
  
  #
#  y_var = y
#  x_vars = x_init
  
  #
#  partitions = sparkly_df_mod %>% sdf_random_split(training = 0.8, test = 0.2, seed=1111)
#  df_train = partitions$training
#  df_test = partitions$test
  
#  if(first_time==TRUE){
    
    #
#    columns= c("trained_vars","results_train","results_test")
#    myData = data.frame(matrix(nrow = 0, ncol = length(columns)))
#    colnames(myData) = columns
#    head(myData)
#    p = path_saved_results
#    write_csv(myData,p)
    
    #Train without variable.
#    print(paste("training model with variable : ", "No nn variables"),sep="")
#    x_vars_i = x_vars
#    print("Predictors : ")
#    print(x_vars_i)
#    print(paste("Target : ", y_var), sep="")
    #
#    tn = Sys.time()
#    cv_model <- ml_fit(ml_cross_validator_model, ft_r_formula(df_train, eval(parse(text = ml_create_string_formula(x_vars_i ,y_var)))))
#    te = tn - Sys.time()
#    print(paste("Training time was : ", te),sep="")
    
    #Results.
#    print("Calculating preds on train set")
#    preds_train <- ml_transform(
#      cv_model,
#      ft_r_formula(df_train, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
#    )
    
#    print("Calculating preds on test set")
#    preds_test <- ml_transform(
#      cv_model,
#      ft_r_formula(df_test, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
#    )
    
    #
#    print("Calculating rmse on train set")
#    rmse_cv_model_train = ml_regression_evaluator(preds_train, label_col = y_var)
    
#    print("Calculating rmse on test set")
#    rmse_cv_model_test = ml_regression_evaluator(preds_test, label_col = y_var)
    
#    trained_vars = c("No nn variables")
#    results_train = c(rmse_cv_model_train)
#    results_test = c(rmse_cv_model_test)
    
    #
#    new_df = data.frame(trained_vars=trained_vars,results_train=results_train,results_test=results_test)
#    df_ant = read_csv(path_saved_results)
#    df_mod = rbind(df_ant,new_df)
#    write_csv(df_mod,path_saved_results)
    
#  }
  
  #Iteration.
#  for(i in paths_nearest_neigbours_variables){
    #
#    if(with_subfolders==TRUE){
#      path_i = paste(i,"/*/*",sep="")
#      print(path_i)
#    }else{
#      path_i = i
#      print(path_i)  
#    }
    
    #
#    sparkly_neighbour_i = sparklyr::spark_read_parquet(sc, name="df_neighbour_i", path=path_i, memory = FALSE) 
    
    #
#    df_train_i = left_join(df_train, sparkly_neighbour_i, by=c('time'='time', 'id'='id'))
#    df_test_i = left_join(df_test, sparkly_neighbour_i, by=c('time'='time', 'id'='id'))
#    print(names(df_train_i))
#    print(names(df_test_i))
    
#    if(with_subfolders==TRUE){
#      df_train_i = sparkly_dataframe_subset_by_column_nan_values(df_train_i, y_var, FALSE)
#      df_test_i = sparkly_dataframe_subset_by_column_nan_values(df_test_i, y_var, FALSE)
#    }
#    print("b3")
    
#    variable_i = names(sparkly_neighbour_i)
#    variable_i = variable_i[!variable_i == 'time']
#    variable_i = variable_i[!variable_i == 'id']
    
    #
#    print(paste("training model with variable : ", variable_i),sep="")
#    x_vars_i = c(x_vars, variable_i)
#    print("Predictors : ")
#    print(x_vars_i)
#    print(paste("Target : ", y_var), sep="")
#    print("b4")
    #
    #df_train_i_info = sparkly_dataframe_give_info(df_train_i)
    #print(df_train_i_info)
    
    #df_test_i_info = sparkly_dataframe_give_info(df_test_i)
    #print(df_test_i_info)
#    print("b5")
    
    #
#    tn = Sys.time()
#    cv_model <- ml_fit(ml_cross_validator_model, ft_r_formula(df_train_i, eval(parse(text = ml_create_string_formula(x_vars_i ,y_var)))))
#    te = tn - Sys.time()
#    print(paste("Training time was : ", te),sep="")
    
#    print("b6")
    
    #Results.
#    print("Calculating preds on train set")
#    preds_train <- ml_transform(
#      cv_model,
#      ft_r_formula(df_train_i, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
#    )
    
#    print("Calculating preds on test set")
#    preds_test <- ml_transform(
#      cv_model,
#      ft_r_formula(df_test_i, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
#    )
    
    #
#    print("Calculating rmse on train set")
#    rmse_cv_model_train = ml_regression_evaluator(preds_train, label_col = y_var)
    
#    print("Calculating rmse on test set")
#    rmse_cv_model_test = ml_regression_evaluator(preds_test, label_col = y_var)
    
#    trained_vars = c(variable_i)
#    results_train = c(rmse_cv_model_train)
#    results_test = c(rmse_cv_model_test)
    
    #
#    new_df = data.frame(trained_vars=trained_vars,results_train=results_train,results_test=results_test)
#    print(head(new_df))
#    df_ant = read_csv(path_saved_results)
#    print(head(df_ant))
#    df_mod = rbind(df_ant,new_df)
#    print(head(df_mod))
#    write_csv(df_mod,path_saved_results)
    
#  }
  
  #
#  print("Finishing procedure")
  
  #
#  dk = read_csv(path_saved_results)
  
  #
#  return(dk)
  
#}
sparklyr_tune_n_neighbours_in_cv_model <- function(sparkly_df, x_init, y, ml_cross_validator_model, paths_nearest_neigbours_variables, with_subfolders=FALSE, path_saved_results, first_time=FALSE){
  
  #
  print("v1")
  sparkly_df_mod = sparkly_df
  print("v2")
  sparkly_df_mod = sparkly_dataframe_subset_by_column_nan_values(sparkly_df_mod, y, FALSE)
  
  #
  print("v3")
  y_var = y
  x_vars = x_init
  
  #
  print("v4")
  partitions = sparkly_df_mod %>% sdf_random_split(training = 0.8, test = 0.2, seed=1111)
  df_train = partitions$training
  df_test = partitions$test
  
  print("v5")
  if(first_time==TRUE){
    
    #
    print("l1")
    columns= c("trained_vars","results_train","results_test")
    myData = data.frame(matrix(nrow = 0, ncol = length(columns)))
    colnames(myData) = columns
    head(myData)
    p = path_saved_results
    write_csv(myData,p)
    
    #Train without variable.
    print("l2")
    print(paste("training model with variable : ", "No nn variables"),sep="")
    x_vars_i = x_vars
    print("Predictors : ")
    print(x_vars_i)
    print(paste("Target : ", y_var), sep="")
    #
    tn = Sys.time()
    cv_model <- ml_fit(ml_cross_validator_model, ft_r_formula(df_train, eval(parse(text = ml_create_string_formula(x_vars_i ,y_var)))))
    te = tn - Sys.time()
    print(paste("Training time was : ", te),sep="")
    
    #Results.
    print("Calculating preds on train set")
    preds_train <- ml_transform(
      cv_model,
      ft_r_formula(df_train, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
    )
    
    print("Calculating preds on test set")
    preds_test <- ml_transform(
      cv_model,
      ft_r_formula(df_test, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
    )
    
    #
    print("l3")
    print("Calculating rmse on train set")
    rmse_cv_model_train = ml_regression_evaluator(preds_train, label_col = y_var)
    
    print("Calculating rmse on test set")
    rmse_cv_model_test = ml_regression_evaluator(preds_test, label_col = y_var)
    
    trained_vars = c("No nn variables")
    results_train = c(rmse_cv_model_train)
    results_test = c(rmse_cv_model_test)
    
    #
    new_df = data.frame(trained_vars=trained_vars,results_train=results_train,results_test=results_test)
    df_ant = read_csv(path_saved_results)
    df_mod = rbind(df_ant,new_df)
    write_csv(df_mod,path_saved_results)
    
    print("l4")
    
  }
  
  print("v5")
  
  #Iteration.
  for(i in paths_nearest_neigbours_variables){
    #
    if(with_subfolders==TRUE){
      path_i = paste(i,"/*/*",sep="")
      print(path_i)
    }
    else{
      path_i = i
      print(path_i)  
    }
    
    #
    print("k1")
    sparkly_neighbour_i = sparklyr::spark_read_parquet(sc, name="df_neighbour_i", path=path_i, memory = FALSE) 
    
    #
    df_train_i = left_join(df_train, sparkly_neighbour_i, by=c('time'='time', 'id'='id'))
    df_test_i = left_join(df_test, sparkly_neighbour_i, by=c('time'='time', 'id'='id'))
    print(names(df_train_i))
    print(names(df_test_i))
    print("k2")
    
    if(with_subfolders==TRUE){
      df_train_i = sparkly_dataframe_subset_by_column_nan_values(df_train_i, y_var, FALSE)
      df_test_i = sparkly_dataframe_subset_by_column_nan_values(df_test_i, y_var, FALSE)
    }
    print("k3")
    
    variable_i = names(sparkly_neighbour_i)
    variable_i = variable_i[!variable_i == 'time']
    variable_i = variable_i[!variable_i == 'id']
    
    #
    print("k4")
    print(paste("training model with variable : ", variable_i),sep="")
    x_vars_i = c(x_vars, variable_i)
    print("Predictors : ")
    print(x_vars_i)
    print(paste("Target : ", y_var), sep="")
    print("b4")
    #
    #df_train_i_info = sparkly_dataframe_give_info(df_train_i)
    #print(df_train_i_info)
    
    #df_test_i_info = sparkly_dataframe_give_info(df_test_i)
    #print(df_test_i_info)
    print("k5")
    
    #
    tn = Sys.time()
    cv_model <- ml_fit(ml_cross_validator_model, ft_r_formula(df_train_i, eval(parse(text = ml_create_string_formula(x_vars_i ,y_var)))))
    te = tn - Sys.time()
    print(paste("Training time was : ", te),sep="")
    
    print("k6")
    
    #Results.
    print("Calculating preds on train set")
    preds_train <- ml_transform(
      cv_model,
      ft_r_formula(df_train_i, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
    )
    
    print("Calculating preds on test set")
    preds_test <- ml_transform(
      cv_model,
      ft_r_formula(df_test_i, eval(parse(text = ml_create_string_formula(x_vars_i, y_var))))
    )
    print("k7")
    #
    print("Calculating rmse on train set")
    rmse_cv_model_train = ml_regression_evaluator(preds_train, label_col = y_var)
    
    print("Calculating rmse on test set")
    rmse_cv_model_test = ml_regression_evaluator(preds_test, label_col = y_var)
    
    trained_vars = c(variable_i)
    results_train = c(rmse_cv_model_train)
    results_test = c(rmse_cv_model_test)
    
    #
    print("k8")
    new_df = data.frame(trained_vars=trained_vars,results_train=results_train,results_test=results_test)
    print(head(new_df))
    df_ant = read_csv(path_saved_results)
    print(head(df_ant))
    df_mod = rbind(df_ant,new_df)
    print(head(df_mod))
    write_csv(df_mod,path_saved_results)
    print("k9")
    
  }
  
  #
  print("Finishing procedure")
  
  #
  dk = read_csv(path_saved_results)
  
  #
  return(dk)
  
}

#
#TD_min_x_y_paths = paths_neighbours_variables_x_y
#TD_max_elev_paths = paths_neighbours_variables_elevation
#TD_max_x_y_paths = paths_neighbours_variables_x_y
#path_results_TD_min_xy = "/media/qnap/Projects/P071.Juan_David.IL.TA/Data/data/k_nearest_neighbors/results/TD_min2_results_nearest_neighbours_x_y_tuning_2022.csv"
#path_results_TD_max_elev = "/media/qnap/Projects/P071.Juan_David.IL.TA/Data/data/k_nearest_neighbors/results/TD_max2_results_nearest_neighbours_elevation_tuning_2022.csv"
#path_results_TD_max_xy = "/media/qnap/Projects/P071.Juan_David.IL.TA/Data/data/k_nearest_neighbors/results/TD_max2_results_nearest_neighbours_x_y_tuning_2022.csv"
#vars = c("TD_min2","TD_max2","TD_max2")
#paths_save = c(path_results_TD_min_xy,path_results_TD_max_elev,path_results_TD_max_xy)
#paths_features = list(TD_min_x_y_paths,TD_max_elev_paths,TD_max_x_y_paths)
#list_params = list(vars,paths_save,paths_features)
sparklyr_tune_n_neighbours_in_cv_model_along_variables <- function(sparkly_df, x, cv_lm, listParams, with_subfolders=FALSE, first_time=TRUE){
  
  
  #
  vars = listParams[[1]]
  
  #
  paths_saving = listParams[[2]]
  
  #
  list_of_paths = listParams[[3]]
  
  #
  for(i in 1:length(vars)){
    
    #
    results_i = sparklyr_tune_n_neighbours_in_cv_model(sparkly_df, x, vars[i], cv_lm, list_of_paths[[i]], with_subfolders=FALSE, paths_saving[i], first_time=TRUE)
    
  }
  
  
}

#
return_selected_features_paths_nearest_neighbours <- function(path_folder_features, var ,list_params){
  
  #
  paths_selected_variables = folder_give_files(path_folder_features)
  
  #
  all_paths = c()
  for(i in 1:length(list_params[[1]])){
    
    #
    paths_selected_variables_i = paths_subset_by_strings(paths_selected_variables, c(var, "corrected"))
    paths_selected_variables_i = paths_subset_by_strings(paths_selected_variables_i, c(list_params[[1]][i]))
    
    #
    vars_i = c()
    for(j in list_params[[2]][i][[1]]){
      var_j = paths_subset_by_strings(paths_selected_variables_i,c(paste("neighbors_",toString(j),"_",sep="")))
      vars_i = c(vars_i,var_j)
    }
    
    #
    paths_i = paste(path_folder_features,vars_i, sep="/")
    all_paths = c(all_paths, paths_i)
  }
  
  #
  return(all_paths)
  
}

#
sparkly_dataframe_add_selected_features_nearest_neighbours <- function(sc, df, paths){
  
  #
  df_mod = df
  df_mod <- df_mod %>% mutate(time = as.Date(time))
  
  
  #
  for(i in 1:length(paths)){
    
    #
    names_i = paste("f_",i,sep="")
    feature_i = sparklyr::spark_read_parquet(sc, name=names_i, path=paths[i], memory = FALSE)
    
    #
    print("v3")
    df_mod = left_join(df_mod, feature_i, by=c('time'='time', 'id'='id'))
    print("v4")
    
  }
  
  #
  return(df_mod)
}

#
dataframe_calculate_celsius_temperature_column_from_kelvin_temperature_column <- function(df, df_kelvin_col){
  
  #Obtain df.
  df_mod = df
  
  #Caculate kelvin temperature column.
  name = paste(df_kelvin_col,"celsius", sep="_")
  df_mod[,c(name)] = df_mod[,c(df_kelvin_col)]- 273.15
  
  #Return df.
  return(df_mod)
  
}