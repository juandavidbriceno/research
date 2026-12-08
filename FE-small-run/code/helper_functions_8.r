#Define a function that reprpjects a raster to an specified crs.
stars_raster_object_reproject <- function(r, r_temp = NULL, new_crs){
  #reproject raster to new crs.
  if(is.null(r_temp)){
    r = st_warp(r, crs = new_crs)
  }
  else{
    r = st_warp(r, r_temp, crs = new_crs)
  }
  return(r)
}

#Defines a function that reprojects a list of rasters.
#If template is passed by argument, it should have the same crs than the one passed by parameter.
list_stars_raster_objects_reproject <- function(ls_r, r_temp = NULL, new_crs){
  
  #create list of rasters.
  if(is.null(r_temp)){
    list_of_rasters <- foreach(i = 1:length(ls_r)) %dopar%{
      stars_raster_object_reproject(ls_r[[i]],new_crs = new_crs)
    }
  }else{
    list_of_rasters <- foreach(i = 1:length(ls_r)) %dopar%{
      stars_raster_object_reproject(ls_r[[i]], r_temp, new_crs = new_crs)
    }
  }
  
  #Return desired output.
  return(list_of_rasters)
}

#Defines a function that calculates utc time from solar time.
get_utc_time_from_solar_time <- function(locST_view_time,lon,date)
{
  #Calculate desired time.
  if(is.na(locST_view_time)){
    new_time_1 = NA 
  }else{
    new_time_1 = LocST_UTC(LocST=locST_view_time, lon=lon, utc=date)
    new_time_1 = new_time_1[[4]][1]
    new_time_1 = as.character(new_time_1)
  }
  
  return(new_time_1)
}

#Defines a function that for a dataframe representing a EPGS 4326 raster, creates overpass times columns.
dataframe_EPGS_4326_calculate_utc_overpass_time <- function(df, solar_view_time_col){
  
  #Obtain df.
  df_r_mod = df
  
  #Obtain utc overpass times from solar time columns. 
  if(solar_view_time_col %in% names(df_r_mod)){
    new_col_name = paste(solar_view_time_col,"_utc",sep = "")
    df_r_mod[,c(new_col_name)] = mapply(get_utc_time_from_solar_time, locST_view_time=df_r_mod[,c(solar_view_time_col)],lon=df_r_mod$x,date = df_r_mod$time)
    df_r_mod[,c(new_col_name)] = as.POSIXct(df_r_mod[,c(new_col_name)],tz="UTC")
  }
  
  #Return desired value.
  return(df_r_mod)
}

#Define a functon that for a list of rasters, return the names of each of them.
list_stars_raster_objects_give_variables <- function(ls_r){
  
  #Obtain names.
  list_of_variables <- foreach(i = 1:length(ls_r)) %dopar%{
    list_of_variables = names(ls_r[[i]])
  }
  
  #Return names.
  return(unlist(list_of_variables))
}

#Defines a function that gives for a dataframe, its template.
dataframe_give_dataframe_template <- function(df){
  
  #Give geospatial column identifiers for a raster.
  df_mod = df[,c("id","x","y")]
  
  #Remove duplicates.
  col_name = "id"
  symb_col_name = sym(col_name) 
  df_mod = distinct(df_mod, eval(symb_col_name), .keep_all = TRUE)
  df_mod = df_mod[,c("id","x","y")]
  
  #Return desired dataframe.
  return(df_mod)
}

#Defines a function that gives from a dataframe representing a raster, its geospatial column identifiers.
stars_raster_object_give_dataframe_template <- function(r){
  
  #Obtain spatial raster.
  r = stars_raster_object_give_stars_raster_template(r)
  
  #Obtain dataframe template.
  df = stars_raster_object_give_dataframe(r)
  
  #Obtain template.
  df_mod = dataframe_give_dataframe_template(df)
  
  #Return desired dataframe.
  return(df_mod)
}

#Defines a function that from a list of stars rasters, calculate utc_overpass time raster if possible.
list_stars_raster_objects_calculate_utc_overpass_time_raster <- function(ls_r,i_d){
  
  #Subset list by index.
  ls_d = ls_r[][i_d]
  
  #Get template.
  ls_d_template = stars_raster_object_give_stars_raster_template(ls_d[[1]])
  #Obtain initial raster characteristics and reproject raster to EPGS:4326.
  sinu = st_crs(ls_d_template)
  ls_d_4326 = list_stars_raster_objects_reproject(ls_d, new_crs= 4326)
  
  #Obtain characteristics of raster in 4326.
  dx = st_dimensions(ls_d_4326[[1]])$x$delta
  dy = st_dimensions(ls_d_4326[[1]])$y$delta
  crs = st_crs(ls_d_4326[[1]])
  
  #Obtain df of 4326 raster.
  df_ls_d_4326 = list_stars_raster_objects_give_dataframe(ls_d_4326)
 
  #Calculate utc column.
  ls_d_name = names(ls_d[[1]])
 
  df_ls_d_4326 = dataframe_EPGS_4326_calculate_utc_overpass_time(df_ls_d_4326,ls_d_name)
  #print("vava_2_3")
  #Obtain list of rasters from df.
  new_ls_d_4326 = list_stars_raster_objects_from_dataframe(df_ls_d_4326,crs,dx,dy)
  #print("vava_2_4")
 
  #Reproject list of rasters.
  new_ls_d = list_stars_raster_objects_reproject(new_ls_d_4326, ls_d_template, new_crs= sinu)
  
  return(new_ls_d)
}

#Defines a function that from a list of stars rasters, calculate utc_overpass time rasters if possible.
list_stars_raster_objects_calculate_utc_overpass_time_rasters <- function(ls_r){
  
  vars = list_stars_raster_objects_give_variables(ls_r)
  a = which(vars == "Day_view_time")
  b = which(vars == "Night_view_time")
  d = c(a,b)
  
  if(is_empty(d)){
    
  }else{
    l <- foreach(i = 1:length(d)) %dopar%{
      l_i = list_stars_raster_objects_calculate_utc_overpass_time_raster(ls_r,d[i])
    }
    
  }
  
  #Working with lists.
  ls_1 = l[[1]][[2]]
  ls_2 = l[[2]][[2]]
  ls = list(ls_1,ls_2)
  
  #Append to original.
  ls_r_mod = c(ls_r,ls)
  
  #Return list of rasters.
  return(ls_r_mod)
}

#Defines a function that creates a list of rasters following data coming from terra and aqua satellites
modis_data_create_list_stars_rasters_aqua_and_terra <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries,dates, variables, calculate_utc_overpass_times=TRUE){
  
  #Identifying satellite's data order.
  name_ls_r1 = name_r1
  name_ls_r2 = name_r2
  
  #Obtain firs satellite data.
  #print("v1")
  #print(files_from_selected_dates_r1)
  #print("&")
  #print(path_r1)
  #print("&")
  #print(dates)
  #print("&")
  #print(variables)
  ls_r_multiband_r1 = modis_data_create_list_stars_rasters_imp(files_from_selected_dates_r1 ,path_r1, israel_boundaries, dates, variables)
  print("Finish R1")
  
  #Obtain second satellite data.
  #print("v2")
  ls_r_multiband_r2 = modis_data_create_list_stars_rasters_imp(files_from_selected_dates_r2 ,path_r2, israel_boundaries, dates, variables)
  print("Finish R2")
  
  #Obtain first satellite data template.
  r_multiband_r1_template = stars_raster_object_give_stars_raster_template(ls_r_multiband_r1[[1]])
  #Gurantee modis rasters have the same templates.
  ls_r_multiband_r2 = list_stars_raster_objects_reproject(ls_r_multiband_r2, r_multiband_r1_template, st_crs(r_multiband_r1_template))
  #print("v3")
  
  #Calculate overpass times.
  #Obtain utc overpass times from modis rasters.
  if(calculate_utc_overpass_times==TRUE){
    ls_r_multiband_r1 = list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r1)
    ls_r_multiband_r2 = list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r2)
    print("Finish utc overpass time calculation")
  }
  #print("v5")
  
  #Combine list of rasters.
  ls_r_multiband = c(ls_r_multiband_r1, ls_r_multiband_r2)
  new_names_1 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r1),name_ls_r1, sep = "_")
  new_names_2 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r2),name_ls_r2, sep = "_")
  new_names = c(new_names_1, new_names_2)
  
  #Rename the list of rasters.
  for(i in 1:length(ls_r_multiband)){
    names(ls_r_multiband[[i]]) = new_names[i]
  }
  print("Finish renaming rasters on list")
  
  #Return list of rasters.
  return(ls_r_multiband)
}

#
modis_data_create_list_stars_rasters_aqua_and_terra_v2 <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries,dates, variables, calculate_utc_overpass_times=TRUE){
  
  #Identifying satellite's data order.
  name_ls_r1 = name_r1
  name_ls_r2 = name_r2
  
  #Obtain firs satellite data.
  #print("v1")
  #print(files_from_selected_dates_r1)
  #print("&")
  #print(path_r1)
  #print("&")
  #print(dates)
  #print("&")
  #print(variables)
  ls_r_multiband_r1 = modis_data_create_list_stars_rasters_v2_imp(files_from_selected_dates_r1 ,path_r1, israel_boundaries, dates, variables)
  print("Finish R1")
  
  #Obtain second satellite data.
  #print("v2")
  ls_r_multiband_r2 = modis_data_create_list_stars_rasters_v2_imp(files_from_selected_dates_r2 ,path_r2, israel_boundaries, dates, variables)
  print("Finish R2")
  
  #Obtain first satellite data template.
  r_multiband_r1_template = stars_raster_object_give_stars_raster_template(ls_r_multiband_r1[[1]])
  #Gurantee modis rasters have the same templates.
  ls_r_multiband_r2 = list_stars_raster_objects_reproject(ls_r_multiband_r2, r_multiband_r1_template, st_crs(r_multiband_r1_template))
  #print("v3")
  
  #Calculate overpass times.
  #Obtain utc overpass times from modis rasters.
  if(calculate_utc_overpass_times==TRUE){
    ls_r_multiband_r1 = list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r1)
    ls_r_multiband_r2 = list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r2)
    print("Finish utc overpass time calculation")
  }
  #print("v5")
  
  #Combine list of rasters.
  ls_r_multiband = c(ls_r_multiband_r1, ls_r_multiband_r2)
  new_names_1 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r1),name_ls_r1, sep = "_")
  new_names_2 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r2),name_ls_r2, sep = "_")
  new_names = c(new_names_1, new_names_2)
  
  #Rename the list of rasters.
  for(i in 1:length(ls_r_multiband)){
    names(ls_r_multiband[[i]]) = new_names[i]
  }
  print("Finish renaming rasters on list")
  
  #Return list of rasters.
  return(ls_r_multiband)
}


#Defines a function that creates a list of rasters following data coming from terra and aqua satellites
#modis_data_create_list_stars_rasters_aqua_and_terra_imp <- function(name_r1, name_r2, files_from_selected_dates_r1, files_from_selected_dates_r2, path_r1, path_r2, israel_boundaries,dates, variables, cluster){
  
#  #Identifying satellite's data order.
#  name_ls_r1 = name_r1
#  name_ls_r2 = name_r2
  
#  #Obtain rasters.
#  ExpressionVect <- c(substitute(modis_data_create_list_stars_rasters_imp(files_from_selected_dates_r1,path_r1, israel_boundaries, dates, variables)),substitute(modis_data_create_list_stars_rasters_imp(files_from_selected_dates_r2,path_r2, israel_boundaries, dates, variables)))
#  results <- foreach(i = 1:length(ExpressionVect))%dopar%{
#    eval(ExpressionVect[[i]])
#  }
  
#  #Obtain list of rasters
#  l = unlist(results, recursive=FALSE)
#  ls_r_multiband_r1 = l[1:(length(l)/2)]
#  ls_r_multiband_r2 = l[((length(l)/2)+1):length(l)]
  
#  #Calculate overpass times.
# #Obtain utc overpass times from modis rasters.
#  clusterExport(cl=cluster, varlist = c("ls_r_multiband_r1","ls_r_multiband_r2"), envir=environment())
#  ExpressionVect <- c(substitute(list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r1)),substitute(list_stars_raster_objects_calculate_utc_overpass_time_rasters(ls_r_multiband_r2)))
#  results <- foreach(i = 1:length(ExpressionVect))%dopar%{
#    eval(ExpressionVect[[i]])
#  }
#  l = unlist(results, recursive=FALSE)
#  ls_r_multiband_r1 = l[1:(length(l)/2)]
#  ls_r_multiband_r2 = l[((length(l)/2)+1):length(l)]
  
#  #Combine list of rasters.
#  new_names_1 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r1),name_ls_r1, sep = "_")
# new_names_2 = paste(list_stars_raster_objects_give_variables(ls_r_multiband_r2),name_ls_r2, sep = "_")
# new_names = c(new_names_1, new_names_2)
  
#  #Rename the list of rasters.
#  for(i in 1:length(l)){
#    names(l[[i]]) = new_names[i]
#  }
#  print("Finish renaming rasters on list")
  
#  #Return list of rasters.
#  return(l)
#}

#Defines a function that for a dataframe having a POSIXct column, calculate its date as a new column.
dataframe_calculate_date_column_from_POSIXct_time_column <- function(df, df_POSIXct_time_col){
  #Obtain df.
  df_mod = df
  
  #Calculate date column.
  col = as.character(df_mod[,c(df_POSIXct_time_col)])
  date_column = as.Date(col)
  
  #Add new column.
  df_mod[paste(df_POSIXct_time_col,"new",sep="_")] = date_column
  
  #Return df.
  return(df_mod)
}

#Defines a function that allows to aggregate data via a set of columns, and with an specified column.
dataframe_aggregate_by_columns_and_function <- function(df, cols_agg, col_y, fun_name){
  #Obtain dataframe.
  df_mod = df
  
  #Guarantee class aggregate columns.
  for (i in 1:length(cols_agg)){
    df_mod[,c(cols_agg[i])] = as.character(df_mod[,c(cols_agg[i])])
  }
  
  #Guarantee class in y variable.
  df_mod[,c(col_y)] = as.double(df_mod[,c(col_y)])
  
  #Convert to data.table.
  dft_mod = copy(df_mod)
  dft_mod = setDT(dft_mod)
  
  #Obtain function.
  func = sym(fun_name) 
  func = eval(func)
  
  #Aggregate.
  dft_mod = dft_mod[, lapply(.SD, func),.SDcols= c(col_y), by = cols_agg]
  
  #Convert data.table to dataframe.
  class(dft_mod) <- class(as.data.frame(dft_mod))
  
  #Reclass modified dataframe.
  for (i in 1:length(cols_agg)){
    dft_mod[,c(cols_agg[i])] = dataframe_column_type_change_from_dataframe_column_type(dft_mod[,c(cols_agg[i])],df[,c(cols_agg[i])])
  }
  
  #Rename result column..
  names(dft_mod)[names(dft_mod) == col_y] <- paste(col_y,fun_name, sep="_")

  #return df.
  return(dft_mod)
}

#Defines a function that map values from one dataframe to a dataframe by common columns between both of them
dataframe_mapping_dataframe_column_values_by_common_column <- function(df1,df2,common_col,col_y_in_df2){
  
  #Obtain dfs
  df1_mod = df1
  df2_mod = df2
  
  #Obtain order of df.
  order = 1:nrow(df1_mod)
  df1_mod['order'] = data.frame(order)
  
  #Guarantee same type in common column.
  df2_mod[,c(common_col)] = dataframe_column_type_from_dataframe_column_type(df2_mod[,c(common_col)], df1_mod[,c(common_col)])
  
  #Obtain dataframe and convert them to data.tables.
  df1_mod = copy(df1_mod)
  df1_mod = setDT(df1_mod)
  df2_mod = copy(df2_mod)
  df2_mod = setDT(df2_mod)
  
  #Subste df2_mod.
  cols = c(common_col,col_y_in_df2)
  df2_mod = df2_mod[, cols , with=FALSE]
  df2_mod = unique(df2_mod)
  
  #Setting dfs keys. 
  setkeyv(df1_mod, common_col)
  setkeyv(df2_mod, common_col)
  
  #Perform mappping.
  df1_mod <- df2_mod[df1_mod, on = c(common_col)]
  new_names = c(c(names(df1),"order"),col_y_in_df2)
  df1_mod = df1_mod[, new_names, with=FALSE]
  
  #Come back to datraframe objects.
  class(df1_mod) <- class(as.data.frame(df1_mod))
  
  #Obtain initial order in df1_mod.
  df1_mod = df1_mod[order(df1_mod[,c("order")]),]
  df1_mod = df1_mod[,c(names(df1),col_y_in_df2)]
  rownames(df1_mod) = NULL
  
  #Return df1 modified with its results.
  return(df1_mod)
}

#Defines a function that performs multiple mappings from two dataframes by a common column and a list of objective columns to map.
dataframe_mapping_dataframe_columns_values_by_common_column <- function(df1,df2,common_col,cols_df2_to_map_in_df1){
  
  df1_mod = df1
  
  #Perform multiple mappings.
  for (i in 1:length(cols_df2_to_map_in_df1)){
    df1_mod = dataframe_mapping_dataframe_column_values_by_common_column(df1_mod,df2,common_col,cols_df2_to_map_in_df1[i])
  }
  
  #Return df1 modified with its results.
  return(df1_mod)
}

#Defines a function that for a matrix row calculates the argument order within the row values.
matrix_row_give_matrix_row_argument_order <- function(r){
  #Obtain row.
  r_mod = r
  
  #Process row.
  r_mod = match(r_mod,sort(r_mod,decreasing = FALSE, index.return=TRUE)$x)
  
  #return
  return(r_mod)
}

#Defines a function that for a matrix row calculates the nearest neighbors row.
matrix_row_give_matrix_row_nearest_neighbors <- function(r){
  #Obtain row.
  r_mod = r
  
  #Process row.
  nn = sort(r_mod,decreasing = FALSE, index.return=TRUE)$ix
  
  #return
  return(nn)
}

#Defines a function that calculates from a matrix of distances a matrix specifying the neighbors.
matrix_give_matrix_nearest_neighbors <- function(m){
  #Obtain row.
  m_mod = m
  
  #Process row.
  m_mod = t(apply(m_mod, 1, function(x) matrix_row_give_matrix_row_nearest_neighbors(x)))
  
  #return
  return(m_mod)
}

#Defines a function that calculates from a matrix of distances a matrix specifying the k nearest neighbors.
matrix_give_k_nearest_neighbors <- function(m, k){
  #Obtain row.
  m_mod = m
  
  #Process row.
  if(k<=(ncol(m)-1)){
    m_mod = matrix_give_matrix_nearest_neighbors(m_mod)
    m_mod = m_mod[ , 1:(k+1)]
    #return
    return(m_mod)
  }
  else{
    print("Error : k must be smaller than the lenght of columns within the matrix argument")  
  }
}

#Defines a function that calculates for a dataframe row with neighbors positions a dataframe row with the neighbors identifiers.
dataframe_row_neighbors_positions_give_dataframe_row_neigbors_identifiers <- function(array_row, list_neigbors_identifiers){
  
  #Obtain idenifiers names.
  ids = list_neigbors_identifiers
  
  #Initialize list
  neigbors_identifiers = c()
  
  #Calculate neigbors identifiers following column.
  for(i in 1:length(array_row)){
    neigbors_identifiers[i] = ids[array_row[i]]
    #print(s)
  }
  
  #return row with neigbors identifiers.
  return(neigbors_identifiers)
}

#Defines a function that calculates for a dataframe with neighbors positions a dataframe with the neighbors identifiers.
dataframe_neighbors_positions_give_dataframe_neigbors_identifiers <- function(df,list_neigbors_identifiers){
  #Obtain dataframe.
  df_mod = df
  
  #Replicate list_neigbors_identifiers.
  ls = rep(list(list_neigbors_identifiers), nrow(df_mod))
  
  #Calculate neighbors identifiers.
  df_mod = t(mapply(dataframe_row_neighbors_positions_give_dataframe_row_neigbors_identifiers, asplit(df_mod, 1),ls))
  df_mod = as.data.frame(df_mod)
  
  #return
  return(df_mod)
}

#From tow dataframes with coordinates positions, it calculates the distance to points in df1 in regards to points in df2
dataframe_template_calculate_dataframe_distance_from_dataframe_template <- function(df1, df2, vars){
  
  #Obtain df1.
  df1_mod = df1
  df2_mod = df2
  
  #Extract id column.
  id_1 = df1_mod[,"id"]
  id_2 = df2_mod[,"id"]
  
  #Delete id columns.
  df1_mod[,("id")] = NULL
  df2_mod[,("id")] = NULL
  
  #Select columns to calculate distance.
  df1_mod = df1_mod[, vars] 
  df2_mod = df2_mod[, vars] 
  
  #Obtain matrixes from dataframes.
  m1 = as.matrix(df1_mod)
  m2 = as.matrix(df2_mod)
  
  #Calculate distance matrix from m1, to m2.
  m1_to_m2 = dist2(m1, m2)
  
  #Convert matrix to dataframe.
  df_nn_m1 = as.data.frame(m1_to_m2)
  
  #Edit names.
  names(df_nn_m1) = id_2
  
  #Add identifier column.
  df_nn_m1[,("id")] = id_1
  df_nn_m1 = df_nn_m1[moveme(names(df_nn_m1), "id first")]
  
  #print("4")
  return(df_nn_m1)
}

#Defines a function that correct duplicated neighbors rows in a dataframe.
dataframe_row_neigbors_identifiers_correct_duplicated_neigbors <- function(array_row){
  #Obtain row.
  row = array_row
  
  #Make modifications.
  val_0 = row[1]  
  #val_0 = 2000  
  if(val_0 %in% row[2:length(row)]){
    id_val_0 = which(row[2:length(row)]==val_0)
    new_row = row[2:length(row)][-id_val_0]
    new_row = c(val_0, new_row)
  }else{
    new_row = row[1:length(row)-1]
  }
  
  #Return.
  return(new_row)
}

#Defines a function that correct duplicated neighbors in a dataframe.
dataframe_neigbors_identifiers_correct_duplicated_neigbors <- function(df){
  #Obtain df.
  df_mod = df
  
  #Apply modifications.
  df_mod = t(apply(df_mod, 1, dataframe_row_neigbors_identifiers_correct_duplicated_neigbors))
  df_mod = as.data.frame(df_mod)
  
  #Rename V1 column.
  names(df_mod)[names(df_mod) == "V1"] <- "id"
  
  #Return df.
  return(df_mod)
}

#From tow dataframes with coordinates positions, it calculates the nearest neighbors of points in df1 in regards to points in df2
dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template <- function(df1, df2, vars, k){
  
  #Obtain df1.
  df1_mod = df1
  df2_mod = df2
  
  #Extract id column.
  id_1 = df1_mod[,("id")]
  id_2 = df2_mod[,("id")]
  
  #Select distance columns.
  df1_mod = df1_mod[,c(vars)]
  df2_mod = df2_mod[,c(vars)]
  
  #Obtain matrixes from dataframes.
  m1 = as.matrix(df1_mod)
  m2 = as.matrix(df2_mod)
  
  #Calculate distance matrix from m1, to m2.
  m1_to_m2 = dist2(m1, m2)
  
  #Calculate neares neighbors. 
  nn_m1 = matrix_give_k_nearest_neighbors(m1_to_m2, k)
  
  #Convert matrix to dataframe.
  df_nn_m1 = as.data.frame(nn_m1)
  
  #Map positions into neighbors.
  df_nn_m1 = dataframe_neighbors_positions_give_dataframe_neigbors_identifiers(df_nn_m1,id_2)
  
  #Add identifier column.
  df_nn_m1[,("id")] = id_1
  df_nn_m1 = df_nn_m1[moveme(names(df_nn_m1), "id first")]
  
  #Correcte neighbors duplicates(in case).
  df_nn_m1 = dataframe_neigbors_identifiers_correct_duplicated_neigbors(df_nn_m1)
  
  #Edit names.
  for (i in 2:ncol(df_nn_m1)){
    names(df_nn_m1)[i] = paste("neighbor",as.character(i-1), sep = "_")
  }
  
  #Return.
  return(df_nn_m1)
}

#Defines a function that gives from a row with neighbors, a single row with a list of them.
dataframe_neigbors_row_list_from_dataframe_neighbors_row <- function(row){
  
  #Obtain row vector.
  row_mod = row
  
  #Obtain list from row.
  ls_row = t(as.matrix(row_mod[2:length(row_mod)]))
  ls_row <- list(unlist(as.list(ls_row)))
  
  #Return.
  return(list(ls_row))
}

#Defines a function that takes a dataframes with neighbors, and give a one singel column dataframe with neighbors in rows.
dataframe_list_neighbors_from_dataframe_neighbors <- function(df){
  
  #Obtain dataframe.
  df_mod = df
  
  #Obtain id column.
  id = df_mod['id']
  
  #Obtain df with one column from dataframe.
  df_mod = apply(df_mod, 1, function(x) dataframe_neigbors_row_list_from_dataframe_neighbors_row(x))
  df_mod = matrix(df_mod, nrow = length(df_mod), ncol=1)
  
  #Return.
  df_mod = as.data.frame(df_mod)
  names(df_mod) = "neighbors"
  df_mod['id'] = id
  df_mod = df_mod[moveme(names(df_mod), "id first")]
  return(df_mod)
}

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
dataframe_template_calculate_list_neighbors_column_from_dataframe_k_neares_neighbors <- function(df_template, df_nn){
  #Obtain dfs.
  df_template_mod = df_template
  df_ls_nn = dataframe_list_neighbors_from_dataframe_neighbors(df_nn)
  
  #Pass data from one dataframe to the other.
  #common indexes.
  df1 = df_template_mod[df_template_mod[,c("id")] %in% unique(df_ls_nn[,c("id")]),]
  df1["neighbors"] = df_ls_nn["neighbors"]
  
  df2 = df_template_mod[!df_template_mod[,c("id")] %in% unique(df_ls_nn[,c("id")]),]
  df2["neighbors"] = NA
  
  df = rbind(df1,df2)
  df = df[df[,c("id")] %in% unique(df_template_mod[,c("id")]),]
  
  #Return result.
  return(df)
}

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
dataframe_k_nearest_neighbors_agreggations_v1_from_dataframe_k_nearest_neighbors <- function(df_nn, str_date, time_col_name, neighbors_id_col_name){
  #Obtain df.
  df_mod = df_nn
  
  #Calculate dataframe for aggregations.
  df_mod = df_nn %>% pivot_longer(!id, names_to="Name", values_to="value")
  df_mod$Name <- NULL
  df_mod = as.data.frame(df_mod)
  names(df_mod)[names(df_mod) == "value"] <- neighbors_id_col_name
  df_mod[time_col_name] = str_date
  
  #Return.
  return(df_mod)
}

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
dataframe_k_nearest_neighbors_agreggations_v2_from_dataframe_k_nearest_neighbors <- function(df_nn, ls_dates, time_col_name, neighbors_id_col_name){
  #Obtain df.
  df_mod = df_nn
  
  #Calculate dataframe for aggregations.
  list_df = foreach(i = 1:length(ls_dates))%dopar%{
    dataframe_k_nearest_neighbors_agreggations_v1_from_dataframe_k_nearest_neighbors(df_mod,ls_dates[i], time_col_name, neighbors_id_col_name)
  }
  
  #Combine dataframes.
  df = bind_rows(list_df)
  
  return(df)
}

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
min2 <- function(x) min(x, na.rm = TRUE)

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
mean2 <- function(x) mean(x, na.rm = TRUE)

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
max2 <- function(x) max(x, na.rm = TRUE)

#Defines a function that helps the calculation of metrics in regards to data.table rows.
psum <- function(...,na.rm=FALSE) { 
  dat <- do.call(cbind,list(...))
  res <- rowSums(dat, na.rm=na.rm) 
  idx_na <- !rowSums(!is.na(dat))
  res[idx_na] <- NA
  res 
}

#Defines a function that helps the calculation of metrics in regards to data.table rows.
psum2 <- function(...) psum(..., na.rm = TRUE)

#Defines a function that helps the calculation of metrics in regards to data.table rows.
pmean2 <- function(...) pmean(..., na.rm = TRUE)

#Defines a function that helps the calculation of metrics in regards to data.table rows.
pmin2 <- function(...) pmin(..., na.rm = TRUE)

#Defines a function that helps the calculation of metrics in regards to data.table rows.
pmax2 <- function(...) pmax(..., na.rm = TRUE)

#
dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors <- function(df_nn,df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols){
  
  #Obtain dfs.
  df_nn_mod = df_nn
  df_r_mod = df_r
  
  #Obtain df_nn aggregations.
  df_nn_agg_v1 = dataframe_k_nearest_neighbors_agreggations_v2_from_dataframe_k_nearest_neighbors(df_nn_mod, unique(df_r_mod[,c(cols2[1])]), time_col_name, neighbors_id_col_name)
  #print(head(df_nn_agg_v1))
  #print(dim(df_nn_agg_v1))
  #print(hola)
  #print("df agg")
  #print(head(df_nn_agg_v1))
  #print("df_r_mond")
  #print(head(df_r_mod))
  #print("cols1")
  #print(head(cols1))
  #print("cols2")
  #print(head(cols2))
  
  #Disolve info.
  df_to_return = dataframe_left_join_dataframe_by_identifier_columns(df_nn_agg_v1, df_r_mod, cols1, cols2)
  
  #Modifications to dataframe.
  names(df_to_return)[names(df_to_return) == 'i.id'] <- 'id'
  #print("df_to_return")
  #print(head(df_to_return))
  #print("dim df_to_retun")
  #print(dim(df_to_return))
  #print("dim df_r_mod")
  #print(dim(df_r_mod))
  #print("df_r_mod info")
  #df_to_return_info = dataframe_give_info(df_to_return)
  #print(head(df_to_return_info))
  #print("ids df_to_retun")
  #ids_return = unique(df_to_return[["neighbor_id"]])
  #ids_return = sort(ids_return)
  #print(ids_return)
  #print(length(ids_return))
  #print("ids df_nn_agg_v1")
  #ids_df_nn_agg_v1 = unique(df_nn_agg_v1[["neighbor_id"]])
  #ids_df_nn_agg_v1 = sort(ids_df_nn_agg_v1)
  #print(ids_df_nn_agg_v1)
  #print(length(ids_df_nn_agg_v1))
  #print("df_to_return_1")
  #df_to_return_1 = dataframe_subset_by_column_values(df_to_return, "id", c(6))
  #print(head(df_to_return_1))
  #print(qsdzerads)
  
  #Select columns.
  print("here 1")
  print(head(df_to_return))
  print(neighbors_id_col_name)
  print(time_col_name)
  print(obj_cols)
  df_to_return = df_to_return[,c("id",neighbors_id_col_name,time_col_name,obj_cols)]
  names(df_to_return)[names(df_to_return) == "i.id"] <- "id" 
  
  #Order dataframe.
  print("here 2")
  df_to_return = dataframe_subset_by_column_values(df_to_return, "id", unique(df_r_mod[,c("id")]))
  
  #Order dataframe.
  print("here 3")
  df_to_return = df_to_return[order(df_to_return[,c(cols2[2])],df_to_return[,c(neighbors_id_col_name)]), ]
  
  #return.
  return(df_to_return)
}

#Defines a function that helps the agreggations over nearest neighbors of an id in a df.
#dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors <- function(df_nn,df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols){
  
  #Obtain dfs.
#  df_nn_mod = df_nn
#  df_r_mod = df_r
  
  #Obtain df_nn aggregations.
#  df_nn_agg_v1 = dataframe_k_nearest_neighbors_agreggations_v2_from_dataframe_k_nearest_neighbors(df_nn_mod, unique(df_r_mod[,c(cols2[1])]), time_col_name, neighbors_id_col_name)
  #print(head(df_nn_agg_v1))
  #print(dim(df_nn_agg_v1))
  #print(hola)
  
  #Disolve info.
#  df_to_return = dataframe_left_join_dataframe_by_identifier_columns(df_nn_agg_v1, df_r_mod, cols1, cols2)
  
  #Select columns.
#  df_to_return = df_to_return[,c("i.id",neighbors_id_col_name,time_col_name,obj_cols)]
#  names(df_to_return)[names(df_to_return) == "i.id"] <- "id" 
  
  #Order dataframe.
#  df_to_return = dataframe_subset_by_column_values(df_to_return, "id", unique(df_r_mod[,c("id")]))
  
  #Order dataframe.
#  df_to_return = df_to_return[order(df_to_return[,c(cols2[2])],df_to_return[,c(neighbors_id_col_name)]), ]
  
  #return.
#  return(df_to_return)
#}

#Defines a function that aggregates data based on a df with nearest neighbors, and another one with the dataframe representing a raster based on some selected columns.
dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors <- function(df_nn,df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun){
  
  #Obtain dataframe for aggregations.
  df_nn_aggregations = dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors(df_nn,df_r_multi, cols1[1], cols1[2], cols1, cols2, cols_obj)
  #print(head(df_nn_aggregations))
  #print(dim(df_nn_aggregations))
  #print(j)
  
  #Calculate dataframe for aggregations.
  list_df = foreach(i = 1:length(cols_obj))%dopar%{
    dataframe_aggregate_by_columns_and_function(df_nn_aggregations,agg_cols ,cols_obj[i],fun)
  }
  
  #Obtain dataframes from list.
  df = do.call(cbind,list_df)
  
  #Remove duplicate columns.
  duplicated_names <- duplicated(colnames(df))
  df_mod = df[!duplicated_names]
  
  #Modify col names
  n_neighbors = ncol(df_nn) - 1 
  for (i in 1:length(cols_obj)){
    str_name = paste(cols_obj[i],fun, sep ="_")
    names(df_mod)[names(df_mod) == str_name] = paste(cols_obj[i], "neighbors",n_neighbors,fun, feature_name, sep="_")
  }
  
  #Update col orders.
  if("id" %in% names(df_mod)){
    df_mod = df_mod[moveme(names(df_mod), "id first")]
  }
  
  #Return
  return(df_mod)
}

#Defines a function that allows to perform calculations between columns.
dataframe_arithmetic_column_from_dataframe_columns <- function(df, cols, fun, new_col_name, remove_cols = FALSE){
  
  #Obtain dataframe.
  df_mod = df
  
  #Dataframe to data.table.
  df_mod = copy(df_mod)
  df_mod = setDT(df_mod)
  
  #Process  defined function.
  func1 = fun
  func = sym(func1) 
  func = eval(func)
  
  #Apply arithmetic.
  df_arith = df_mod[, eval(func1):= do.call(func, .SD),.SDcols = cols]
  
  #Convert data.table to dataframe.
  class(df_arith) <- class(as.data.frame(df_arith))
  
  #Rename column.
  names(df_arith)[names(df_arith) == fun] <- new_col_name
  
  #Remove cols.
  if(remove_cols==TRUE){
    df_arith = df_arith[, !colnames(df_arith) %in% cols]
  }
  
  #Return.
  return(df_arith)
  
}

#Defines a function that removes columns passed by argument from a dataframe.
dataframe_remove_columns <- function(df, cols){
  #Obtain dataframe.
  df_mod = df
  
  #Remove columns.
  df_mod = df_mod[, !colnames(df_mod) %in% cols]
  
  #Return.
  return(df_mod)
}

#Defines a function that reprojects a dataframe with spatial data.
dataframe_give_dataframe_reprojected <- function(df, coords, init_crs, final_crs){
  
  #Obtain df.
  df_mod = df
  
  #Get vector layer.
  df_mod = st_as_sf(df_mod, coords = coords, crs = init_crs)
  
  #Reproject sf.
  df_mod = st_transform(df_mod, final_crs)
  
  #Drop coordiantes and convert to dataframe.
  df_coords = as.data.frame(st_coordinates(df_mod))
  names(df_coords)[names(df_coords) == "X"] = coords[1]
  names(df_coords)[names(df_coords) == "Y"] = coords[2]
  df_mod = cbind(st_drop_geometry(df_mod),df_coords) 
  
  #Return.
  df_mod
}

#Defines a function that calculates the elevation for a dataframe template of a raster.
dataframe_template_calculate_column_elevation <- function(df, original_crs){
  #Obtain raster.
  df_mod = df
  
  #Obtain id column.
  id = df_mod[,c("id")]
  
  #Reproject to degrees.
  df_mod = dataframe_give_dataframe_reprojected(df_mod, c("x","y"),original_crs, 4326)
  
  #Subset coordinate columns.
  df_mod = df_mod[,c("x","y")]
  #df_mod = df_mod[moveme(names(df_mod), "y first")]
  
  #Define projection.
  prj_dd = "EPSG:4326"
  
  #Calculate elevation column.
  df_mod = as.data.frame(get_elev_point(df_mod, prj=prj_dd, src= "aws"))
  df_mod = df_mod[moveme(names(df_mod), "coords.x1 first")]
  df_mod = df_mod[moveme(names(df_mod), "coords.x2 first")]
  names(df_mod)[names(df_mod) == "coords.x1"] <- "x" 
  names(df_mod)[names(df_mod) == "coords.x2"] <- "y"
  
  #Append id column.
  df_mod["id"] = id
  
  #Reproject to original dataframe.
  df_mod = dataframe_give_dataframe_reprojected(df_mod, c("x","y"),4326, original_crs)
  df_mod = df_mod[moveme(names(df_mod), "y first")]
  df_mod = df_mod[moveme(names(df_mod), "x first")]
  df_mod = df_mod[moveme(names(df_mod), "id first")]
  
  #Return.
  return(df_mod)
}

#Check if date belongs to a time interval or not.
date_in_between_two_dates <- function(date, date_min, date_max){
  #Check logica.
  if((date>=date_min)&(date<=date_max)){
    return(TRUE)
  }else{
    return(FALSE)
  }
}

#Define a series that subset a dataframe given a date and an identifier.
dataframe_k_nearest_neighbors_agreggations_give_column_value_given_date_and_identifier <- function(df_nn, id, date, col_var){
  
  #Obtain df.
  df_mod = data.frame(df_nn)
  
  #Subset by date, and time.
  df_mod = dataframe_subset_by_column_values(df_mod, names(df_mod[1]), c(id))
  str_date = as.character(date)
  df_mod = dataframe_subset_by_column_values(df_mod, names(df_mod[2]), c(str_date))
  
  #Obtain values of variable.
  var = df_mod[col_var][1,1]
  
  #Process var value.
  if(is.na(var)){
    var = NaN
  }
  
  #Return
  return(var)
}

#Define a function that for a given row with NA values, inout missing values regarding on paste values of the time series.
dataframe_k_nearest_neighbors_agreggations_row_correct_column_missing_values <- function(row, col_var, df_nn_agg, ahead=FALSE){
  
  #Process time direction of correction.
  direction = -1
  if(ahead==TRUE){
    direction = 1
  }
  
  #Obtain df.
  df_mod = df_nn_agg
  #Obtain row.
  row_mod = row
  
  #Obtain values.
  id = as.integer(row_mod[names(df_mod[1])])
  date = as.Date(row_mod[names(df_mod[2])])
  var = as.double(row[col_var])
  
  #Process var value.
  if(is.na(var)){
    var = NaN
  }
  
  #Check if var is NaN.
  if(var == "NaN"){
    
    #Obtain max and min dates in df.
    min_date = min(unique(df_mod[,names(df_mod[2])]))
    max_date = max(unique(df_mod[,names(df_mod[2])]))
    
    #Calculate new date.
    new_date = date + direction
    #print(new_date)
    
    #Check wether new_date in dates.
    in_between = date_in_between_two_dates(new_date, min_date, max_date)
    #print(in_between)
    
    #Loop until having a value from past periods.
    found = FALSE
    var = dataframe_k_nearest_neighbors_agreggations_give_column_value_given_date_and_identifier(df_mod, id, new_date, col_var)
    if((!is.na(var))&(is.numeric(var))){
      found = TRUE
    }
    
    while((in_between==TRUE)&(found==FALSE)){
      new_date = new_date + direction
      in_between = date_in_between_two_dates(new_date, min_date, max_date)
      var = dataframe_k_nearest_neighbors_agreggations_give_column_value_given_date_and_identifier(df_mod, id, new_date, col_var)
      #Check if a value was found.
      if((!is.na(var))&(is.numeric(var))){
        found = TRUE
      }
    }
  }
  
  #Return.
  return(var)
}

#Define a function that for a given dataframe with neighbors aggregations having NA values, inout missing values regarding on paste values of the time series.
dataframe_k_nearest_neighbors_agreggations_correct_column_missing_values <-function(df_nn,col_var, ahead=FALSE, replace=FALSE){
  #Obtain df.
  df_mod = df_nn
  
  #Apply correction over rows.
  df_mod_corrections = t(apply(df_mod, 1, dataframe_k_nearest_neighbors_agreggations_row_correct_column_missing_values, col_var=col_var, df_nn_agg=df_mod, ahead=ahead))
  df_mod_corrections = as.data.frame(t(df_mod_corrections))
  
  #Append new column.
  df_return = df_nn
  
  if(replace ==FALSE){
    df_return[paste(col_var,'new',sep="_")] = df_mod_corrections
  }else{
    df_return[col_var] = df_mod_corrections
  }
  
  #Return
  return(df_return)
}

#Define a function that helps the comprehension of a dataframe.
dataframe_give_types <- function(df){
  #Obtain df.
  df_mod = df
  
  #Obtain cols.
  names = names(df_mod)
  
  #Obtain type per col.
  types = c()
  for(i in 1:length(names)){
    
    #Get type.
    type_i = class(df_mod[,c(names[i])])
    
    #Fix multiple type of column.
    if(length(type_i)>1){
      type_i = type_i[1]
    }else{
    }
    types = c(types, type_i)
  }
  
  #Return df types.
  df_types = data.frame(Variable_names=names, Data_types=types)
  return(df_types)
}

#Define a function that helps the comprehension of a dataframe.
dataframe_give_unique_values <- function(df){
  #Obtain df.
  df_mod = df
  
  #Obtain cols.
  names = names(df_mod)
  
  #Obtain types.
  types = dataframe_give_types(df_mod)
  types = c(types[,c("Data_types")])
  
  #Obtain type per col.
  uniques = c()
  for(i in 1:length(names)){
    
    if(types[i]=="numeric"){
      unique_i = "real_variable"
    }else{
      unique_i = length(unique(df_mod[,c(names[i])]))
    }
    uniques = c(uniques, unique_i)
  }
  
  #Return df types.
  df_uniques = data.frame(Unique_values=uniques)
  return(df_uniques)
}

#Define a function that gives relevant information of a dataframe.
dataframe_give_info <- function(df){
  #Obtain df.
  df_mod = df
  
  #Obtain df_types.
  df_mod_types = dataframe_give_types(df_mod)
  
  #Obtain percent missing values.
  df_mod_percent_missing = as.data.frame(sapply(df_mod,function(x) sum(is.na(x)))/nrow(df_mod))
  names(df_mod_percent_missing) = c("Nan_percent")
  rownames(df_mod_percent_missing) <- NULL
  
  #Obtain unique values.
  df_mod_unique_vals = dataframe_give_unique_values(df_mod)
  
  #Return
  df_to_return = cbind(df_mod_types,df_mod_percent_missing,df_mod_unique_vals)
  return(df_to_return)
}

#Defines a function that calculate a k_nearest_neighbors feature given a dataframe representing a raster.
dataframe_feature_k_nearest_neighbors_from_dataframes_raster_stationsTemp_rasterTemp <- function(df_r,df_stations_temp, df_raster_temp, cols_neigh_calculation, k, df_r_cols_ids, df_r_col_agg, fun_agg, name_col){
  
  #Obtain dfs.
  df_r_mod = data.frame(df_r)
  df_1 = data.frame(df_stations_temp)
  df_2 = data.frame(df_raster_temp)
  
  #Calcualte neighbors.
  print("here_1")
  df_nn = dataframe_template_calculate_dataframe_k_neares_neighbors_from_dataframe_template(df_1, df_2,cols_neigh_calculation, k)
  
  #Calculate aggregations.
  print("here_2")
  #df_nn_aggregations_1 = dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors(df_nn, df_r_multi, "time", "neighbors_id", c("time", "neighbors_id"), c("time","id"), c("LST_min","LST_max", "LST_mean"))
  #df_nn_aggregations_1 = dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors(df_nn, df_r_mod, df_r_cols_ids[1], "neighbors_id", c(df_r_cols_ids[1], "neighbors_id"), c(df_r_cols_ids[1],df_r_cols_ids[2]), c(df_r_col_agg))
  #rint(dataframe_subset_by_column_values(df_nn_aggregations_1,"id",27232 ))
  df_nn_aggregations = dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors(df_nn, df_r_mod, c(df_r_cols_ids[1], "neighbor_id"), c(df_r_cols_ids[1], df_r_cols_ids[2]), df_r_col_agg, c(df_r_cols_ids[2],df_r_cols_ids[1]),name_col,fun_agg)
  print("here_2_1")
  df_nn_aggregations_inputed = dataframe_k_nearest_neighbors_agreggations_correct_column_missing_values(df_nn_aggregations, paste(df_r_col_agg,"neighbors",k,fun_agg,name_col, sep="_"), TRUE, TRUE)  
  print("here_2_2")
  df_nn_aggregations_inputed = dataframe_k_nearest_neighbors_agreggations_correct_column_missing_values(df_nn_aggregations_inputed, paste(df_r_col_agg,"neighbors",k,fun_agg,name_col, sep="_"), FALSE, TRUE)
  
  print("here_3")
  #Calculate df_r_modstations.
  df_r_mod =  dataframe_subset_by_column_values(df_r_mod, df_r_cols_ids[2] ,unique(df_1[,c(df_r_cols_ids[2])]))
  
  print("here_4")
  #Add feature.
  df_r_mod_fea = dataframe_left_join_dataframe_by_identifier_columns(df_r_multi_stations,df_nn_aggregations_inputed, c(df_r_cols_ids[2],df_r_cols_ids[1]), c(df_r_cols_ids[2], df_r_cols_ids[1]))
  print("here_4_1")
  df_r_mod_fea = df_r_mod_fea[,c(df_r_cols_ids[2], df_r_cols_ids[1],df_r_col_agg, paste(df_r_col_agg,"neighbors",k,fun_agg,name_col, sep="_"))]
  
  #return
  return(df_r_mod_fea)
  
}

#Defines a function that allows to tune the calculation of a k_nearest_neighbors feature given a dataframe representing a raster.
gridsearch_tuning_dataframe_feature_k_nearest_neighbors_from_dataframes_raster_stationsTemp_rasterTemp <- function(df_r,df_stations_temp, df_raster_temp, cols_neigh_calculation, list_k, df_r_cols_ids, df_r_col_agg, fun_agg, name_col){
  #Iterate over list of k.
  corrs = c()
  for (i in 1:length(list_k)){
    #Calculate correlation.
    df_r_feature = dataframe_feature_k_nearest_neighbors_from_dataframes_raster_stationsTemp_rasterTemp(df_r,df_stations_temp, df_raster_temp, cols_neigh_calculation, list_k[i], df_r_cols_ids, df_r_col_agg, fun_agg, name_col)
    df_r_feature = na.omit(df_r_feature)
    corr_i = cor(df_r_feature[3],df_r_feature[4])
    
    #Append correlation.
    corrs = c(corrs,corr_i)
    
    #Ploting
    print(paste("Finish",i,sep="_"))
  }
  
  #Return calculated correlations.
  return(corrs)
}

#Defines a function that optimize the parameter search.
gridsearch_tuning_dataframe_feature_k_nearest_neighbors_from_dataframes_raster_stationsTemp_rasterTemp_v2 <- function(df_r,df_stations_temp, df_raster_temp, cols_neigh_calculation, list_k, df_r_cols_ids, df_r_col_agg, fun_agg, name_col){
  #Iterate over list of k.
  corrs <- foreach(i = 1:length(list_k)) %dopar%{
    df_r_feature = na.omit(dataframe_feature_k_nearest_neighbors_from_dataframes_raster_stationsTemp_rasterTemp(df_r,df_stations_temp, df_raster_temp, cols_neigh_calculation, list_k[i], df_r_cols_ids, df_r_col_agg, fun_agg, name_col))
    corr_i = cor(df_r_feature[3],df_r_feature[4])
    
    #Ploting
    print(paste("Finish",i,sep="_"))
  }
  
  #Return calculated correlations.
  corrs = unlist(corrs)
  return(corrs)
}

#Define a function that returns a MinMaxSclaer from a dataframe col.
dataframe_numeric_column_give_MinMaxScaler <- function(df, df_col){
  #Obtain df.
  df_mod = df
  
  #Obtain col from df.
  col = df_mod[,c(df_col)]
  
  #Obtain min and max.
  min_val = min(col)
  max_val = max(col)
  
  #Create scaler.
  scaler = list(df_col, min_val, max_val)
  
  #Return.
  return(scaler)
}

#Defines a function that standardize a value by using a scaler.
normalize_value_from_MinMaxScaler <- function(v, scaler){
  #Standardize value.
  s = (v-(scaler[[2]][1]))/(scaler[[3]][1]-scaler[[2]][1])
  
  #Return.
  return(s)
}

#Defines a function that standardize the value in a row of a column.
dataframe_row_numeric_column_calculate_dataframe_row_numeric_column_standardized <- function(row, col, scaler){
  
  #Obtain row.
  row_mod = row
  #print(row_mod[col])
  #print(row_mod)
  #row_mod = as.data.frame(t(as.data.frame(row_mod)))
  #rownames(row_mod) = NULL
  
  #Obtain val.
  #val = row_mod[col]
  #val = as.double(row_mod[col][1,1])
  val =  as.numeric(row_mod[col])
 
  #Standartdize val.
  s_val = normalize_value_from_MinMaxScaler(val, scaler)
  #Return.
  return(s_val)
}

#Defines a function that standardize a column from a dataframe.
dataframe_numeric_column_calculate_dataframe_numeric_column_standardized <- function(df, df_col, scaler, replace=FALSE){
  
  #Obtain df.
  df_mod = df
  
  #Obtain normalized column.
  df_mod_col_s = apply(df_mod, 1,dataframe_row_numeric_column_calculate_dataframe_row_numeric_column_standardized,col=df_col, scaler= scaler)
  df_mod_col_s = data.frame(df_mod_col_s)
  names(df_mod_col_s) = paste(df_col, "standardized", sep="_")
  
  if(replace==TRUE){
    names(df_mod_col_s) = df_col
  }
  
  #Return.
  return(df_mod_col_s)
}

#Defines a function that allows to obtain stations corrently working in the israel territory.
dataframe_ims_give_currently_working_stations <- function(df_ims_stations, var, func){
  #Obtain df.
  df_ims_stations_mod = df_ims_stations
  
  #Obtain currently working stations.
  df_stations_avg = dataframe_aggregate_by_columns_and_function(df_ims_stations_mod, c("stationId"),var, func)
  df_stations_avg = na.omit(df_stations_avg)
  stations = unique(df_stations_avg[,c("stationId")])
  
  #Return.
  return(stations)
}

#Defines a function that helps the calculation of dummie variables over a date time column.
create_map_weekdays_names_to_weekdays_numbers <- function(){
  #Create dataframe for mapping.
  days = c("samedi", "dimanche","lundi","mardi","mercredi","jeudi","vendredi")
  ids = c(6,7,1,2,3,4,5)
  map_weekdays_names_to_weekdays_numbers = data.frame(day=days, day_number=ids)
  
  #Return.
  map_weekdays_names_to_weekdays_numbers
}

#Defines a function that helps the calculation of dummie variables over a date time column..
dataframe_date_column_calculate_dataframe_timeUnit_column <- function(df, df_col, timeUnit, return_df=FALSE){
  #Obtain df.
  df_mod = df
  
  #Obtain df col.
  df_mod_col = df_mod[,c(df_col)] 
  
  #Calculate unit time col.
  if(timeUnit == "month"){
    #Get months as numbers
    df_mod_col = month(df_mod_col)
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
    #names(df_mod_col) = timeUnit
  }else if(timeUnit == "day"){
    #Get days as strings.
    df_mod_col = weekdays(as.Date(df_mod_col))
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
    
    #Convert days as strings to numbers.
    map = create_map_weekdays_names_to_weekdays_numbers()
    df_mod_col = dataframe_mapping_dataframe_column_values_by_common_column(df_mod_col, map, "day", "day_number")
    df_mod_col = df_mod_col["day_number"]
    names(df_mod_col) = timeUnit
    
  }else if(timeUnit == "year"){
    #Get months as numbers
    df_mod_col = year(df_mod_col)
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
  }else{
  }
  
  #Check wether return df or not.
  if(return_df==TRUE){
    df_mod[timeUnit] = df_mod_col[timeUnit]
    df_mod_col = df_mod 
  }
  
  #return.
  return(df_mod_col)
}

#Defines a function that helps the calculation of dummie variables over a date time column.
dataframe_date_column_calculate_dataframe_timeUnit_column_imp <- function(df, df_col, timeUnit, return_df=FALSE){
  #Obtain df.
  df_mod = df
  
  #Obtain df col.
  df_mod_col = df_mod[,c(df_col)] 
  
  #Calculate unit time col.
  if(timeUnit == "month"){
    #Get months as numbers
    df_mod_col = as.double(substr(df_mod_col, nchar(df_mod_col)-4, nchar(df_mod_col)-3))
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
    #names(df_mod_col) = timeUnit
  }else if(timeUnit == "day"){
    #Get days as strings.
    df_mod_col = weekdays(as.Date(df_mod_col))
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
    
    #Convert days as strings to numbers.
    map = create_map_weekdays_names_to_weekdays_numbers()
    df_mod_col = dataframe_mapping_dataframe_column_values_by_common_column(df_mod_col, map, "day", "day_number")
    df_mod_col = df_mod_col["day_number"]
    
  }else if(timeUnit == "year"){
    #Get months as numbers
    df_mod_col = strtoi(substr(df_mod_col, 1,4))
    df_mod_col = as.data.frame(df_mod_col)
    names(df_mod_col) = timeUnit
  }else{
  }
  
  #Check wether return df or not.
  if(return_df==TRUE){
    df_mod[timeUnit] = df_mod_col[timeUnit]
    df_mod_col = df_mod 
  }
  
  #return.
  return(df_mod_col)
}

#Defines a function that helps the calculation of dummie variables over a date time column.
dataframe_date_column_calculate_dataframe_year_month_column <- function(df, df_col, return_df=FALSE){
  #Obtain df.
  df_mod = df
  df_mod[,c(df_col)] = as.character(df_mod[,c(df_col)])
  
  #Calculate month and year columns.
  df_mod = dataframe_date_column_calculate_dataframe_timeUnit_column_imp(df_mod, df_col, "month", TRUE)
  df_mod = dataframe_date_column_calculate_dataframe_timeUnit_column_imp(df_mod, df_col, "year", TRUE)
  df_mod[,c("year_month")] = paste(as.character(df_mod[,c("year")]),as.character(df_mod[,c("month")]),sep="_") 
  df_mod[,c("month")] <- NULL
  df_mod[,c("year")] <- NULL
  df_mod_col = df_mod[,c("year_month")]
  
  #Check wether return df or not.
  if(return_df==TRUE){
    df_to_return = df
    df_to_return["year_month"] = df_mod["year_month"]
    return(df_to_return) 
  }
  
  #return.
  return(df_mod_col)
}

#Defines a function that given a date time unit column, calculates a set of dummie variables that represent it.
dataframe_timeUnit_column_calculate_dataframe_timeUnit_dummies_columns <- function(df_tU_column, timeUnit, return_df_tU_column=TRUE){
  #Obtain df.
  df_mod = df_tU_column
  
  #Obtain dummies.
  if(timeUnit == "month"){
    df_mod[paste0("M", 1:12)] <- as.data.frame(t(sapply(df_mod[,c(timeUnit)], tabulate, 12)))
  }else if(timeUnit == "day"){
    df_mod[paste0("D", 1:7)] <- as.data.frame(t(sapply(df_mod[,c(timeUnit)], tabulate, 7)))
  }else{
    
  }
  
  #Decision over return.
  if(return_df_tU_column==FALSE){
    df_mod = df_mod[names(df_mod)[2:ncol(df_mod)]]
  }
  
  
  #return.
  return(df_mod)
}

#Defines a function that helps the visualization of neighbors for stations.
dataframe_K_nearest_neighbors_give_dataframe_k_nearest_neighbors_plot_from_dataframe_raster_object_and_dataframes_templates <-function(df_nn, cols_df_nn, df_r, df_stations_temp, col_id_df_station_temp ,df_r_temp, crs_df_r, obj_type_col ,stations_fil = c()){
  #Obtain dfs.
  df_nn_mod = df_nn
  df_r_mod = df_r
  df_stations_temp_mod = df_stations_temp  
  df_r_temp_mod = df_r_temp
  
  #Obtain list of neighbors.
  neighbors <- unlist(df_nn_mod[1:nrow(df_nn_mod),2:ncol(df_nn_mod)],use.names = FALSE)
  
  #Obtain colors distinguishing neighbors.
  agg = dataframe_k_nearest_neighbors_agreggations_v1_from_dataframe_k_nearest_neighbors(df_nn_mod ,"_", "time", cols_df_nn[2])
  agg = agg[,c(cols_df_nn[2], cols_df_nn[1])]
  colors_neighbors = data.frame(agg)
  names(colors_neighbors) = c(cols_df_nn[1], "color")
  colors_neighbors[,c('type')] = paste("neighbor_station",colors_neighbors[,c('color')], sep="_")
  
  #Obtain df neighbors for plotting (df_r_temp has to contain an elevation column).
  df_nn_plot = dataframe_mapping_dataframe_columns_values_by_common_column(colors_neighbors,df_r_temp,"id", c("x","y","elevation"))
  df_nn_plot = df_nn_plot[moveme(names(df_nn_plot), "y first")]
  df_nn_plot = df_nn_plot[moveme(names(df_nn_plot), "x first")]
  df_nn_plot = df_nn_plot[moveme(names(df_nn_plot), "id first")]
  
  #Obtain df stations for plotting.
  df_stations_temp_mod["color"] = df_stations_temp_mod[col_id_df_station_temp]
  if(obj_type_col=="type"){
    df_stations_temp_mod[,c('type')] = "station"
  }else{
    df_stations_temp_mod[,c('type')] = paste("station",df_stations_temp_mod[,c('color')], sep="_")
  }
  
  #Append both dataframes.
  df_nn_stations_plot = rbind(df_nn_plot, df_stations_temp_mod[,names(df_nn_plot)])
  df_nn_stations_plot[,c("color")] =  as.character(df_nn_stations_plot[,c("color")])
  
  #Decide whether filtering or not.
  if(length(stations_fil)!=0){
    df_nn_stations_plot = dataframe_subset_by_column_values(df_nn_stations_plot, "color", stations_fil)
  }
  
  #Return.
  return(df_nn_stations_plot)
}

#Defines a function that for obtains a value for associated to a date in an aggregation df.
dataframe_agreggations_give_column_value_given_date <- function(df_agg, date_col, date, col_var){
  
  #Obtain df.
  df_mod = data.frame(df_agg)
  
  #Subset by date.
  str_date = as.Date(as.character(date))
  df_mod = dataframe_subset_by_column_values(df_mod, date_col, c(str_date))
  
  #Obtain values of variable.
  var = df_mod[col_var][1,1]
  
  #Process var value.
  if(is.na(var)){
    var = NaN
  }
  
  #Return
  return(var)
}

#Defines a function that for a row of a dataframe, corrects the missing value given other dataframe and an specified column.
#What enter into the row of this function is the transformation of a df row by:
#array = t(as.vector(row[1,])), row being: df[i:i,]
dataframe_row_correct_column_missing_value <- function(array, col_time, col_var_df, col_var_df_agg, df_agg){
  
  #Obtain df.
  df_agg_mod = data.frame(df_agg)
  
  #Obtain row.
  row_mod = array
  #row_mod = as.data.frame(t(as.data.frame(row_mod)))
  #rownames(row_mod) = NULL
  
  #Obtain values.
  #date = as.Date(row_mod[col_time][1,1])
  #var = as.numeric(row_mod[col_var_df][1,1])
  date = as.Date(row_mod[col_time])
  var = as.numeric(row_mod[col_var_df])
  #print(date)
  #print(var)
  #print("here_1")
  #print(bobo)
  #Process var value.
  if(is.na(var)){
    var = NaN
  }

  #Check if var is NaN.
  if(var == "NaN"){
    var = dataframe_agreggations_give_column_value_given_date(df_agg_mod,col_time,date,col_var_df_agg)
  }

  #Return.
  return(var)
}

#Defines a function that corrects missing values in a column of a dataframe by values in an aggreation df.
#dataframe_correct_column_missing_values_by_dataframe_agreggations <-function(df, date_col, col_var_df, df_agg, col_var_df_agg, replace=FALSE){
  #Obtain dfs.
#  df_mod = df
#  df_mod['order'] = rownames(df_mod)
#  order = rownames(df_mod)
#  df_agg_mod = data.frame(df_agg)
  
  #Obtain nas.
#  df_mod_no_na = data.frame(df_mod[!is.na(df_mod[,c(col_var_df)]),])
#  df_mod_na = data.frame(df_mod[is.na(df_mod[,c(col_var_df)]),])
  
  #Apply correction over rows.
#  df_mod_corrections = t(apply(df_mod_na, 1, dataframe_row_correct_column_missing_value, col_time = date_col, col_var_df = col_var_df, col_var_df_agg = col_var_df_agg, df_agg=df_agg_mod))
#  df_mod_corrections = as.data.frame(t(df_mod_corrections))
#  df_mod_corrections['order'] = df_mod_na['order']
#  order_no_na = df_mod_no_na['order']
#  df_mod_no_na = data.frame(df_mod_no_na[,c(col_var_df)])
#  names(df_mod_no_na) = "V1"
#  rownames(df_mod_no_na) = rownames(order_no_na)
#  rownames(df_mod_corrections) = df_mod_corrections[,c("order")]
#  df_mod_corrections = df_mod_corrections["V1"]
#  df_mod_corrections = rbind(df_mod_no_na,df_mod_corrections)
#  df_mod_corrections = df_mod_corrections[order,]
  
  #Append new column.
#  df_return = df
  
#  if(replace ==FALSE){
#    df_return[paste(col_var_df,'new',sep="_")] = df_mod_corrections
#  }else{
#    df_return[,c(col_var_df)] = df_mod_corrections
#  }
  
  #Return
#  return(df_return)
#}

#Defines a function that corrects missing values in a column of a dataframe by values in an aggreation df.
dataframe_correct_column_missing_values_by_dataframe_agreggations <-function(df, date_col, col_var_df, df_agg, col_var_df_agg, replace=FALSE){
  #Obtain dfs.
  df_mod = df
  df_mod['idx'] = rownames(df_mod)
  idx = rownames(df_mod)
  df_agg_mod = data.frame(df_agg)
  
  #Obtain nas.
  df_mod_no_na = data.frame(df_mod[!is.na(df_mod[,c(col_var_df)]),])
  df_mod_na = data.frame(df_mod[is.na(df_mod[,c(col_var_df)]),])
  
  #Apply correction over rows.
  df_mod_corrections = dataframe_mapping_dataframe_columns_values_by_common_column(df_mod_na, df_agg_mod, date_col, col_var_df_agg)
  df_mod_corrections[,c(col_var_df)] = NULL
  names(df_mod_corrections)[names(df_mod_corrections) == col_var_df_agg] = col_var_df
  df_mod_corrections = df_mod_corrections[,names(df_mod_no_na)]
  rownames(df_mod_corrections) = df_mod_corrections[,c('idx')]
  df_mod_corrections[,c('idx')] = NULL
  df_mod_no_na[,c('idx')] = NULL
  df_mod_corrections = rbind(df_mod_corrections, df_mod_no_na)
  df_mod_corrections = df_mod_corrections[idx,]
  df_mod_corrections = df_mod_corrections[col_var_df]
  
  #Append new column.
  df_return = df
  
  if(replace ==FALSE){
    df_return[paste(col_var_df,'new',sep="_")] = df_mod_corrections
  }else{
    df_return[,c(col_var_df)] = df_mod_corrections
  }
  
  #Return
  return(df_return)
}

#Defines a function that give a list of MinMaxScalers per variables in a dataframe.
dataframe_numeric_columns_give_list_MinMaxScalers <- function(df, cols){
  #Obtain df.
  df_mod = df
  
  #Obtain scalers.
  scalers <- foreach(i = 1:length(cols)) %dopar%{
    scaler_i = dataframe_numeric_column_give_MinMaxScaler(df_mod, cols[i])
  }
  
  #Return.
  return(scalers)
}

#Defines a function that given a set of cols and a list of scalers, scales variables in a df.
dataframe_numeric_columns_calculate_dataframe_numeric_columns_standardized <- function(df, cols, list_MinMaxScalers ){
  #Obtain df.
  df_mod = df
  
  #Scale each column.
  for (i in 1:length(cols)){
    df_mod[,c(cols[i])] = dataframe_numeric_column_calculate_dataframe_numeric_column_standardized(df_modis_ims_era5_daily, cols[i], scalers[[i]], replace=TRUE)
    
  } 
  
  #Return.
  return(df_mod)
  
}

#Defines a function that extracts dummie variables regarding on time for a dataframe.
dataframe_date_columns_calculate_dataframe_timeUnits_dummies_columns <- function(df, date_col, tUnits_cols, replace=FALSE){
  #Obtain df
  df_mod = data.frame(df)
  
  #Calculate time units columns.
  
  timeUnit_column_1 = dataframe_date_column_calculate_dataframe_timeUnit_column(df_mod, date_col, tUnits_cols[1])
  dummies = dataframe_timeUnit_column_calculate_dataframe_timeUnit_dummies_columns(timeUnit_column_1, tUnits_cols[1], FALSE)
  if(length(tUnits_cols)>1){
    for (i in 2:length(tUnits_cols)){
      timeUnit_column_i = dataframe_date_column_calculate_dataframe_timeUnit_column(df_mod, date_col, tUnits_cols[i])
      dummies_i = dataframe_timeUnit_column_calculate_dataframe_timeUnit_dummies_columns(timeUnit_column_i, tUnits_cols[i], FALSE)
      dummies = cbind(dummies,dummies_i)
    }
  }
  #Check condtion.
  if(replace==TRUE){
    df_mod = dataframe_remove_columns(df_mod, date_col)
    df_mod = cbind(df_mod,dummies)
    dummies = df_mod
  }
  #Return.
  return(dummies)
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
  f_cols = c(cols2[2], neighbors_id_col_name, time_col_name, obj_cols)
  spark_df_mod = SparkR::select(spark_df, f_cols)
  
  #Order df.
  spark_df_mod = SparkR::orderBy(spark_df_mod, cols2[2], neighbors_id_col_name)
  
  #Return df.
  return(spark_df_mod)
  
}