#
modis_data_give_sf_vector_layer_template_high_resIds_in_template_low_resIds <- function(template_low_res, template_high_res){
  
  #
  template_high_res_mod = template_high_res
  colnames(template_high_res_mod)[which(names(template_high_res_mod) == "id")] <- "id_in_high_resolution"
  
  #Obtain sp pixels/cells from vector of points grid.
  pixels = st_vector_object_give_sp_template(template_low_res)
  
  #Obtain sp points from vector of stations points.
  v_points <- as(template_high_res_mod, 'Spatial')
  
  #Obtain column giving for eact station its grid within a raster tempalte.
  id_grid = over(v_points, pixels)
  
  #Obtain df from vector representing the stations. 
  df_vector_stations_1 = st_vector_object_give_dataframe(template_high_res_mod)
  df_vector_stations_2 <- cbind(df_vector_stations_1,id_grid)
  
  
  #Reorder df columns.
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "y first")]
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "x first")]
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "id first")]
  colnames(df_vector_stations_2)[1] <- "id_in_grid"
  
  #Perform modifications.
  colnames(df_vector_stations_2)[which(names(df_vector_stations_2) == "id_in_grid")] <- "id" 
  df_vector_stations_2 = left_join(df_vector_stations_2,template_low_res, by = c("id"))
  df_vector_stations_2 = df_vector_stations_2[,c("x","y","id","id_in_high_resolution")]
  df_vector_stations_2 = st_as_sf(df_vector_stations_2,  coords = c("x", "y"))
  df_vector_stations_2 = st_set_crs(df_vector_stations_2, st_crs(template_raster_vector_points_grid))
  
  #return vector layer.
  return(df_vector_stations_2)
  
}

#
plot_feature_nearest_neighbours_tuning <- function(p_folder_results, var, coords, year, print_results=TRUE){
  
  #
  p = p_folder_results
  p = paste(p,"/",var,"_results_nearest_neighbours_",coords,"_tuning_",year,".csv", sep="")
  
  #
  results_df = read_csv(p)
  results = data.frame(results_df[,c("results_test")])
  results = results[["results_test"]]
  neighbours = (0:(length(results)-1))
  
  #
  plot(neighbours, results , type="l", col="Blue", lwd=1.5, xlab="n : # of Neighbours", ylab="RMSE(n) : Celsius degrees ", main= paste(var, " - Neighbours tuning - ",coords," - ",year,sep=""), ylim=c(0,ceiling(max(results))), xaxt = "n")
  n = which.min(results) - 1
  #print(n)
  abline(v=n, col="red")
  legend("topright", legend = paste("Optimal # of nearest neighbors : ",toString(n),sep=""), pch = "-" , col = "red")
  lbls = seq(0,(length(neighbours)-1),1)
  lbls = as.character(lbls)
  lbls = replace(lbls, lbls=="0", "Na")
  axis(1, at = 0:(length(neighbours)-1), labels=lbls)
  
  #
  if(print_results==TRUE){
    results_p = results_df[order(results_df$results_test, decreasing = FALSE), ]
    print(results_p)
  }else{
    
  }
}

#
stars_raster_object_create_plots_per_timeVariable_values_give_expression_2 <- function(list_plots, myPlotsName, nrow, variableName, titleSize, legendName){
  
  #
  myPlots = list_plots
  
  #
  exp = paste("grid.arrange(",sep="")
  
  #
  if(length(myPlots)>=1){
    exp_i = paste(exp,myPlotsName,"[[",1,"]]", sep="")
    
  }
  if(length(myPlots)>=2){
    for(i in 2:length(myPlots)){
      #
      exp_i =paste(exp_i,",",myPlotsName,"[[",i,"]]", sep="")
      
    }
  }
  
  #Intermedaite expression.
  exp_f = paste(exp_i,",",legendName,",","nrow=",nrow,",","top=textGrob(","'",variableName,"',","gp=gpar(fontsize=",titleSize,",font=8)))",sep="")
  
  #
  return(exp_f)
}

#
stars_raster_object_create_plots_per_timeVariable_values_2 <- function(raster, variable, timeVariable, israel_32636, nrow, titleSize=15, sizeTitleImages =15, sizeLegend =15){
  
  #
  #variable = names(dim(st_dimensions(raster)[3]))
  #
  israel_r = st_transform(israel_32636, st_crs(raster))
  
  #
  myplots_1 <- list()  # new empty list
  j = 1
  for (i in 1:dim(raster[,,,])[timeVariable][[1]]) {
    plot_i = ggplot() + geom_stars(data =raster[,,,i:i][israel_r]) + scale_fill_gradientn(colours = rev(rainbow(7)), na.value = NA)+ coord_equal() + facet_wrap(~time) + theme_void()+ theme(legend.title = element_text(size = sizeLegend),legend.text = element_text(size = sizeLegend), strip.text = element_text(size=sizeTitleImages))  # + coord_sf() + theme_void()  # +  scale_fill_gradient(low = "black", high = "white")
    #print(plot_i)
    myplots_1[[j]] <- plot_i  # add each plot into plot list
    j = j+1
  }
  
  #Obtain legaend.
  legend = get_legend(myplots_1[[1]])
  legendName = "legend"
  
  #Obtain expression.
  plotsName = deparse(quote(myplots_1))
  print(plotsName)
  exp = stars_raster_object_create_plots_per_timeVariable_values_give_expression_1(myplots_1, plotsName, nrow, variable, titleSize ,legendName)
  print(exp)
  
  #Delete legends.
  for(i in 1:length(myplots_1)){
    myplots_1[[i]] <- myplots_1[[i]] + theme(legend.position="none")
  }
  
  #Plot
  eval(parse(text=exp))
  
  #Return
  return(myplots_1)
  
}

#
#
read_dataframe_landsat_ST_mean <- function(p){
  
  #
  df = read_csv(p)
  df = data.frame(df)
  df[".geo"] = NULL
  df["system.index"] = NULL
  
  #
  df = df %>% mutate_at(vars(id), as.integer)
  df = df %>% mutate_at(vars(month), as.integer)
  
  #
  return(df)
  
}

#
read_csv_from_paths <- function(paths, LANDSAT=TRUE){
  
  #
  if(LANDSAT==TRUE){
    #
    df_to_return = map(paths,read_dataframe_landsat_ST_mean)
    
  }else{
    #
    df_to_return = map(paths,read_csv)
  }
  
  
  #
  df_to_return = bind_rows(df_to_return)
  df_to_return = data.frame(df_to_return)
  names(df_to_return)[names(df_to_return) == "id"] <- "id_in_high_resolution"
  
  #
  return(df_to_return)
  
}

#
modis_data_give_sf_vector_layer_template_high_resIds_in_template_low_resIds <- function(template_low_res, template_high_res){
  
  #
  template_high_res_mod = template_high_res
  colnames(template_high_res_mod)[which(names(template_high_res_mod) == "id")] <- "id_in_high_resolution"
  
  #Obtain sp pixels/cells from vector of points grid.
  pixels = st_vector_object_give_sp_template(template_low_res)
  
  #Obtain sp points from vector of stations points.
  v_points <- as(template_high_res_mod, 'Spatial')
  
  #Obtain column giving for eact station its grid within a raster tempalte.
  id_grid = over(v_points, pixels)
  
  #Obtain df from vector representing the stations.
  df_vector_stations_1 = st_vector_object_give_dataframe(template_high_res_mod)
  df_vector_stations_2 <- cbind(df_vector_stations_1,id_grid)
  
  
  #Reorder df columns.
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "y first")]
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "x first")]
  df_vector_stations_2 = df_vector_stations_2[moveme(names(df_vector_stations_2), "id first")]
  colnames(df_vector_stations_2)[1] <- "id_in_grid"
  
  #Perform modifications.
  colnames(df_vector_stations_2)[which(names(df_vector_stations_2) == "id_in_grid")] <- "id"
  df_vector_stations_2 = left_join(df_vector_stations_2,template_low_res, by = c("id"))
  df_vector_stations_2 = df_vector_stations_2[,c("x","y","id","id_in_high_resolution")]
  df_vector_stations_2 = st_as_sf(df_vector_stations_2,  coords = c("x", "y"))
  df_vector_stations_2 = st_set_crs(df_vector_stations_2, st_crs(template_high_res_mod))
  #
  #names(df_vector_stations_2)[names(df_vector_stations_2) == "id"] <- "id_in_high_resolution"
  
  #return vector layer.
  return(df_vector_stations_2)
  
}

#
dataframe_template_expand_by_dataframe_date_column <- function(df1, df2, col_in_df2){
  
  #
  vals = dataframe_column_give_unique_values(df2, col_in_df2)
  
  #Create list.
  list_df = list()
  
  #
  for(i in vals){
    
    #
    df_i = df1
    df_i[col_in_df2] = i
    
    #
    list_df = append(list_df, list(df_i))
    
  }
  
  #
  df_to_return = bind_rows(list_df)
  df_to_return = data.frame(df_to_return)
  
  #
  return(df_to_return)
  
}

#
dataframe_template_expand_by_vector_dates_and_months <- function(df1, v_dates, col_dates, col_month){
  
  #
  vals = v_dates
  
  #Create list.
  list_df = list()
  
  #
  for(i in vals){
    
    #
    print(paste("workin on date : ", i, sep=""))
    
    #
    df_i = df1
    df_i[col_dates] = i
    
    #
    m_i = year_month_give_month(dates_give_unique_year_months(c(i)))
    df_i = dataframe_subset_by_column_values(df_i, col_month, m_i)
    
    #
    list_df = append(list_df, list(df_i))
    
  }
  
  #
  print("Binding all dfs rows")
  df_to_return = bind_rows(list_df)
  df_to_return = data.frame(df_to_return)
  
  #
  return(df_to_return)
  
  
}

#
h2o_dataframe_raster_obtain_errors_in_target <- function(h2o_df, model, target_col, predictors){
  
  #
  print("v1")
  order_names_h2o_df = names(h2o_df)
  
  #
  h2o_df_mod = h2o_df
  
  #print("Starting procedure")
  #Divide spark_df on na and non-naa parts.
  h2o_df_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, TRUE)
  
  #
  h2o_df_non_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, FALSE)
  
  #Subset by predictors
  print("v2")
  cols = c(predictors, target_col)
  h2o_df_non_na_to_predict <- h2o_df_non_na[,c(cols)]
  names(h2o_df_non_na_to_predict)
  
  #Predict on non na df.
  print("v3")
  predictions =  h2o.predict(object = model, newdata = h2o_df_non_na_to_predict)
  
  #Create new_column with estimates.
  print("Filling na values")
  print("v4")
  print("v4.1")
  h2o_df_non_na[paste("predictions",target_col,sep="_")] <- predictions
  print("v4.2")
  #print(names(h2o_df_na))
  #print(order_names_h2o_df)
  #print(adasdasdaa)
  print("v4.4")
  h2o_df_non_na[paste("errors",target_col,sep="_")] <- h2o_df_non_na[target_col] -  h2o_df_non_na[paste("predictions",target_col,sep="_")]
  h2o_df_non_na <- h2o_df_non_na[,c(order_names_h2o_df,paste("predictions",target_col,sep="_"),paste("errors",target_col,sep="_"))]
  
  
  #
  h2o_df_na[paste("predictions",target_col,sep="_")] <- NaN
  h2o_df_na[paste("errors",target_col,sep="_")] <- NaN
  h2o_df_na <- h2o_df_na[,c(order_names_h2o_df,paste("predictions",target_col,sep="_"),paste("errors",target_col,sep="_"))]
  
  #
  print("Names h2o_df_na")
  print(names(h2o_df_na))
  print("Names h2o_df_non_na")
  print(names(h2o_df_non_na))
  
  #
  print("v5")
  print("Finishing procedure")
  new = h2o.rbind(h2o_df_non_na, h2o_df_na)
  
  #Return df.
  return(new)
  
}

#
list_h2o_dataframes_from_h2o_dataframe <- function(h2o_df,n){
  
  #
  n_row = dim(h2o_df)[1]
  divisions = n
  l_divisions = ceiling(n_row/divisions)
  print(n_row)
  print(divisions)
  print(l_divisions)
  
  #
  list_df = list()
  for(i in 1:divisions){
    
    #
    print(paste("Appending dataframe :", toString(i), "of :", divisions, sep =" "))
    df_i = h2o_df[(l_divisions*(i-1)+1):(l_divisions*i),]
    list_df = append(list_df,df_i)
    
  }
  
  #
  return(list_df)
  
}

#
h2o_dataframe_raster_impute_missing_values_by_slides <- function(h2o_df, model, target_col, predictors, n_slides, already_run=FALSE, saving=TRUE ,path_saving=NULL){
  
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
  ls_h2o_df_na_to_predict = list_h2o_dataframes_from_h2o_dataframe(h2o_df_na_to_predict, n_slides)
  
  if(already_run==FALSE){
    #
    print("v3")
    print(paste("Predicting slide :", toString(1),sep=" "))
    tn = Sys.time()
    predictions =  h2o.predict(object = model, newdata = ls_h2o_df_na_to_predict[[1]])
    tt = tn - Sys.time()
    print(paste("Total time training was: ", tt,sep=""))
    if(saving==TRUE){
      print("P1")
      if (file.exists(path_saving)) {
        unlink(path_saving,recursive = TRUE)
        cat("Directory has been deleted")
      }
      h2o.exportFile(predictions, path = path_saving,force = TRUE, format="parquet")
      slide = 1
      print("P2")
      saveRDS(slide, file = paste(path_saving, "_slide.RDS",sep=""))
      
    }  
    
    if(length(ls_h2o_df_na_to_predict)>1){
      
      for(i in 2:length(ls_h2o_df_na_to_predict)){
        
        print(paste("Predicting slide :", toString(i),sep=" "))
        tn = Sys.time()
        predictions_i =  h2o.predict(object = model, newdata = ls_h2o_df_na_to_predict[[i]])
        predictions = h2o.rbind(predictions, predictions_i)
        tt = tn - Sys.time()
        print(paste("Total time training was: ", tt,sep=""))
        
        if(saving==TRUE){
          
          print("P3")
          if (file.exists(path_saving)) {
            unlink(path_saving,recursive = TRUE)
            cat("Directory has been deleted")
          }
          h2o.exportFile(predictions, path = path_saving,force = TRUE, format="parquet")
          slide = i
          print("P4")
          saveRDS(slide, file = paste(path_saving, "_slide.RDS",sep=""))
          
        }        
        
      }
      
    }
    
  }else{
    
    #predictions = h2o.importFile(path = paste(path_saving,".parquet"))
    print("P5")
    predictions = h2o.importFolder(path = path_saving)
    
    print("P6")
    slide = readRDS(paste(path_saving, "_slide.RDS",sep=""))
    
    if((slide+1)<=length(ls_h2o_df_na_to_predict)){
      
      for(i in (slide+1):length(ls_h2o_df_na_to_predict)){
        
        print(paste("Predicting slide :", toString(i),sep=" "))
        tn = Sys.time()
        predictions_i =  h2o.predict(object = model, newdata = ls_h2o_df_na_to_predict[[i]])
        predictions = h2o.rbind(predictions, predictions_i)
        tt = tn - Sys.time()
        print(paste("Total time training was: ", tt,sep=""))
        
        if(saving==TRUE){
          
          print("P7")
          if (file.exists(path_saving)) {
            unlink(path_saving,recursive = TRUE)
            cat("Directory has been deleted")
          }
          h2o.exportFile(predictions, path = path_saving,force = TRUE, format="parquet")
          slide = i
          print("P8")
          saveRDS(slide, file = paste(path_saving, "_slide.RDS",sep=""))
          
        }        
        
      }
      
    }
    
  }
  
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
h2o_dataframe_raster_calculate_target_in_high_resolution_model <- function(h2o_df, target_col, prediction_target_col ,errors_column){
  
  #
  h2o_df_mod = h2o_df
  
  #
  h2o_df_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, TRUE)
  orders_cols = names(h2o_df_na)
  h2o_df_non_na = h2o_dataframe_subset_by_column_nan_values(h2o_df_mod, target_col, FALSE)
  
  #Treat na dataframe.
  h2o_df_na[target_col] = NULL
  h2o_df_na[target_col] = h2o_df_na[prediction_target_col] + h2o_df_na[errors_column]
  h2o_df_na = h2o_df_na[, orders_cols]
  
  #
  h2o_df_mod_final = h2o.rbind(h2o_df_na, h2o_df_non_na)
  
  #
  return(h2o_df_mod_final)
  
}


#
correct_dfs_vector_layer_israel_stations_in_years_2004_2018 <- function(paths){
  
  #
  for(i in paths){
    
    #
    print(paste("working on dataframe in path :", i, sep=""))
    df_i = data.frame(read_csv(i))
    df_i[,c("id")] = as.integer(df_i[,c("id")])
    df_i[,c("stationId")] = as.integer(df_i[,c("stationId")])
    
    
    print("Before correction")
    df_i_info = dataframe_give_info(df_i)
    print(df_i_info)
    
    ids_df_i = dataframe_column_give_unique_values(df_i, "id")
    columns = c("id","stationId") 
    new_df_i = data.frame(matrix(nrow = 0, ncol = length(columns))) 
    colnames(new_df_i) = columns
    new_df_i[,c("id")] = as.integer(new_df_i[,c("id")])
    new_df_i[,c("stationId")] = as.integer(new_df_i[,c("stationId")])
    
    for(j in ids_df_i){
      
      #
      new_df_i_j = dataframe_subset_by_column_values(df_i, "id", j)
      new_df_i_j = new_df_i_j[1:1,]
      new_df_i_j[,c("id")] = as.integer(new_df_i_j[,c("id")])
      new_df_i_j[,c("stationId")] = as.integer(new_df_i_j[,c("stationId")])
      
      #
      new_df_i = rbind(new_df_i, new_df_i_j)
      
    }
    
    #
    path_new_df_i = paste(substr(i, 1, nchar(i)-4),"_corrected" ,sep="")
    print("-----------------------------------------------------------------------------------")
    print("-----------------------------------------------------------------------------------")
    print("after correction")
    new_df_i_info = dataframe_give_info(new_df_i)
    print(new_df_i_info)
    
    write_csv(new_df_i, path_new_df_i)
    
  }
  
}

#
write_df_vector_layer_israel_stations_in_years_2004_2018 <- function(path_ims_data_bin_folder, path_ims_metadata, israel_32636,  years, temp, resolution){
  
  #
  print("1")
  path_ims_data = path_ims_data_bin_folder
  path_ims_metadata = path_ims_metadata
  stationId = as.integer(c(60,263,275, 264))
  latitude = c(31.262218, 32.5564,32.1300, 32.6036)
  longitude = c(34.8045,35.0725,34.8324, 35.3174)
  df_stations_missed_metadata = data.frame(stationId, latitude, longitude)
  df_ims_data_2004_2018 = read_csv_dataframes_from_ims_folder_bin_folder(path_ims_data, path_ims_metadata, df_stations_missed_metadata)
  df_ims_data_2004_2018_years = dataframe_date_column_calculate_dataframe_timeUnit_column(df_ims_data_2004_2018, "period", "year", TRUE)
  
  
  #Do process per selected years.
  print("2")
  for(i in years){
    
    #
    print("2.1")
    df_ims_data_2004_2018_year = dataframe_subset_by_column_values(df_ims_data_2004_2018_years, "year" ,c(toString(i)))
    df_ims_data_2004_2018_year["year"] = NULL
    df = df_ims_data_2004_2018_year
    
    #
    print("2.2")
    stations_working = dataframe_ims_give_currently_working_stations(df, "TD", "mean2")
    
    #
    print("2.3")
    df_israel_stations = dataframe_subset_by_column_values(df, "stationId", stations_working)
    
    #
    print("2.4")
    temp_israel_stations = ims_data_give_template(df_israel_stations, st_crs(temp))
    vector_layer_israel_stations = modis_data_give_sf_vector_layer_israel_stations(temp, temp_israel_stations)
    df_vector_layer_israel_stations = vector_layer_israel_stations
    df_vector_layer_israel_stations$geometry <- NULL
    
    #
    print("2.5")
    p_df_vector_layer_israel_stations = paste("/media/qnap/Projects/P071.Juan_David.IL.TA/Data/dataframes/df_vector_layer_israel_stations_in_",resolution,"_grid_",toString(i),".csv",sep = "")
    print(paste("writting df_vector_layer_israel_stations_", resolution, "_", toString(i), sep=""))
    print("Number of stations working: ")
    print(dim(df_vector_layer_israel_stations)[1])
    write_csv(df_vector_layer_israel_stations, p_df_vector_layer_israel_stations)
    
  }
  
}

#
return_vars_TD_to_delete_for_training <- function(y){
  
  vars = c()
  if(y=="TD_mean2"){
    
    vars = c("TD_min2", "TD_max2")
  }else if(y=="TD_min2"){
    vars = c("TD_max2")
    
  }else{
    vars = c("TD_min2")
  }
  
  return(vars)
  
}

#
return_vars_LST_to_delete_for_training <- function(y){
  
  vars = c()
  if(y=="TD_mean2"){
    
    vars = c("LST_Day_1km_aqua")
  }else if(y=="TD_min2"){
    vars = c("LST_Day_1km_aqua")
    
  }else{
    vars = c()
  }
  
  return(vars)
  
}

#
adjusting_dataframe_stars_raster_object_for_plotting_cropping_for_israel <- function(df, israel_32636, sf_r_temp_assocaited_wih_df){
  
  #
  print("R1")
  israel_sinusoidal = st_transform(israel_32636, st_crs(sf_r_temp_assocaited_wih_df))
  bbox_israel_sinusoidal = st_bbox(israel_sinusoidal)
  sf_r_temp_assocaited_wih_df = st_crop(sf_r_temp_assocaited_wih_df, bbox_israel_sinusoidal)
  print("R2")
  
  #
  print("R3")
  df_sf_r_temp_assocaited_wih_df = data.frame(st_drop_geometry(sf_r_temp_assocaited_wih_df))
  print("R3.2")
  print(head(df_sf_r_temp_assocaited_wih_df))
  ids = dataframe_column_give_unique_values(df_sf_r_temp_assocaited_wih_df, "id")
  
  #
  print("R4")
  df_mod = dataframe_subset_by_column_values(df, "id", ids)
  
  #
  print("R5")
  return(df_mod)
  
}

#
modis_data_confirm_completeness_Inyear <- function(path_modis_data_postprocessed_year, r_temp){
  
  #Load df template
  df_r_temp = stars_raster_object_give_dataframe(r_temp)
  
  #
  ym = folder_give_files(path_modis_data_postprocessed_year)
  
  #
  c_files_with_errors = c()
  for(i in ym){
    
    path_files_ym = paste(path_modis_data_postprocessed_year, i, sep="/")
    paths_files_ym = paste(path_files_ym, folder_give_files(path_files_ym), sep="/")
    
    #Check size
    for(j in paths_files_ym){
      df_j = read_csv(j)
      df_j = data.frame(df_j)
      
      if(nrow(df_r_temp)==nrow(df_j)){
      }
      else{
        c_files_with_errors = c(c_files_with_errors, j)
        print(paste("This file does not contain the size of the initial template: ",j, sep=""))
        print(paste("Size of the initial template: is : ", toString(nrow(df_r_temp)), sep=""))
        
      }
      
    }
  }
  
  return(c_files_with_errors)
}


#
adjusting_dataframe_stars_raster_object_for_plotting <- function(df, df_associated_template, crop_by_israel=FALSE, israel_32636=NULL, sf_r_temp_assocaited_wih_df= NULL){
  
  #
  df_mod <- df %>% mutate(time = as.character(time))
  
  #
  df_mod_new = dataframe_template_expand_by_dataframe_date_column(df_associated_template, df_mod, "time")
  
  #
  df_mod_cols_names = names(df_mod)
  if("x" %in% df_mod_cols_names){
    df_mod["x"] = NULL
  }
  if("x" %in% df_mod_cols_names){
    df_mod["y"] = NULL
  }
  
  #
  df_mod_new = dataframe_left_join_dataframe_by_identifier_columns(df_mod_new, df_mod, c("id", "time"), c("id", "time"))
  
  #
  if(crop_by_israel==TRUE){
    
    #
    df_mod_new = adjusting_dataframe_stars_raster_object_for_plotting_cropping_for_israel(df_mod_new, israel_32636, sf_r_temp_assocaited_wih_df)
    
    return(df_mod_new)
  }else{
    
    #e
    return(df_mod_new)
  }
}

#
substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}

#
correct_modis_data_file_with_sizeError <- function(file, r_temp){
  
  #Adjust template.
  df_temp_initial = stars_raster_object_give_dataframe(r_temp)
  df_temp = df_temp_initial
  
  #Process date.
  date = substrRight(file, 14)
  date = substr(date, 1, 10)
  print(date)
  
  #
  df_temp["time"] = date
  df_temp_initial[, c("r_multiband_temp.tif")] = NULL
  df_temp[, c("r_multiband_temp.tif")] = NULL
  df_temp[, c("x")] = NULL
  df_temp[, c("y")] = NULL
  
  #Read file.
  df_file = data.frame(read_csv(file))
  df_file[,c("id")] = as.integer(df_file[,c("id")])
  
  #Perform joins.
  df_temp_mod = dataframe_left_join_dataframe_by_identifier_columns(df_temp, df_file, c("id","time"),c("id","time"))
  ordercols = names(df_file)
  df_temp_mod[, c("x")] = NULL
  df_temp_mod[, c("y")] = NULL
  df_temp_mod = dataframe_left_join_dataframe_by_identifier_columns(df_temp_mod, df_temp_initial, c("id"),c("id"))
  df_temp_mod = df_temp_mod[,ordercols]
  
  #Correct file
  write_csv(df_temp_mod, file)
  
  #
  return(df_temp_mod)
}

#
modis_data_confirm_completeness_Inyear_numFiles <- function(path_modis_data_postprocessed_year){
  
  #
  ym = folder_give_files(path_modis_data_postprocessed_year)
  
  #
  c_months_imcomplete = c()
  files_in_months_incomplete = c()
  for(i in ym){
    
    #
    path_files_ym = paste(path_modis_data_postprocessed_year, i, sep="/")
    paths_files_ym = paste(path_files_ym, folder_give_files(path_files_ym), sep="/")
    
    #
    month_i = year_month_give_month(i)
    #Check size.
    if(nchar(month_i)==1){
      month_i_mod = paste("0", month_i, sep="")
    }else{
      month_i_mod = month_i
    }
    
    #
    days_in_month_i = month_give_number_of_days(month_i_mod)
    days_in_month_i = as.integer(days_in_month_i)
    
    #
    days_in_folder = as.integer(length(paths_files_ym))
    
    #
    if((days_in_month_i==days_in_folder)==FALSE){
      c_months_imcomplete = c(c_months_imcomplete,i)
      files_in_months_incomplete = c(files_in_months_incomplete, paths_files_ym)
      print(paste("Days that have to be in the month: ", days_in_month_i, sep=""))
      print(paste("Days that are found in the month: ", days_in_folder, sep=""))
      
    }
    
  }
  
  list_return = list()
  list_return[[1]] = c_months_imcomplete
  list_return[[2]] = files_in_months_incomplete
  
  #
  return(list_return)
}

#
modis_data_correct_files_without_completenss_Inyear <- function(files, r_temp){
  
  #
  for(i in files){
    
    #
    print(paste("Correcting file : ", i,sep=""))
    correct_modis_data_file_with_sizeError(i, r_temp)
    
  }
  
}

#
write_df_landsat_ST_mean2_2004_2022_israel_expanded_along_years <- function(df, years, path_save, df_name){
  
  #
  df_mod = df
  
  #
  for(i in years){
    
    #
    new_dates_i = as.character(seq(as.Date(paste(toString(i),"-1-1",sep="")), as.Date(paste(toString(i),"-12-31",sep="")), by = "days"))
    
    #
    df_mod_i = dataframe_template_expand_by_vector_dates_and_months(df_mod, new_dates_i, "time", "month")
    
    #
    df_mod_i_info = dataframe_give_info(df_mod_i)
    df_mod_i_info
    print(df_mod_i_info)
    
    #
    path_save_i = paste(path_save, paste(df_name,"_",toString(i),".csv",sep=""), sep = "/")
    
    #
    print("Writting file :")
    print(path_save_i)
    write_csv(df_mod_i, path_save_i)
    
    
    print("Finishin Writting file")
    print("----------------------")
    print("----------------------")
    print("----------------------")
  }
  
}


dataframe_subset_by_column_nan_values <- function(df, df_col, by_na =TRUE){
  
  #
  df_mod = df
  
  if(by_na==TRUE){
    
    df_mod <- df_mod[is.na(df_mod[,c(df_col)]),]
    
    
  }else{
    df_mod <- df_mod[!is.na(df_mod[,c(df_col)]),]
    
  }
  
  #
  return(df_mod)
  
}

#
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template <- function(df_1, df_2, colsDims){
  
  #
  distance_matrix = dataframe_template_calculate_dataframe_distance_from_dataframe_template(df_1, df_2, colsDims)
  
  #
  melted_distance_matrix = melt(distance_matrix, na.rm = FALSE, id="id")
  names(melted_distance_matrix) = c("id", "neighbor_id", "di")
  melted_distance_matrix$neighbor_id = as.integer(as.character(melted_distance_matrix$neighbor_id))
  melted_distance_matrix["di^2"] = melted_distance_matrix["di"]**2
  melted_distance_matrix["1/di^2"] = 1/melted_distance_matrix["di^2"]
  melted_distance_matrix_agg = dataframe_aggregate_by_columns_and_function(melted_distance_matrix, c("id"), "1/di^2", "sum")
  melted_distance_matrix_2 = dataframe_left_join_dataframe_by_identifier_columns(melted_distance_matrix, melted_distance_matrix_agg, c("id"), c("id"))
  names_melted_distance_matrix_2 = c("id", "neighbor_id", "di", "di^2", "1/di^2", "1/di^2_sum")
  melted_distance_matrix_2 = melted_distance_matrix_2[, names_melted_distance_matrix_2]
  melted_distance_matrix_2["wi"] = melted_distance_matrix_2["1/di^2"]/melted_distance_matrix_2["1/di^2_sum"]
  
  #
  melted_distance_matrix = melted_distance_matrix_2
  return(melted_distance_matrix)
  
}

#
#Modifications
#spark_dataframe_k_nearest_neighbors_agreggations_v3_from_spark_dataframe_k_nearest_neighbors_IDW <- function(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols, spark_melted_distance_matrix){
  
  #Obtain aggregations v2.
#  spark_df_nn_mod = spark_dataframe_k_nearest_neighbors_agreggations_v2_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2)
  
  #Perform left join.
#  spark_df = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_nn_mod, spark_df_r, c(cols1[2], cols1[1]), c(cols2[2], cols2[1]))
#  id = cols2[2]
#  id_name = paste(id,"_x", sep="")
#  spark_df = withColumnRenamed(spark_df, id_name,id)
  #print(schema(spark_df))
#  f_cols = c(cols2[2], neighbors_id_col_name, time_col_name, obj_cols)
  #print(f_cols)
  #print(asdasd)
#  spark_df_mod = SparkR::select(spark_df, f_cols)
  #Order df.
#  spark_df_mod = SparkR::orderBy(spark_df_mod, cols2[2], neighbors_id_col_name)
  
  #Return df.
#  SparkR::clearCache()
  
  
  #Part 2 - Obtaining objective variable weghts.
#  spark_df_mod = spark_dataframe_get_columns_from_spark_dataframe(spark_df_mod, spark_melted_distance_matrix, c("id", "neighbor_id"), c("wi"))
  
  #
#  objCol1 = obj_cols[1]
#  exp = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression(c(objCol1,"wi"), "*")#
  
  #
#  objCol1_idw = paste(obj_cols[1], "_idw", sep="")
#  spark_df_mod = SparkR::withColumn(spark_df_mod, objCol1_idw, eval(parse(text=exp)))
  
  #
#  return(spark_df_mod)
  
#}

#
spark_dataframe_select_columns <- function(df, cols){
  
  #
  df_mod = df
  #
  df_name = "df_mod"
  exp_init = paste("SparkR::select(",df_name,",",sep="")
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
#ACTUAL WORK SALSA
#Modifications
spark_dataframe_k_nearest_neighbors_agreggations_v3_from_spark_dataframe_k_nearest_neighbors_IDW <- function(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols, spark_melted_distance_matrix){
  
  #
  #spark_df_nn =spark_df_nn
  #spark_df_r = spark_df_lst_modis
  #time_col_name = "time"
  #neighbors_id_col_name =  "neighbor_id"
  #cols1 = c("time", "neighbor_id")
  #cols2 = c("time", "id")
  #obj_cols = c("LST_mean2")
  #spark_melted_distance_matrix = spark_melted_distance_matrix
  
  #Obtain aggregations v2.
  spark_df_nn_mod = spark_dataframe_k_nearest_neighbors_agreggations_v2_from_spark_dataframe_k_nearest_neighbors(spark_df_nn, spark_df_r, time_col_name, neighbors_id_col_name, cols1, cols2)
  #showDF(spark_df_nn_mod)
  
  #Perform left join.
  spark_df = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_nn_mod, spark_df_r, c(cols1[2], cols1[1]), c(cols2[2], cols2[1]))
  #showDF(spark_df)
  id = cols2[2]
  id_name = paste(id,"_x", sep="")
  spark_df = withColumnRenamed(spark_df, id_name,id)
  #print(schema(spark_df))
  f_cols = c(cols2[2], neighbors_id_col_name, time_col_name, obj_cols)
  #print(f_cols)
  #print(asdasd)
  spark_df_mod = SparkR::select(spark_df, f_cols)
  #showDF(spark_df_mod)
  
  #Order df.
  spark_df_mod = SparkR::orderBy(spark_df_mod, cols2[2], neighbors_id_col_name)
  #showDF(spark_df_mod)
  
  #Return df.
  SparkR::clearCache()
  
  #Guarantee non null values in df>
  #Agg1.
  spark_df_agg_1 = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c("id", "time"), obj_cols[1], "mean2")
  #showDF(spark_df_agg_1)
  
  #Agg2.
  spark_df_agg_2 = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c("time"), obj_cols[1], "mean2")
  #showDF(spark_df_agg_2)
  
  #Agg3.
  spark_df_agg_3 = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c("id"), obj_cols[1], "mean2")
  #showDF(spark_df_agg_3)
  
  #Correct missing values>
  print("Starting cal aggregations to impute in IDW 1")
  spark_df_mod = spark_dataframe_correct_column_missing_values_by_spark_dataframe_aggregations(spark_df_mod, spark_df_agg_1, c("id", "time"), c("id", "time"), obj_cols[1])
  print("Starting cal aggregations to impute in IDW 2")
  spark_df_mod = spark_dataframe_correct_column_missing_values_by_spark_dataframe_aggregations(spark_df_mod, spark_df_agg_2, c("time"), c("time"), obj_cols[1])
  print("Starting cal aggregations to impute in IDW 3")
  spark_df_mod = spark_dataframe_correct_column_missing_values_by_spark_dataframe_aggregations(spark_df_mod, spark_df_agg_3, c("id"), c("id"), obj_cols[1])
  print("Finish cal aggregations to impute in IDW")
  
  #spark_df_mod_info = spark_dataframe_give_info(spark_df_mod)
  #showDF(spark_df_mod_info)
  
  #Part 2 - Obtaining objective variable weghts.
  #print("To correct 2")
  #print(spark_df_mod)
  #print(spark_melted_distance_matrix)
  spark_melted_distance_matrix = spark_dataframe_from_dataframe(spark_melted_distance_matrix, "spark_melted_distance_matrix")
  spark_df_mod = spark_dataframe_get_columns_from_spark_dataframe(spark_df_mod, spark_melted_distance_matrix, c("id", "neighbor_id"), c("wi"))
  #print("To correct 2")
  #print(asdasd)
  #
  objCol1 = obj_cols[1]
  exp = spark_dataframe_arithmetic_column_from_spark_dataframe_columns_give_expression(c(objCol1,"wi"), "*")#
  
  #
  objCol1_idw = paste(obj_cols[1], "_idw", sep="")
  spark_df_mod = SparkR::withColumn(spark_df_mod, objCol1_idw, eval(parse(text=exp)))
  
  
  #Correct missing values
  #print("V1")
  #spark_df_mod_agg_spark_df = spark_dataframe_aggregate_by_columns_and_function(spark_df_mod, c(cols2[2], time_col_name) ,objCol1, "mean2")
  #print("V2")
  
  #spark_df_mod = spark_dataframe_correct_column_missing_values_by_spark_dataframe_daily_aggregations(spark_df_mod, time_col_name, objCol1_idw, spark_df_mod_agg_spark_df, names(spark_df_mod_agg_spark_df)[3], TRUE)
  
  #
  return(spark_df_mod)
  
}

#
spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_IDW <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun, spark_melted_distance_matrix){
  
  #
  fun1 = fun
  
  #
  #spark_df_nn = spark_df_nn
  #spark_df_r_multi = spark_df_lst_modis
  #cols1 = c("time", "neighbor_id")
  #cols2 = c("time", "id")
  #cols_obj = c("LST_mean2")
  #agg_cols = c("id", "time")
  #feature_name = ""
  fun = "sum2"
  #spark_melted_distance_matrix = spark_melted_distance_matrix
  
  #Obtain aggregations v3.
  print("Working on aggregations per neighbors")
  
  df_nn_aggregations = spark_dataframe_k_nearest_neighbors_agreggations_v3_from_spark_dataframe_k_nearest_neighbors_IDW(spark_df_nn, spark_df_r_multi, cols1[1], cols1[2], cols1, cols2, cols_obj, spark_melted_distance_matrix)
  
  print("V1")
  
  cols_obj[1] = paste(cols_obj[1], "_idw", sep="")
  df_nn_aggregations = spark_dataframe_select_columns(df_nn_aggregations, c("id", "time", cols_obj[1]))
  print("V2")
  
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
  
  #Replace val in column.
  name0 = names(df_agg)[3]
  new_name = gsub("sum2", fun1, name0)
  df_agg = SparkR::withColumnRenamed(df_agg, name0,new_name)
  
  #
  return(df_agg)
}

#
spark_dataframe_correct_column_missing_values_by_spark_dataframe_aggregations <- function(spark_df_1, spark_df_agg, ColsDf1, ColsDf_agg, ObjCol){
  
  #
  names_df1 = names(spark_df_1)
  
  #Col qggregqtions.
  col_agg = setdiff(names(spark_df_agg), ColsDf_agg)
  
  #Obtain na and non na parts in spark_df.
  print("V1_Hola")
  spark_df_na = spark_dataframe_subset_by_column_nan_values(spark_df_1, ObjCol, TRUE)
  spark_df_non_na = spark_dataframe_subset_by_column_nan_values(spark_df_1, ObjCol, FALSE)
  
  #Correct missing values in na part.
  print("V2_Hola")
  spark_df_na = spark_dataframe_left_join_spark_dataframe_by_identifier_columns(spark_df_na, spark_df_agg, ColsDf1, ColsDf_agg)
  spark_df_na = SparkR::drop(spark_df_na, ObjCol)
  spark_df_na = SparkR::withColumnRenamed(spark_df_na, col_agg, ObjCol)
  spark_df_na = SparkR::select(spark_df_na, names_df1) 
  
  print("V3_Hola")
  spark_df_mod = SparkR::union(spark_df_na, spark_df_non_na)
  
  #
  return(spark_df_mod)
}

#
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5_IDW <- function(spark_df_nn, cols1, cols2, cols_obj, agg_cols, feature_name, fun, dataset,files, path_write, path_data, g=NULL, part_i=NULL, spark_melted_distance_matrix){
  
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
    spark_df_i = spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_IDW(spark_df_nn, df_i, cols1, cols2, cols_obj, agg_cols, feature_name, fun, spark_melted_distance_matrix)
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
write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_v5_IDW <- function(spark_df_nn, spark_df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, fun,dataset, path_to_data, path_folder, year_months=NULL, g=NULL, part_i =NULL, year_to_write, spark_melted_distance_matrix){
  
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
  subfolder_name_2 = paste(variable_of_treatment,"neighbors",n_neighbors,fun, feature_name,"IDW", sep="_")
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
    
    #
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_month_v5_IDW(spark_df_nn, cols1, cols2, cols_obj, agg_cols, feature_name, fun, dataset ,files_month_i, path_to_write_feature_i, path_postprocessed_year_month_i, g, part_i, spark_melted_distance_matrix)
    
    #Printing process.
    rm(files_month_i)
    rm(spark_df_r_multi_dates_i)
    print(paste("Finish work on period ", year_months_v2[i], sep=""))
  }
  
}

#
write_spark_dataframes_features_to_k_neighbours_year_on_disk_IDW <- function(spark_df, variable_in_spark_df, dataset_in_folder ,k, year, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, starting_neighbour, spark_melted_distance_matrix){
  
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
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_v5_IDW(spark_df_knn_mod, spark_df, c("time", "neighbor_id"), c("time", "id"), c(variable_in_spark_df), c("time", "id"), dimensions,"mean2", dataset_in_folder, path_data, path_data_k_nearest_neighbors, year_months = NULL, g=31, part_i =1, year,  spark_melted_distance_matrix)
    
  }
}

#
write_spark_dataframes_features_to_k_neighbours_along_years_on_disk_IDW <- function(path_data_dataset_postprocessed, variable_in_spark_df, dataset_in_folder ,k, years, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour){
  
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
    write_spark_dataframes_features_to_k_neighbours_year_on_disk_IDW(df_i, variable_in_spark_df, dataset_in_folder ,k, i, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour, spark_melted_distance_matrix)
    
    #
    rm(df_i)
  }
  
}









dataframe_template_calculate_dataframe_distance_from_dataframe_template_v_3 <- function(df1, df2, vars, n_rows=NULL){
  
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
  df = dataframe_template_calculate_dataframe_distance_from_dataframe_template_v_2(ls_df1, ls_df1_idx, df2, vars)
  
  #Return.
  return(df)
  
}


#
dataframe_template_calculate_dataframe_distance_from_dataframe_template_v_2 <- function(ls_df1, idx_ls_df1, df2, vars){
  #Create folder for session values.
  folder_name = "df_dm_calculation"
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
  print("Starting distance matrix calculation")
  print(paste("There are ",length(ls_df1)," slices",sep=""))
  
  ls_r_new <- foreach(i = 1:length(ls_df1)) %do%{
    print(paste("Working on slice ",idx_ls_df1[i],sep=""))
    df_dm_i = dataframe_template_calculate_dataframe_distance_from_dataframe_template(ls_df1[[i]], df2, vars)
    
    #write on disk.
    path = paste(paste("./",folder_name,sep=""),"/","dm_",idx_ls_df1[i],".csv",sep="")
    write.csv(df_dm_i,path, row.names = FALSE)
    
    #remove file.
    rm(df_dm_i)
    
    finish = paste("yes_",i,sep="")
  }
  
  rm(ls_r_new)
  
  #Load all csvs.
  files = folder_give_files(paste("./",folder_name,sep=""))
  paths = paste("./",folder_name,"/",files,sep="")
  
  #read df.
  df = ldply(paths, read.csv, header = TRUE)
  cols_names = seq(1, ncol(df)-1, 1)
  cols_names = as.character(cols_names)
  cols_names = c("id", cols_names)
  names(df) = cols_names
  
  #Remove files in folder.
  v = idx_ls_df1[length(idx_ls_df1)]
  last_file = paste("./",folder_name,"/","dm_",v,".csv",sep="")
  
  if(file.exists(last_file)){
    folder_delete_content(paste("./",folder_name,sep=""))
  }
  
  #Print process status.
  print("Finish dm calculation")
  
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
    #unlink(paste(".//",folder_name,sep=""), recursive = TRUE)
    
    #Create folder
    #tryCatch({
    #  dir.create(paste(".//",folder_name,sep=""),)
    #},
    #error = function(e){
    
    #}
    #)
  }
  
  #Write subparts to disk.
  #Print process.
  print("Starting knn calculation")
  print(paste("There are ",length(ls_df1)," slices",sep=""))
  
  ls_r_new <- foreach(i = 1:length(ls_df1)) %do%{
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

#Add distance to neighbors.
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template <- function(df_1, df_2, colsDims){
  
  #
  distance_matrix = dataframe_template_calculate_dataframe_distance_from_dataframe_template(df_1, df_2, colsDims)
  
  #
  melted_distance_matrix = distance_matrix %>% pivot_longer(!id, names_to="Name", values_to="value")
  names(melted_distance_matrix) = c("id", "neighbor_id", "di")
  melted_distance_matrix$neighbor_id = as.integer(as.character(melted_distance_matrix$neighbor_id))
  
  melted_distance_matrix = as.data.frame(melted_distance_matrix)
  
  #
  return(melted_distance_matrix)
  
}

#
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_v_2 <- function(ls_df1, idx_ls_df1, df2, vars){
  #Create folder for session values.
  folder_name = "df_dm_melted_calculation"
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
  print("Starting distance matrix melted calculation")
  print(paste("There are ",length(ls_df1)," slices",sep=""))
  
  ls_r_new <- foreach(i = 1:length(ls_df1)) %do%{
    print(paste("Working on slice ",idx_ls_df1[i],sep=""))
    
    #print("Error here")
    #print("df1")
    #print(head(ls_df1[[i]]))
    #print(dim(ls_df1[[i]]))
    
    #print("df2")
    #print(head(df2[[i]]))
    #print(dim(df2[[i]]))
    
    df_dm_melted_i = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template(ls_df1[[i]], df2, vars)
    #print(i)
    #print(head(df_dm_melted_i))
    #print(dim(df_dm_melted_i))
    
    #write on disk.
    path = paste(paste("./",folder_name,sep=""),"/","dm_melted",idx_ls_df1[i],".csv",sep="")
    write.csv(df_dm_melted_i,path, row.names = FALSE)
    
    #remove file.
    rm(df_dm_melted_i)
    
    finish = paste("yes_",i,sep="")
  }
  #print(qsdqsdsqdq)
  
  rm(ls_r_new)
  
  #Load all csvs.
  files = folder_give_files(paste("./",folder_name,sep=""))
  paths = paste("./",folder_name,"/",files,sep="")
  
  #read df.
  df = ldply(paths, read.csv, header = TRUE)
  print("Final df")
  #print(head(df))
  #print(dim(df))
  
  #Remove files in folder.
  v = idx_ls_df1[length(idx_ls_df1)]
  last_file = paste("./",folder_name,"/","dm_melted_",v,".csv",sep="")
  
  if(file.exists(last_file)){
    folder_delete_content(paste("./",folder_name,sep=""))
  }
  
  #Print process status.
  print("Finish dm_melted calculation")
  
  #Return df.
  return(df)
}

#
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_v_3 <- function(df1, df2, vars, n_rows=NULL){
  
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
  df = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_v_2(ls_df1, ls_df1_idx, df2, vars)
  
  #Return.
  return(df)
  
}

#
dataframe_K_nearest_neighbors_give_dataframe_k_nearest_neighbors_plot_from_dataframe_raster_object_and_dataframes_templates <- function(df_nn, cols_df_nn, df_r, df_stations_temp, col_id_df_station_temp ,df_r_temp, crs_df_r, obj_type_col ,stations_fil = c()){
  
  #
  #df_nn = df_nn
  #cols_df_nn = c("id","neighbors_id")
  #df_r = subset_5_densite_pop_1km
  #df_stations_temp = subset_5_densite_pop_1km
  #col_id_df_station_temp = "id"
  #df_r_temp = subset_5_densite_pop_1km
  #crs_df_r = st_crs(sf_subset_5_densite_pop_1km)
  #obj_type_col = "type"
  #stations_fil = ids
  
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
  df_nn_plot = dataframe_mapping_dataframe_columns_values_by_common_column(colors_neighbors,df_r_temp,"id", c("x","y"))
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



####------------------------MARION METHODO ----------------------------------------------
####------------------------------------------------------------------------------------------
####------------------------------------------------------------------------------------------
####------------------------------------------------------------------------------------------
####------------------------------------------------------------------------------------------

#
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized <- function(df_nn, df_data, vars, path_save){
  
  #
  #df_nn = df_nn_trial_n 
  #df_data = subset_5_densite_pop_1km
  #head(df_nn)
  #vars = c("x", "y")
  #path = p
  
  #
  first_row = rownames(df_nn)[1]
  first_row = as.numeric(first_row)
  #print(first_row)
  last_row = rownames(df_nn)[length(rownames(df_nn))]
  last_row =  as.numeric(last_row)
  #print(last_row)
  #print(qsdqsdqd)
  
  #
  b = first_row
  
  #df initial.
  print(paste("iteration ",b," of ", last_row, sep=""))
  
  #
  id_i = df_nn[1:1,][, c("id")]
  df_i = dataframe_subset_by_column_values(df_data, "id", id_i)
  
  #
  neighbors_i = unlist(df_nn[1:1,][, names(df_nn[1:1,])[2:length(names(df_nn[1:1,]))]],use.names=FALSE)
  df_j = dataframe_subset_by_column_values(df_data, "id", neighbors_i)
  
  #
  df_dm = dataframe_template_calculate_dataframe_distance_from_dataframe_template(df_i, df_j, c("x", "y"))
  
  #
  df_mdm = df_dm %>% pivot_longer(!id, names_to="Name", values_to="value")
  names(df_mdm) = c("id", "neighbor_id", "di")
  df_mdm$neighbor_id = as.integer(as.character(df_mdm$neighbor_id))
  df_mdm = as.data.frame(df_mdm)
  
  #Iterations.
  for(i in 2:nrow(df_nn)){
    
    #
    print(paste("iteration ",i+b-1," of ", last_row, sep=""))
    
    #
    id_i = df_nn[i:i,][, c("id")]
    df_i = dataframe_subset_by_column_values(df_data, "id", id_i)
    
    #
    neighbors_i = x = unlist(df_nn[i:i,][, names(df_nn[i:i,])[2:length(names(df_nn[i:i,]))]],use.names=FALSE)
    df_j = dataframe_subset_by_column_values(df_data, "id", neighbors_i)
    
    #
    df_dm_i = dataframe_template_calculate_dataframe_distance_from_dataframe_template(df_i, df_j, c("x", "y"))
    
    #
    df_mdm_i = df_dm_i %>% pivot_longer(!id, names_to="Name", values_to="value")
    names(df_mdm_i) = c("id", "neighbor_id", "di")
    df_mdm_i$neighbor_id = as.integer(as.character(df_mdm_i$neighbor_id))
    df_mdm_i = as.data.frame(df_mdm_i)
    
    #
    df_mdm = rbind(df_mdm, df_mdm_i)
    rm(df_mdm_i)
    
  }
  
  #
  path_to_write = paste(path_save,"/", "df_mdm_from_",first_row,"_to_",last_row,".csv", sep="")
  print(paste("Writing file :", path_to_write, sep=""))
  write_csv(df_mdm, path_to_write, append = FALSE)
  rm(df_mdm)
  
  #
  df_mdm = read.csv(path_to_write) 
  return(df_mdm)
  
}

#
dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2 <- function(df_nn, df_data, vars, path, k, n_partitions_df_nn = 20, obtain_weights=TRUE){
  
  #Create folder give path.
  if(!file.exists(path)){
    tryCatch({
      dir.create(path, recursive = TRUE)
    },
    error = function(e){
      
    }
    )
  }else{
    
  }
  
  #Calculation of melted distance matrix.
  print("Starting")
  k = k
  df_nn_k = df_nn[, 1:(1+k)]
  #df_nn_k = df_nn_k[1:1000,]
  ls_df_nn_trial = list_dataframes_from_dataframe(df_nn_k, n_partitions_df_nn)
  length(ls_df_nn_trial)
  p = path
  print(head(df_nn_k))
  print(dim(df_nn_k))
  
  #Read saved files.
  print("Reading files from iterations")
  folder_delete_files(p)
  
  print("Iterations to write df_dmm")
  for(i in 1:length(ls_df_nn_trial)){
    iteration_i = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized(ls_df_nn_trial[[i]], df_data, vars, p)
  }
  
  #Read saved files.
  print("Reading files from iterations")
  files = folder_give_files(p)
  paths = paste(p, files, sep="/")
  
  #read df.
  df = ldply(paths, read.csv, header = TRUE)
  
  print("Writting final file with everything")
  
  p_final = paste(p,"_final.csv", sep = "")
  
  #Write final df.
  write_csv(df, p_final)
  rm(df)
  
  #Load df.
  df = data.frame(read_csv(p_final))
  df = df[, c("id", "neighbor_id", "di")]
  
  #
  if(obtain_weights==TRUE){
    
    df$neighbor_id = as.integer(as.character(df$neighbor_id))
    df["di^2"] = df["di"]**2
    df["1/di^2"] = 1/df["di^2"]
    df_agg = dataframe_aggregate_by_columns_and_function(df, c("id"), "1/di^2", "sum")
    df_2 = dataframe_left_join_dataframe_by_identifier_columns(df, df_agg, c("id"), c("id"))
    names_df_2 = c("id", "neighbor_id", "di", "di^2", "1/di^2", "1/di^2_sum")
    df_2 = df_2[, names_df_2]
    df_2["wi"] = df_2["1/di^2"]/df_2["1/di^2_sum"]
    df = df_2
  }

  #
  return(df)
}

#
write_spark_dataframes_features_to_k_neighbours_year_on_disk_IDW <- function(spark_df, variable_in_spark_df, dataset_in_folder ,k, year, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, starting_neighbour, df_r_lst_modis_temp, path_df_mdm){
  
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
    
    #Obtain df_dmd year
    print("Obteaning df_mdm")
    df_df_mdm_i = dataframe_template_calculate_dataframe_distance_melted_from_dataframe_template_optimized_V2(df_knn_mod, df_r_lst_modis_temp, dimensions, path_df_mdm, i-1)
    
    #
    df_df_mdm_i <- df_df_mdm_i %>%
      mutate_at(vars(id), as.integer)
    
    #
    df_df_mdm_i <- df_df_mdm_i %>%
      mutate_at(vars(neighbor_id), as.integer)
    
    #Write features.
    write_spark_dataframe_k_nearest_neighbors_agreggations_from_spark_dataframe_k_nearest_neighbors_months_v5_IDW(spark_df_knn_mod, spark_df, c("time", "neighbor_id"), c("time", "id"), c(variable_in_spark_df), c("time", "id"), dimensions,"mean2", dataset_in_folder, path_data, path_data_k_nearest_neighbors, year_months = NULL, g=31, part_i =1, year,  df_df_mdm_i)
    
  }
}

#
write_spark_dataframes_features_to_k_neighbours_along_years_on_disk_IDW <- function(path_data_dataset_postprocessed, variable_in_spark_df, dataset_in_folder ,k, years, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour, df_r_lst_modis_temp, path_df_mdm){
  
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
    write_spark_dataframes_features_to_k_neighbours_year_on_disk_IDW(df_i, variable_in_spark_df, dataset_in_folder ,k, i, dimensions, path_df_knn, path_data, path_data_k_nearest_neighbors, st_neighbour, df_r_lst_modis_temp, path_df_mdm)
    
    #
    rm(df_i)
  }
  
}

#
read_stars_raster_object_from_sparkly_dataframe_and_dates <- function(path_sparkly_df_folder, r_temp, var_name){
  
  print("starting procedure")
  print("Reading files")
  files = folder_give_files(path_sparkly_df_folder)
  files = paths_subset_by_strings(files, c("_SUCCESS"), FALSE)
  csv_list <- lapply(paste(path_sparkly_df_folder,files,sep="/"), read.csv)
  df <- do.call(rbind, csv_list)
  df_info = dataframe_give_info(df)
  
  print("Creation of raster")
  df_info = dataframe_give_info(df)
  r_sparkly_df_mod = stars_raster_object_from_dataframe_v2(df, r_temp, var_name)
  
  print("Procedure finished")
  #
  return(r_sparkly_df_mod)
}

#
write_stars_raster_object_from_sparkly_dataframe_and_dates <- function(df, path_sparkly_df_folder, var_name, day_time_col ,days_of_selection){
  
  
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
  #path_sparkly_df_folder_sub = paste(path_sparkly_df_folder,"_filtered",sep="")
  spark_write_csv(sparkly_df_mod, path_sparkly_df_folder , mode = "overwrite")
  #print(paste("The new folder of the dataframe filtered is : ",path_sparkly_df_folder_sub,sep=""))
  print("Procedure finished")
}

#
read_stars_raster_object_from_sparkly_dataframe_and_dates <- function(path_sparkly_df_folder, r_temp, var_name){
  
  print("starting procedure")
  print("Reading files")
  files = folder_give_files(path_sparkly_df_folder)
  files = paths_subset_by_strings(files, c("_SUCCESS"), FALSE)
  csv_list <- lapply(paste(path_sparkly_df_folder,files,sep="/"), read.csv)
  df <- do.call(rbind, csv_list)
  df_info = dataframe_give_info(df)
  
  print("Creation of raster")
  df_info = dataframe_give_info(df)
  r_sparkly_df_mod = stars_raster_object_from_dataframe_v2(df, r_temp, var_name)
  
  print("Procedure finished")
  #
  return(r_sparkly_df_mod)
}

#
dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors_IDW <- function(df_nn,df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols, df_dm_final){
  
  #1.Obtain agreggations_v3.
  print("F1")
  agg = dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors(df_nn, df_r, time_col_name, neighbors_id_col_name, cols1, cols2, obj_cols)
  
  #2.Create column with weights.
  print("F2")
  agg_and_weights <- agg %>% left_join(df_dm_final, 
                                       by=c("id","neighbor_id"))
  
  #3.Calculate inv of weights.
  print("F3")
  agg_and_weights_inv <- agg_and_weights %>% mutate(new_col_1 = 1/di)
  print(head(agg_and_weights_inv))
  
  #4.Calculate the sum of weightsper ID.
  print("F4")
  sum_weights = agg_and_weights_inv %>% 
    dplyr::group_by(id) %>% 
    dplyr::summarise(new_col_2 = sum(new_col_1))
  
  #5.Pass columns to original.
  print("F5")
  agg_and_weights_2 <- agg_and_weights_inv %>% left_join(sum_weights, 
                                                         by=c('id'))
  #6.Change column names.
  print("F6")
  agg_and_weights_3 = agg_and_weights_2 %>% mutate(new_col_3 = new_col_1/new_col_2) 
  print("F6-1")
  names(agg_and_weights_3)[names(agg_and_weights_3) == 'new_col_1'] <- '1/di'
  print("F6-2")
  names(agg_and_weights_3)[names(agg_and_weights_3) == 'new_col_2'] <- 'sum(1/di)'
  print("F6-3")
  names(agg_and_weights_3)[names(agg_and_weights_3) == 'new_col_3'] <- 'wi'
  print("F6-4")
  head(agg_and_weights_3)
  print("F6-5")
  
  #7. Impute missing values in Ta by means of stations.
  print("F7")
  agg_and_weights_4 = agg_and_weights_3
  agg_and_weights_4[, c(cols_obj)] = replace(agg_and_weights_4[, c(cols_obj)], is.na(agg_and_weights_4[, c(cols_obj)]), mean(agg_and_weights_4[, c(cols_obj)], na.rm = TRUE))
  
  #Calculate new temp value.
  print("F8")
  agg_and_weights_4[, c(paste("new_", cols_obj, sep=""))] = agg_and_weights_4[, c(cols_obj)]*agg_and_weights_4[, c("wi")]
  
  #Return.
  return(agg_and_weights_4)
  
}

#
dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors_IDW <-function(df_nn,df_r_multi, cols1, cols2, cols_obj, agg_cols, feature_name, df_dm_final){
  
  #Obtain dataframe for aggregations.
  print("1")
  df_nn_aggregations = dataframe_k_nearest_neighbors_agreggations_v3_from_dataframe_k_nearest_neighbors_IDW(df_nn,df_r_multi, cols1[1], cols1[2], cols1, cols2, cols_obj, df_dm_final)
  #df_nn_aggregations = df_agg_IDW
  
  #Aggregate column Ta by sum.
  print("2")
  col_obj_mod = paste("new_", cols_obj[1], sep="")
  df_nn_aggregations_sum = dataframe_aggregate_by_columns_and_function(df_nn_aggregations, agg_cols ,col_obj_mod,"sum")
  head(df_nn_aggregations_sum,100)
  
  #Remove duplicate columns.
  print("3")
  duplicated_names <- duplicated(colnames(df_nn_aggregations_sum))
  df_nn_aggregations_sum_mod = df_nn_aggregations_sum[!duplicated_names]
  
  #Modify col names
  print("4")
  n_neighbors = ncol(df_nn) - 1 
  for (i in 1:length(cols_obj)){
    str_name = paste(col_obj_mod,"sum", sep ="_")
    names(df_nn_aggregations_sum_mod)[names(df_nn_aggregations_sum_mod) == str_name] = paste(cols_obj[i], "neighbors",n_neighbors,"mean", feature_name, sep="_")
  }
  
  #Update col orders.
  print("5")
  if("id" %in% names(df_nn_aggregations_sum_mod)){
    df_nn_aggregations_sum_mod = df_nn_aggregations_sum_mod[moveme(names(df_nn_aggregations_sum_mod), "id first")]
  }
  
  #Return
  return(df_nn_aggregations_sum_mod)
}

#
write_dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors_IDW_Bydates_Bykneighbors <-function(df_nn, all_date_paths, cols1, cols2, cols_obj, agg_cols, feature_name, list_index_dates, numNeighbors, fe_part, folder, df_dm_final){
  
  #load dataframe by dates.
  subseted_paths = all_date_paths[list_index_dates]
  df_r_multi_dates = do.call(rbind,lapply(subseted_paths[1:length(subseted_paths)],read.csv))
  
  #Subset df knn by number of neighbors
  df_nn_mod = df_nn[, 1:(numNeighbors+1)]
  
  #
  df_nn_agg = dataframe_k_nearest_neighbors_agreggations_from_dataframe_k_nearest_neighbors_IDW(df_nn_mod, df_r_multi_dates, cols1, cols2, cols_obj, agg_cols, feature_name,df_dm_final)
  
  #return
  part_name = paste("part_",fe_part, sep="")
  fe_name = paste(folder,"/", "df_", cols_obj, "_neighbors_",numNeighbors,"_", feature_name,"-",part_name,".csv", sep="")
  
  print("Writting file as :")
  print(fe_name)
  
  #
  write.csv(df_nn_agg, fe_name, row.names = FALSE)
  
}