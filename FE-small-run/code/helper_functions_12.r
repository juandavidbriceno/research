#Add some new methods.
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
