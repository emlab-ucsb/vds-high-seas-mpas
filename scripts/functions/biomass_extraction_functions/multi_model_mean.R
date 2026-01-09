#function to get mean across all models

multi_model_mean <- function(rasters_list){
  
  multi_model_mean_stack <- stack()
  #get the mean of each time period across each model
  for (i in 1:nlayers(rasters_list[[1]])) {
    #get list of all ith elements in each list element
    temp_list <- sapply(rasters_list, "[[", i)
    #stack all the ith elements and take the mean (i.e mean for each month, year...)
    mean_ras <- mean(stack(unlist(temp_list)))
    names(mean_ras) <- names(rasters_list[[1]][[i]])
    
    #add the temp_stack to the mult-model mean stack
    multi_model_mean_stack <- addLayer(multi_model_mean_stack, mean_ras)
  }
  return(multi_model_mean_stack)
}