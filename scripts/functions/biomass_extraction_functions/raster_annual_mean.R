#function to return the annual means of each climate model

raster_annual_mean <- function(rasters_list){
      lapply(rasters_list, function(x) {
        #get year values
        indices <- format(as.Date(names(x), format = "X%Y.%m.%d"), format = "%Y")
        indices <- as.numeric(indices)
        #use those year values as the indices to take the mean over, e.g. take mean of all 2011 indices, then 2012 indices and return as a new stack
        temp_stack <- stackApply(x, indices = indices, fun = mean)
        #rename the rasters by year
        names(temp_stack) <- as.character(sort(unique(indices)))
        return(temp_stack)
      })
}