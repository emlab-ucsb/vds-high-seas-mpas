#function to read SEAPODYM model output data and convert into raster stack
#output is monthly rasters averaged
#need to specify species, life stage, climate scenario (RCP 4.5 or 8.5), climate models, time period and bounding box of area of interest
#species can be bigeye tuna = "bet", skipjack = "skj", or yellowfin = "yft"

raster_tuna_distribution <- function(species = "bet",
                                     life_stage = "adult",
                                     rcp = "4.5",
                                     climate_model = c("GFDL", "IPSL", "MIROC", "MPI"),
                                     t0 = c(2011, 1),
                                     tfin = c(2055, 12),
                                     b_box = c(120.5, 289.5,-45, 45),
                                     model_outputs_dir) {
  #set the species model output file
  dir <- file.path(model_outputs_dir, toupper(species))
  
  #create a list to hold the raster stacks of each climate model
  monthly_models_list <- list()
  
  for (i in 1:length(climate_model)) {
    file <-
      file.path(
        dir,
        ifelse(t0[1] > 2011, paste0("RCP", rcp, "/", climate_model[i], "/REF"), "HISTORICAL"),
        # climate_model[i],
        # "REF",
        "output/output_F0",
        paste0(species, "_", life_stage, ".dym")
      )
    
    #read the model output file using function from Inna Senina
    data <- read.var.dym(file, t0, tfin, b_box)
    
    #data values (in 3D array)
    #structure is time, x, y
    var <- data$var
    
    #vector of time period
    tt <- data$t
    
    #x coordinates of data
    x <- data$x
    
    #y coordinates of data
    y <- data$y
    
    #according to paper methods sections "Before running SEAPODYM, these forcing variables were interpolated to a regular 2° Arakawa A grid and placed in the centre of the grid" (Arakawa grid is just a regular square grid as I understand it). So to build a raster covering the model output area area, the min x and y values have to be 1 degree smaller than the min x and y values from the model, and max values 1 degree greater
    x_min <- min(x) - 1
    x_max <- max(x) + 1
    y_min <- min(y) - 1
    y_max <- max(y) + 1
    
    temp_stack <- stack()
    
    #create a rasterstack for the time period, cycling through each month of data
    for (j in 1:length(tt)) {
      #get time step data and transpose
      #rows are x and columns are y in the original matrix
      temp_matrix <- t(data$var[j, ,])
      
      #create the raster
      temp_ras <- raster(
        temp_matrix,
        crs = st_crs(4326)$proj4string,
        xmn = x_min,
        xmx = x_max,
        ymn = y_min,
        ymx = y_max
      )
      
      #flip raster as it is mirror imaged along the equator at the moment
      temp_ras <- flip(temp_ras, direction = 'y')
      
      #name the raster with the time data (year, month, day)
      names(temp_ras) <- tt[j]
      
      #convert to kg from tonnes
      temp_ras <- temp_ras * 1000
      
      #add each time step raster to the raster stack
      temp_stack <- addLayer(temp_stack, temp_ras)
    }
    
    #add the model raster stack to the list of model stacks
    monthly_models_list[[climate_model[i]]] <- temp_stack
  }
  return(monthly_models_list)
}
