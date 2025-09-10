################################################################################
# CCAM assessment functions
#
# Written by Sun Kim (sun.w.kim@uq.edu.au; sun.kim@des.qld.gov.au)
#
################################################################################
### Data load functions ####
LoadData_Perkins <- function(file_paths) {
  dt <- lapply(file_paths, fread)
  dt <- rbindlist(dt)
  
  dt <- dt[complete.cases(dt),]
  # dt <- dt[Perkins != 1] # land coordinates
  dt <- dt[, .(Perkins_mean=mean(Perkins),
               Perkins_median=median(Perkins),
               Perkins_sd=sd(Perkins),
               Perkins10_mean=mean(`Perkins-10`),
               Perkins10_median=median(`Perkins-10`),
               Perkins10_sd=sd(`Perkins-10`),
               Perkins90_mean=mean(`Perkins-90`),
               Perkins90_median=median(`Perkins-90`),
               Perkins90_sd=sd(`Perkins-90`)),
           by=c("Latitude","Longitude","Season")]
  
  return(dt)
}

LoadDataFull_Perkins <- function(file_paths) {
  dt <- lapply(file_paths, fread)
  dt <- rbindlist(dt)
  dt <- dt[!is.na(Perkins)]
  # dt <- dt[Perkins != 1] # land coordinates
  
  return(dt)
}

LoadDataFull <- function(file_paths) {
  dt <- lapply(file_paths, fread)
  dt <- rbindlist(dt)
  
  return(dt)
}

LoadDataFull2 <- function(file_paths) {
  
  fread_metadata <- function(file_path) {
    tmpDT <- fread(file_path)
    filename <- basename(file_path)
    
    tmpDT$Model <- sapply(strsplit(filename, '_'),'[', 6)
    tmpDT$Variant <- sapply(strsplit(filename, '_'),'[', 8)
    tmpDT$Downscaler <- sapply(strsplit(filename, '_'),'[', 9)
    tmpDT$ModelID <- paste0(tmpDT$Model,'.',
                            tmpDT$Variant,'.',
                            tmpDT$Downscaler)
    
    return(tmpDT)
  }
  
  dt <- lapply(file_paths, fread_metadata)
  dt <- rbindlist(dt)
  
  return(dt)
}

LoadData_RMSE <- function(file_paths) {
  gcm <- sapply(strsplit(file_paths, '_'),'[', 9)
  experiment <- sapply(strsplit(file_paths, '_'),'[', 10)
  variant <- sapply(strsplit(file_paths, '_'),'[', 11)
  downscaler <- sapply(strsplit(file_paths, '_'),'[', 12)
  years <- as.integer(sapply(strsplit(file_paths, '_'),'[', 14))
  season <- sapply(strsplit(file_paths, '_'),'[', 7)
  
  dt <- lapply(file_paths, fread)
  
  for (i in 1:length(dt)) {
    dt[[i]]$Year <- years[[i]]
    dt[[i]]$Season <- season[[i]]
    dt[[i]]$Model <- gcm[[i]]
    dt[[i]]$Variant <- variant[[i]]
    dt[[i]]$Downscaler <- downscaler[[i]]
    dt[[i]]$Experiment <- experiment[[i]]
  }
  
  dt <- rbindlist(dt)
  colnames(dt)[1:3] <- c("Latitude","Longitude","RMSE")
  
  return(dt)
}

LoadData_RMSE_BC <- function(file_paths) {
  gcm <- sapply(strsplit(file_paths, '_'),'[', 10)
  experiment <- sapply(strsplit(file_paths, '_'),'[', 11)
  variant <- sapply(strsplit(file_paths, '_'),'[', 12)
  downscaler <- sapply(strsplit(file_paths, '_'),'[', 13)
  years <- as.integer(sapply(strsplit(file_paths, '_'),'[', 15))
  season <- sapply(strsplit(file_paths, '_'),'[', 8)
  
  dt <- lapply(file_paths, fread)
  
  for (i in 1:length(dt)) {
    dt[[i]]$Year <- years[[i]]
    dt[[i]]$Season <- season[[i]]
    dt[[i]]$Model <- gcm[[i]]
    dt[[i]]$Variant <- variant[[i]]
    dt[[i]]$Downscaler <- downscaler[[i]]
    dt[[i]]$Experiment <- experiment[[i]]
  }
  
  dt <- rbindlist(dt)
  colnames(dt)[1:3] <- c("Latitude","Longitude","RMSE")
  
  return(dt)
}

LoadData_SMAPE <- function(file_paths) {
  gcm <- sapply(strsplit(file_paths, '_'),'[', 9)
  experiment <- sapply(strsplit(file_paths, '_'),'[', 10)
  variant <- sapply(strsplit(file_paths, '_'),'[', 11)
  downscaler <- sapply(strsplit(file_paths, '_'),'[', 12)
  years <- as.integer(sapply(strsplit(file_paths, '_'),'[', 14))
  season <- sapply(strsplit(file_paths, '_'),'[', 7)
  
  dt <- lapply(file_paths, fread)
  
  for (i in 1:length(dt)) {
    dt[[i]]$Year <- years[[i]]
    dt[[i]]$Season <- season[[i]]
    dt[[i]]$Model <- gcm[[i]]
    dt[[i]]$Variant <- variant[[i]]
    dt[[i]]$Downscaler <- downscaler[[i]]
    dt[[i]]$Experiment <- experiment[[i]]
  }
  
  dt <- rbindlist(dt)
  colnames(dt)[1:3] <- c("Latitude","Longitude","SMAPE")
  
  return(dt)
}

LoadData_SMAPE_BC <- function(file_paths) {
  gcm <- sapply(strsplit(file_paths, '_'),'[', 10)
  experiment <- sapply(strsplit(file_paths, '_'),'[', 11)
  variant <- sapply(strsplit(file_paths, '_'),'[', 12)
  downscaler <- sapply(strsplit(file_paths, '_'),'[', 13)
  years <- as.integer(sapply(strsplit(file_paths, '_'),'[', 15))
  season <- sapply(strsplit(file_paths, '_'),'[', 8)
  
  dt <- lapply(file_paths, fread)
  
  for (i in 1:length(dt)) {
    dt[[i]]$Year <- years[[i]]
    dt[[i]]$Season <- season[[i]]
    dt[[i]]$Model <- gcm[[i]]
    dt[[i]]$Variant <- variant[[i]]
    dt[[i]]$Downscaler <- downscaler[[i]]
    dt[[i]]$Experiment <- experiment[[i]]
  }
  
  dt <- rbindlist(dt)
  colnames(dt)[1:3] <- c("Latitude","Longitude","SMAPE")
  
  return(dt)
}

LoadData_ncdf <- function(file_path, year_range=1980:2014) {
  ncdf_layer <- rast(file_path)
  yearly_mean_layers <- grep("yearly_mean_", names(ncdf_layer), value = TRUE)
  yearly_max_layers <- grep("yearly_max_", names(ncdf_layer), value = TRUE)
  DHW4_layers <- grep("count_over_threshold_4_", names(ncdf_layer), value = TRUE)
  DHW8_layers <- grep("count_over_threshold_8_", names(ncdf_layer), value = TRUE)
  
  yearly_mean <- ncdf_layer[[yearly_mean_layers]]
  yearly_max <- ncdf_layer[[yearly_max_layers]]
  DHW4 <- ncdf_layer[[DHW4_layers]]
  DHW8 <- ncdf_layer[[DHW8_layers]]
  
  yearly_meanDT <- setDT(as.data.frame(yearly_mean, xy=T, na.rm=T))
  yearly_maxDT <- setDT(as.data.frame(yearly_max, xy=T, na.rm=T))
  DHW4DT <- setDT(as.data.frame(DHW4, xy=T, na.rm=T))
  DHW8DT <- setDT(as.data.frame(DHW8, xy=T, na.rm=T))
  
  WideToLong <- function(data) {
    tmpDT <- data
    colnames(tmpDT)[3:ncol(tmpDT)] <- as.character(1980:(1980+(ncol(tmpDT)-3)))
    tmpDT <- melt(tmpDT,
                id.vars=c("x","y"),
                measure.vars=c(paste(colnames(tmpDT)[3:ncol(tmpDT)])))
    colnames(tmpDT)[3:4] <- c("Year","Variable")
    tmpDT$Year <- as.numeric(levels(tmpDT$Year))[tmpDT$Year]
    return(tmpDT)
  }
  
  yearly_meanDT <- WideToLong(yearly_meanDT)
  colnames(yearly_meanDT)[4] <- "Mean"
  yearly_maxDT <- WideToLong(yearly_maxDT)
  colnames(yearly_maxDT)[4] <- "Max"
  DHW4DT <- WideToLong(DHW4DT)
  colnames(DHW4DT)[4] <- "Counts_over_DHW4"
  DHW8DT <- WideToLong(DHW8DT)
  colnames(DHW8DT)[4] <- "Counts_over_DHW8"
  
  fullDT <- sqldf::sqldf("SELECT * from yearly_meanDT LEFT JOIN
                         yearly_maxDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW4DT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW8DT USING (x,y,Year)")
  fullDT$ModelID <- paste0(sapply(strsplit(file_path, '_'),'[', 8),".",
                           sapply(strsplit(file_path, '_'),'[', 10),".",
                           sapply(strsplit(file_path, '_'),'[', 11))
  fullDT$Downscaler <- sapply(strsplit(file_path, '_'),'[', 11)
  colnames(fullDT)[1:2] <- c("Longitude","Latitude")
  fullDT <- fullDT[,c("Longitude","Latitude","Year",
                      "ModelID","Downscaler",
                      "Mean","Max","Counts_over_DHW4","Counts_over_DHW8")]
  fullDT$Longitude <- round(fullDT$Longitude, 2)
  fullDT$Latitude <- round(fullDT$Latitude, 2)
  
  return(fullDT)
}

LoadData_ncdf2 <- function(file_path, year_range=1980:2014) {
  ncdf_layer <- rast(file_path)
  yearly_mean_layers <- grep("yearly_mean_", names(ncdf_layer), value = TRUE)
  yearly_max_layers <- grep("yearly_max_", names(ncdf_layer), value = TRUE)
  DHW4_layers <- grep("count_over_threshold_4_", names(ncdf_layer), value = TRUE)
  DHW8_layers <- grep("count_over_threshold_8_", names(ncdf_layer), value = TRUE)
  
  yearly_mean <- ncdf_layer[[yearly_mean_layers]]
  yearly_max <- ncdf_layer[[yearly_max_layers]]
  DHW4 <- ncdf_layer[[DHW4_layers]]
  DHW8 <- ncdf_layer[[DHW8_layers]]
  
  yearly_meanDT <- setDT(as.data.frame(yearly_mean, xy=T, na.rm=T))
  yearly_maxDT <- setDT(as.data.frame(yearly_max, xy=T, na.rm=T))
  DHW4DT <- setDT(as.data.frame(DHW4, xy=T, na.rm=T))
  DHW8DT <- setDT(as.data.frame(DHW8, xy=T, na.rm=T))
  
  WideToLong <- function(data) {
    tmpDT <- data
    colnames(tmpDT)[3:ncol(tmpDT)] <- as.character(1980:(1980+(ncol(tmpDT)-3)))
    tmpDT <- melt(tmpDT,
                  id.vars=c("x","y"),
                  measure.vars=c(paste(colnames(tmpDT)[3:ncol(tmpDT)])))
    colnames(tmpDT)[3:4] <- c("Year","Variable")
    tmpDT$Year <- as.numeric(levels(tmpDT$Year))[tmpDT$Year]
    return(tmpDT)
  }
  
  yearly_meanDT <- WideToLong(yearly_meanDT)
  colnames(yearly_meanDT)[4] <- "Mean"
  yearly_maxDT <- WideToLong(yearly_maxDT)
  colnames(yearly_maxDT)[4] <- "Max"
  DHW4DT <- WideToLong(DHW4DT)
  colnames(DHW4DT)[4] <- "Counts_over_DHW4"
  DHW8DT <- WideToLong(DHW8DT)
  colnames(DHW8DT)[4] <- "Counts_over_DHW8"
  
  fullDT <- sqldf::sqldf("SELECT * from yearly_meanDT LEFT JOIN
                         yearly_maxDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW4DT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW8DT USING (x,y,Year)")
  fullDT$ModelID <- paste0(sapply(strsplit(file_path, '_'),'[', 9),".",
                           sapply(strsplit(file_path, '_'),'[', 11),".",
                           sapply(strsplit(file_path, '_'),'[', 12))
  fullDT$Downscaler <- sapply(strsplit(file_path, '_'),'[', 12)
  colnames(fullDT)[1:2] <- c("Longitude","Latitude")
  fullDT <- fullDT[,c("Longitude","Latitude","Year",
                      "ModelID","Downscaler",
                      "Mean","Max","Counts_over_DHW4","Counts_over_DHW8")]
  fullDT$Longitude <- round(fullDT$Longitude, 2)
  fullDT$Latitude <- round(fullDT$Latitude, 2)
  
  return(fullDT)
}

LoadData_ncdf_SST <- function(file_path, year_range=1980:2014) {
  ncdf_layer <- rast(file_path)
  yearly_mean_layers <- grep("yearly_mean_", names(ncdf_layer), value = TRUE)
  yearly_min_layers <- grep("yearly_min_", names(ncdf_layer), value = TRUE)
  yearly_max_layers <- grep("yearly_max_", names(ncdf_layer), value = TRUE)
  
  yearly_mean <- ncdf_layer[[yearly_mean_layers]]
  yearly_min <- ncdf_layer[[yearly_min_layers]]
  yearly_max <- ncdf_layer[[yearly_max_layers]]
  
  yearly_meanDT <- setDT(as.data.frame(yearly_mean, xy=T, na.rm=T))
  yearly_minDT <- setDT(as.data.frame(yearly_min, xy=T, na.rm=T))
  yearly_maxDT <- setDT(as.data.frame(yearly_max, xy=T, na.rm=T))
  
  WideToLong <- function(data) {
    tmpDT <- data
    colnames(tmpDT)[3:ncol(tmpDT)] <- as.character(1980:(1980+(ncol(tmpDT)-3)))
    tmpDT <- melt(tmpDT,
                  id.vars=c("x","y"),
                  measure.vars=c(paste(colnames(tmpDT)[3:ncol(tmpDT)])))
    colnames(tmpDT)[3:4] <- c("Year","Variable")
    tmpDT$Year <- as.numeric(levels(tmpDT$Year))[tmpDT$Year]
    return(tmpDT)
  }
  
  yearly_meanDT <- WideToLong(yearly_meanDT)
  colnames(yearly_meanDT)[4] <- "Mean"
  yearly_minDT <- WideToLong(yearly_minDT)
  colnames(yearly_minDT)[4] <- "Min"
  yearly_maxDT <- WideToLong(yearly_maxDT)
  colnames(yearly_maxDT)[4] <- "Max"
  
  fullDT <- sqldf::sqldf("SELECT * from yearly_meanDT LEFT JOIN
                         yearly_minDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         yearly_maxDT USING (x,y,Year)")
  fullDT$ModelID <- paste0(sapply(strsplit(file_path, '_'),'[', 5),".",
                           sapply(strsplit(file_path, '_'),'[', 7),".",
                           sapply(strsplit(file_path, '_'),'[', 8))
  fullDT$Downscaler <- sapply(strsplit(file_path, '_'),'[', 8)
  colnames(fullDT)[1:2] <- c("Longitude","Latitude")
  fullDT <- fullDT[,c("Longitude","Latitude","Year",
                      "ModelID","Downscaler",
                      "Mean","Min","Max")]
  fullDT$Longitude <- round(fullDT$Longitude, 2)
  fullDT$Latitude <- round(fullDT$Latitude, 2)
  
  return(fullDT)
}

LoadData_ncdf_SSTseasons <- function(file_path, year_range=1980:2014) {
  ncdf_layer <- rast(file_path)
  spring_mean_layers <- grep("spring_mean_", names(ncdf_layer), value = TRUE)
  summer_mean_layers <- grep("summer_mean_", names(ncdf_layer), value = TRUE)
  autumn_mean_layers <- grep("autumn_mean_", names(ncdf_layer), value = TRUE)
  winter_mean_layers <- grep("winter_mean_", names(ncdf_layer), value = TRUE)
  
  spring_mean <- ncdf_layer[[spring_mean_layers]]
  summer_mean <- ncdf_layer[[summer_mean_layers]]
  autumn_mean <- ncdf_layer[[autumn_mean_layers]]
  winter_mean <- ncdf_layer[[winter_mean_layers]]
  
  springDT <- setDT(as.data.frame(spring_mean, xy=T, na.rm=T))
  summerDT <- setDT(as.data.frame(summer_mean, xy=T, na.rm=T))
  autumnDT <- setDT(as.data.frame(autumn_mean, xy=T, na.rm=T))
  winterDT <- setDT(as.data.frame(winter_mean, xy=T, na.rm=T))
  
  WideToLong <- function(data) {
    tmpDT <- data
    colnames(tmpDT)[3:ncol(tmpDT)] <- as.character(1980:(1980+(ncol(tmpDT)-3)))
    tmpDT <- melt(tmpDT,
                  id.vars=c("x","y"),
                  measure.vars=c(paste(colnames(tmpDT)[3:ncol(tmpDT)])))
    colnames(tmpDT)[3:4] <- c("Year","Value")
    tmpDT$Year <- as.numeric(levels(tmpDT$Year))[tmpDT$Year]
    return(tmpDT)
  }
  
  springDT <- WideToLong(springDT)
  colnames(springDT)[4] <- "Spring"
  summerDT <- WideToLong(summerDT)
  colnames(summerDT)[4] <- "Summer"
  autumnDT <- WideToLong(autumnDT)
  colnames(autumnDT)[4] <- "Autumn"
  winterDT <- WideToLong(winterDT)
  colnames(winterDT)[4] <- "Winter"
  
  fullDT <- sqldf::sqldf("SELECT * from springDT LEFT JOIN
                         summerDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         autumnDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         winterDT USING (x,y,Year)")
  fullDT$ModelID <- paste0(sapply(strsplit(file_path, '_'),'[', 5),".",
                           sapply(strsplit(file_path, '_'),'[', 7),".",
                           sapply(strsplit(file_path, '_'),'[', 8))
  fullDT$Downscaler <- sapply(strsplit(file_path, '_'),'[', 8)
  colnames(fullDT)[1:2] <- c("Longitude","Latitude")
  fullDT <- fullDT[,c("Longitude","Latitude","Year",
                      "ModelID","Downscaler",
                      "Spring","Summer","Autumn","Winter")]
  fullDT$Longitude <- round(fullDT$Longitude, 2)
  fullDT$Latitude <- round(fullDT$Latitude, 2)
  
  return(fullDT)
}

LoadData_ncdf_GWL <- function(file_path, GWL_path="D:/Data/CMIP6/global_warming_levels/merged_data/GWL_rev.csv", 
                              year_range=1980:2099) {
  GWL_DT <- fread(GWL_path)
  colnames(GWL_DT)[3:4] <- c("Experiment","Year")
  
  ncdf_layer <- rast(file_path)
  yearly_mean_layers <- grep("yearly_mean_", names(ncdf_layer), value = TRUE)
  yearly_max_layers <- grep("yearly_max_", names(ncdf_layer), value = TRUE)
  DHW4_layers <- grep("count_over_threshold_4_", names(ncdf_layer), value = TRUE)
  DHW8_layers <- grep("count_over_threshold_8_", names(ncdf_layer), value = TRUE)
  
  yearly_mean <- ncdf_layer[[yearly_mean_layers]]
  yearly_max <- ncdf_layer[[yearly_max_layers]]
  DHW4 <- ncdf_layer[[DHW4_layers]]
  DHW8 <- ncdf_layer[[DHW8_layers]]
  
  yearly_meanDT <- setDT(as.data.frame(yearly_mean, xy=T, na.rm=T))
  yearly_maxDT <- setDT(as.data.frame(yearly_max, xy=T, na.rm=T))
  DHW4DT <- setDT(as.data.frame(DHW4, xy=T, na.rm=T))
  DHW8DT <- setDT(as.data.frame(DHW8, xy=T, na.rm=T))
  
  WideToLong <- function(data) {
    tmpDT <- data
    colnames(tmpDT)[3:ncol(tmpDT)] <- as.character(1980:(1980+(ncol(tmpDT)-3)))
    tmpDT <- melt(tmpDT,
                  id.vars=c("x","y"),
                  measure.vars=c(paste(colnames(tmpDT)[3:ncol(tmpDT)])))
    colnames(tmpDT)[3:4] <- c("Year","Variable")
    tmpDT$Year <- as.numeric(levels(tmpDT$Year))[tmpDT$Year]
    return(tmpDT)
  }
  
  yearly_meanDT <- WideToLong(yearly_meanDT)
  colnames(yearly_meanDT)[4] <- "Mean"
  yearly_maxDT <- WideToLong(yearly_maxDT)
  colnames(yearly_maxDT)[4] <- "Max"
  DHW4DT <- WideToLong(DHW4DT)
  colnames(DHW4DT)[4] <- "Counts_over_DHW4"
  DHW8DT <- WideToLong(DHW8DT)
  colnames(DHW8DT)[4] <- "Counts_over_DHW8"
  
  fullDT <- sqldf::sqldf("SELECT * from yearly_meanDT LEFT JOIN
                         yearly_maxDT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW4DT USING (x,y,Year)")
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         DHW8DT USING (x,y,Year)")
  fullDT$Model <- sapply(strsplit(file_path, '_'),'[', 7)
  fullDT$Variant <- sapply(strsplit(file_path, '_'),'[', 9)
  fullDT$Downscaler <- sapply(strsplit(file_path, '_'),'[', 10)
  fullDT$Experiment <- sapply(strsplit(file_path, '_'),'[', 8)
  colnames(fullDT)[1:2] <- c("Longitude","Latitude")
  
  fullDT <- sqldf::sqldf("SELECT * from fullDT LEFT JOIN
                         GWL_DT USING (Model, Variant, Experiment, Year)")
  fullDT <- fullDT[,c("Experiment","Year","GWL",
                      "Longitude","Latitude",
                      "Model","Variant","Downscaler",
                      "Mean","Max","Counts_over_DHW4","Counts_over_DHW8")]
  fullDT$Longitude <- round(fullDT$Longitude, 2)
  fullDT$Latitude <- round(fullDT$Latitude, 2)
  fullDT$DHW4prop <- fullDT$Counts_over_DHW4 / 90 # Proportion of days over DHW4 in Summer
  fullDT$DHW8prop <- fullDT$Counts_over_DHW8 / 90 # Proportion of days over DHW4 in Summer
  
  return(fullDT)
}

filter_coords <- function(data, shp) {
  coords <- st_as_sf(data, coords=c("x", "y"), crs=4326)
  
  # Check if the points are within the polygons
  inside <- st_intersects(coords, shp, sparse = FALSE)
  
  # Create a logical vector indicating whether each point is inside any polygon
  inside_any_polygon <- apply(inside, 1, any)
  
  # Split the data based on the inside_any_polygon logical vector
  df_inside <- data[inside_any_polygon, ]
  df_outside <- data[!inside_any_polygon, ]
  
  return(list(inside=df_inside,
              outside=df_outside))
}

geo_subset <- function(data, shp, year, metric, variable) {
  # Convert DT to a sf object
  tmp_data <- st_as_sf(data, coords=c("Longitude","Latitude"), crs=st_crs(shp))
  tmp_data <- tmp_data[tmp_data$Year==year,]
  tmp_data$lat <- st_coordinates(tmp_data)[,"Y"]
  tmp_data$long <- st_coordinates(tmp_data)[,"X"]
  
  # Subset the original data to points nearest to bleached reefs
  nearest_points <- st_join(shp, tmp_data, join=st_nearest_feature)
  coords <- setDT(nearest_points[,c("long.x","lat.x",
                                    "long.y","lat.y")])
  colnames(coords) <- c("long_shp", "lat_shp",
                        "long", "lat",
                        "geometry")
  coords <- coords[,-5L]
  coords[, key := paste(round(lat,1), round(long,1))]
  
  subset_data <- setDT(tmp_data)
  subset_data[, key := paste(round(lat,1), round(long,1))]
  
  subset_data <- subset_data[key %in% coords$key]
  
  if (metric == "RMSE") {
    subset_data <- subset_data %>% select(long, lat, Year, 
                                          Season, Model, Variant, Downscaler,
                                          CCAM_RMSE, CMIP6_RMSE)
    subset_data$AbsDiff <- subset_data$CCAM_RMSE - subset_data$CMIP6_RMSE
  } else if (metric == "SMAPE") {
    subset_data <- subset_data %>% select(long, lat, Year, 
                                          Season, Model, Variant, Downscaler,
                                          CCAM_SMAPE, CMIP6_SMAPE)
    subset_data$AbsDiff <- subset_data$CCAM_SMAPE - subset_data$CMIP6_SMAPE
  }
  
  if (variable == "tas") {
    subset_data$ModelID <- factor(paste0(subset_data$Model,'.',
                                         subset_data$Variant,'.',
                                         subset_data$Downscaler),
                                  levels=tas_levels,
                                  labels=tas_labels)
  } else if (variable == "tos") {
    subset_data$ModelID <- factor(paste0(subset_data$Model,'.',
                                         subset_data$Variant,'.',
                                         subset_data$Downscaler),
                                  levels=tos_levels,
                                  labels=tos_labels)
  }
  
  subset_data <- setDT(subset_data[,-c(5,6)])
  
  return(subset_data)
}

geo_subset2 <- function(data, shp) {
  tmp_data <- st_as_sf(data, coords=c("Longitude","Latitude"),
                       crs=st_crs(shp))
  inside <- st_intersects(tmp_data, shp, sparse=F)
  
  indices <- apply(inside, 1, function(row) any(row==T))
  
  subsetDT <- data[indices,]
  
  return(subsetDT)
}

geo_subset3 <- function(dt, shapefile) {
  points_sf <- st_as_sf(dt, coords = c("Longitude", "Latitude"), 
                        crs = st_crs(shapefile), remove = FALSE)
  points_sf <- st_transform(points_sf, st_crs(shapefile))
  joined_sf <- st_join(points_sf, shapefile)
  
  # Filter out NA values to keep only points within the polygons
  subset_sf <- joined_sf[!is.na(joined_sf$Regional_u), ]
  subset_dt <- as.data.table(subset_sf)
  
  return(subset_dt)
}

geo_subsetXY <- function(dt, shapefile) {
  points_sf <- st_as_sf(dt, coords = c("x", "y"), 
                        crs = st_crs(shapefile), remove = FALSE)
  points_sf <- st_transform(points_sf, st_crs(shapefile))
  joined_sf <- st_join(points_sf, shapefile)
  
  # Filter out NA values to keep only points within the polygons
  subset_sf <- joined_sf[!is.na(joined_sf$Regional_u), ]
  subset_dt <- as.data.table(subset_sf)
  
  return(subset_dt)
}

rmBorderGrids <- function(data, ref) {
  tmpDF <- data
  tmpDF$geoID <- paste(round(tmpDF$x, 2),
                       round(tmpDF$y, 2))
  refDF <- ref
  refDF$geoID <- paste(round(refDF$Longitude, 2),
                       round(refDF$Latitude, 2))
  
  returnDF <- tmpDF[tmpDF$geoID %in% refDF$geoID,]
  
  return(returnDF)
}

### Factor assignment vectors ####
tas_levels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                "EC-Earth3.r1i1p1f1.ACS",
                "CMCC-ESM2.r1i1p1f1.ACS",
                "ACCESS-ESM1-5.r6i1p1f1.ACS",
                "ACCESS-CM2.r4i1p1f1.ACS",
                "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC",
                "NorESM2-MM.r1i1p1f1.QldFCP-2",
                "MRI-ESM2-0.r1i1p1f1.QldFCP-2",
                "MPI-ESM1-2-LR.r9i1p1f1.QldFCP-2",
                "GISS-E2-1-G.r2i1p1f2.QldFCP-2",
                "GFDL-ESM4.r1i1p1f1.QldFCP-2",
                "FGOALS-g3.r4i1p1f1.QldFCP-2",
                "EC-Earth3.r1i1p1f1.QldFCP-2",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2",
                "CMCC-ESM2.r1i1p1f1.QldFCP-2",
                "ACCESS-ESM1-5.r6i1p1f1.QldFCP-2")
tas_labels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                "EC-Earth3.r1i1p1f1.ACS",
                "CMCC-ESM2.r1i1p1f1.ACS",
                "ACCESS-ESM1-5.r6i1p1f1.ACS",
                "ACCESS-CM2.r4i1p1f1.ACS",
                "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC",
                "NorESM2-MM.r1i1p1f1.QldFCP-2",
                "MRI-ESM2-0.r1i1p1f1.QldFCP-2",
                "MPI-ESM1-2-LR.r9i1p1f1.QldFCP-2",
                "GISS-E2-1-G.r2i1p1f2.QldFCP-2",
                "GFDL-ESM4.r1i1p1f1.QldFCP-2",
                "FGOALS-g3.r4i1p1f1.QldFCP-2",
                "EC-Earth3.r1i1p1f1.QldFCP-2",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2",
                "CMCC-ESM2.r1i1p1f1.QldFCP-2",
                "ACCESS-ESM1-5.r6i1p1f1.QldFCP-2")
tas_enslevels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                   "EC-Earth3.r1i1p1f1.ACS",
                   "CMCC-ESM2.r1i1p1f1.ACS",
                   "ACCESS-ESM1-5.r6i1p1f1.ACS",
                   "ACCESS-CM2.r4i1p1f1.ACS",
                   "NorESM2-MM.r1i1p1f1.QLD-QldFCP-2-OC",
                   "EC-Earth3.r1i1p1f1.QLD-QldFCP-2-OC",
                   "CNRM-CM6-1-HR.r1i1p1f2.QLD-QldFCP-2-OC",
                   "ACCESS-ESM1-5.r40i1p1f1.QLD-QldFCP-2-OC",
                   "ACCESS-ESM1-5.r20i1p1f1.QLD-QldFCP-2-OC",
                   "ACCESS-CM2.r2i1p1f1.QLD-QldFCP-2-OC",
                   "NorESM2-MM.r1i1p1f1.QLD-QldFCP-2",
                   "MRI-ESM2-0.r1i1p1f1.QLD-QldFCP-2",
                   "MPI-ESM1-2-LR.r9i1p1f1.QLD-QldFCP-2",
                   "GISS-E2-1-G.r2i1p1f2.QLD-QldFCP-2",
                   "GFDL-ESM4.r1i1p1f1.QLD-QldFCP-2",
                   "FGOALS-g3.r4i1p1f1.QLD-QldFCP-2",
                   "EC-Earth3.r1i1p1f1.QLD-QldFCP-2",
                   "CNRM-CM6-1-HR.r1i1p1f2.QLD-QldFCP-2",
                   "CMCC-ESM2.r1i1p1f1.QLD-QldFCP-2",
                   "ACCESS-ESM1-5.r6i1p1f1.QLD-QldFCP-2",
                   "Ensemble Mean - ACS",
                   "Ensemble Mean - QLD-QldFCP-2-OC",
                   "Ensemble Mean - QLD-QldFCP-2")
tas_enslabels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                   "EC-Earth3.r1i1p1f1.ACS",
                   "CMCC-ESM2.r1i1p1f1.ACS",
                   "ACCESS-ESM1-5.r6i1p1f1.ACS",
                   "ACCESS-CM2.r4i1p1f1.ACS",
                   "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                   "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                   "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                   "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                   "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                   "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC",
                   "NorESM2-MM.r1i1p1f1.QldFCP-2",
                   "MRI-ESM2-0.r1i1p1f1.QldFCP-2",
                   "MPI-ESM1-2-LR.r9i1p1f1.QldFCP-2",
                   "GISS-E2-1-G.r2i1p1f2.QldFCP-2",
                   "GFDL-ESM4.r1i1p1f1.QldFCP-2",
                   "FGOALS-g3.r4i1p1f1.QldFCP-2",
                   "EC-Earth3.r1i1p1f1.QldFCP-2",
                   "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2",
                   "CMCC-ESM2.r1i1p1f1.QldFCP-2",
                   "ACCESS-ESM1-5.r6i1p1f1.QldFCP-2",
                   "Ensemble Mean - ACS",
                   "Ensemble Mean - QldFCP-2-OC",
                   "Ensemble Mean - QldFCP-2")
tas_cmip6levels <- c("NorESM2-MM.r1i1p1f1.CMIP6",
                     "NCAR-CESM2.r1i1p1f1.CMIP6",
                     "MRI-ESM2-0.r1i1p1f1.CMIP6",
                     "MPI-ESM1-2-LR.r9i1p1f1.CMIP6",
                     "GISS-E2-1-G.r2i1p1f2.CMIP6",
                     "GFDL-ESM4.r1i1p1f1.CMIP6",
                     "FGOALS-g3.r4i1p1f1.CMIP6",
                     "EC-Earth3.r1i1p1f1.CMIP6",
                     "CNRM-ESM2-1.r1i1p1f2.CMIP6",
                     "CNRM-CM6-1-HR.r1i1p1f2.CMIP6",
                     "CMCC-ESM2.r1i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r40i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r20i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r6i1p1f1.CMIP6",
                     "ACCESS-CM2.r4i1p1f1.CMIP6",
                     "ACCESS-CM2.r2i1p1f1.CMIP6",
                     "Ensemble Mean - CMIP6.Ensemble.CMIP6")
tas_cmip6labels <- c("NorESM2-MM.r1i1p1f1.CMIP6",
                     "NCAR-CESM2.r1i1p1f1.CMIP6",
                     "MRI-ESM2-0.r1i1p1f1.CMIP6",
                     "MPI-ESM1-2-LR.r9i1p1f1.CMIP6",
                     "GISS-E2-1-G.r2i1p1f2.CMIP6",
                     "GFDL-ESM4.r1i1p1f1.CMIP6",
                     "FGOALS-g3.r4i1p1f1.CMIP6",
                     "EC-Earth3.r1i1p1f1.CMIP6",
                     "CNRM-ESM2-1.r1i1p1f2.CMIP6",
                     "CNRM-CM6-1-HR.r1i1p1f2.CMIP6",
                     "CMCC-ESM2.r1i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r40i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r20i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r6i1p1f1.CMIP6",
                     "ACCESS-CM2.r4i1p1f1.CMIP6",
                     "ACCESS-CM2.r2i1p1f1.CMIP6",
                     "Ensemble Mean - CMIP6")


tos_levels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                "EC-Earth3.r1i1p1f1.ACS",
                "CMCC-ESM2.r1i1p1f1.ACS",
                "ACCESS-ESM1-5.r6i1p1f1.ACS",
                "ACCESS-CM2.r4i1p1f1.ACS",
                "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC")
tos_labels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                "EC-Earth3.r1i1p1f1.ACS",
                "CMCC-ESM2.r1i1p1f1.ACS",
                "ACCESS-ESM1-5.r6i1p1f1.ACS",
                "ACCESS-CM2.r4i1p1f1.ACS",
                "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC")
tos_enslevels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                   "EC-Earth3.r1i1p1f1.ACS",
                   "CMCC-ESM2.r1i1p1f1.ACS",
                   "ACCESS-ESM1-5.r6i1p1f1.ACS",
                   "ACCESS-CM2.r4i1p1f1.ACS",
                   "NorESM2-MM.r1i1p1f1.QLD-QldFCP-2-OC",
                   "EC-Earth3.r1i1p1f1.QLD-QldFCP-2-OC",
                   "CNRM-CM6-1-HR.r1i1p1f2.QLD-QldFCP-2-OC",
                   "ACCESS-ESM1-5.r40i1p1f1.QLD-QldFCP-2-OC",
                   "ACCESS-ESM1-5.r20i1p1f1.QLD-QldFCP-2-OC",
                   "ACCESS-CM2.r2i1p1f1.QLD-QldFCP-2-OC",
                   "Ensemble Mean - ACS",
                   "Ensemble Mean - QLD-QldFCP-2-OC")
tos_enslabels <- c("NCAR-CESM2.r1i1p1f1.ACS",
                   "EC-Earth3.r1i1p1f1.ACS",
                   "CMCC-ESM2.r1i1p1f1.ACS",
                   "ACCESS-ESM1-5.r6i1p1f1.ACS",
                   "ACCESS-CM2.r4i1p1f1.ACS",
                   "NorESM2-MM.r1i1p1f1.QldFCP-2-OC",
                   "EC-Earth3.r1i1p1f1.QldFCP-2-OC",
                   "CNRM-CM6-1-HR.r1i1p1f2.QldFCP-2-OC",
                   "ACCESS-ESM1-5.r40i1p1f1.QldFCP-2-OC",
                   "ACCESS-ESM1-5.r20i1p1f1.QldFCP-2-OC",
                   "ACCESS-CM2.r2i1p1f1.QldFCP-2-OC",
                   "Ensemble Mean - ACS",
                   "Ensemble Mean - QldFCP-2-OC")
tos_cmip6levels <- c("NorESM2-MM.r1i1p1f1.CMIP6",
                     "NCAR-CESM2.r1i1p1f1.CMIP6",
                     "EC-Earth3.r1i1p1f1.CMIP6",
                     "CNRM-ESM2-1.r1i1p1f2.CMIP6",
                     "CNRM-CM6-1-HR.r1i1p1f2.CMIP6",
                     "CMCC-ESM2.r1i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r40i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r20i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r6i1p1f1.CMIP6",
                     "ACCESS-CM2.r4i1p1f1.CMIP6",
                     "ACCESS-CM2.r2i1p1f1.CMIP6",
                     "Ensemble Mean - CMIP6.Ensemble.CMIP6")
tos_cmip6labels <- c("NorESM2-MM.r1i1p1f1.CMIP6",
                     "NCAR-CESM2.r1i1p1f1.CMIP6",
                     "EC-Earth3.r1i1p1f1.CMIP6",
                     "CNRM-ESM2-1.r1i1p1f2.CMIP6",
                     "CNRM-CM6-1-HR.r1i1p1f2.CMIP6",
                     "CMCC-ESM2.r1i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r40i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r20i1p1f1.CMIP6",
                     "ACCESS-ESM1-5.r6i1p1f1.CMIP6",
                     "ACCESS-CM2.r4i1p1f1.CMIP6",
                     "ACCESS-CM2.r2i1p1f1.CMIP6",
                     "Ensemble Mean - CMIP6")

season_levels <- c("annual","spring","summer","autumn","winter",
                   "jan","feb","mar","apr","may","jun","jul","aug","sep","oct","nov","dec")
season_labels <- c("Annual","Spring","Summer","Autumn","Winter",
                   "Jan","Feb","Mar","Apr","May","Jun","Jul","Aug","Sep","Oct","Nov","Dec")

### Masks ####
### ...Masks ####
GBR_regions_merged <- sf::st_read("D:/Data/GIS/GBR_regions_merged/GBR_regions_merged.shp")
GBR_regions <- sf::st_read("D:/Data/GIS/Great_Barrier_Reef_Marine_Park_Management_Areas/Great_Barrier_Reef_Marine_Park_Management_Areas.shp")
QLD_mask <- sf::read_sf("D:/Data/GIS/QLD_coastline/Coastline.shp")
GCM_mask <- terra::rast("D:/Data/Masks/GBR_CMIP6_managementArea_mask.nc")
GCM_mask_df <- terra::as.data.frame(GCM_mask, xy=T, na.rm=T)
Reefs <- sf::st_read("D:/Data/GIS/QLD_reefs/QLD_reefs_fixed.shp")
GBRMPA <- sf::st_read("D:/Data/GIS/GBRMPA_Zoning_simplified/GBRMPA_ZoningMap.shp")
land_mask <- sf::st_read("D:/Data/GIS/ne_10m_land/ne_10m_land.shp")
landmask_PacificCentre <- sf::st_read("D:/Data/GIS/ne_10m_land/landmask_PacificCentre.shp")
AUS_coastline <- sf::read_sf("D:/Data/GIS/AUS_2021_AUST_SHP_GDA2020/AUS_2021_AUST_GDA2020.shp")

GBR_regions_clipped <- GBR_regions
GBR_regions_clipped <- st_transform(GBR_regions_clipped, st_crs(Reefs))
GBR_regions_clipped <- st_intersection(GBR_regions_clipped, Reefs)
