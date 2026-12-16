library(sf)
library(terra)
library(tidyverse)

ndvi_thresholds <- read_csv("output/ndvi_thresholds.csv")

lateral_flux_stations <- read_csv("input_tables/LateralFluxStations.csv")

for (i in 1:nrow(lateral_flux_stations)) {
  
  target_path <- paste0("data/GIS/DEM_analysis/",
                        lateral_flux_stations$analysis_id[i], "/", lateral_flux_stations$analysis_id[i],
                               "_elevation_3m_masked.tif")
  input_path <-  paste0(large_file_path, "naip/", lateral_flux_stations$NAIP_file[i])
  output_path <-  paste0(large_file_path, "waterMasks/", lateral_flux_stations$analysis_id[i], "_waterMask.tif")
  
  threshold_tab <- ndvi_thresholds %>% filter(site == lateral_flux_stations$site_id[i])
  threshold <- threshold_tab$threshold[1]
  
  # Read rasters -----------------------------------------------
  
  r <- rast(input_path)
  target <- rast(target_path)
  
  # Match CRS, resolution, extent, and alignment ----------------
  
  if (!same.crs(r, target)) {
    r <- project(r, target, method = "bilinear")
  } else {
    r <- resample(r, target, method = "bilinear")
  }
  
  # Apply threshold --------------------------------------------
  
  r_class <- ifel(r > threshold, 1, NA)
  
  # Visualize --------------------------------------------------
  
  # plot(r)
  plot(r_class)
  
  # Export -----------------------------------------------------
  
  writeRaster(
    r_class,
    output_path,
    datatype = "INT1U",
    overwrite = TRUE
  )
  
}

