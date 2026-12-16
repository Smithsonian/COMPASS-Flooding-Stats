# Iterate through sites
library(tidyverse)
library(sf)
library(maptiles)
library(terra)

lateral_flux_stations <- read_csv("input_tables/LateralFluxStations.csv")

emp_distributions <- read_csv("output/NASA/tabs/flood_probailities.csv")

output_table_list <- list()

large_file_path <- "/Volumes/LaCie/COMPASS_hydrology/"

# Create output directory
dir.create("footprint_maps", recursive = TRUE, showWarnings = FALSE)

# Map settings
buffer_frac <- 0.25
footprint_alpha <- 0.5

dem_colors <- gray.colors(100, start = 0.1, end = 0.95)
footprint_colors <- hcl.colors(100, "Inferno", rev = FALSE)

# ------------------------------------------------------------
# Iterate through sites
# ------------------------------------------------------------

for (i in seq_len(nrow(lateral_flux_stations))) {
  
  temp_site_id <- lateral_flux_stations$analysis_id[i]
  
  print(paste0(temp_site_id, " analysing ... "))
  
  site_path <- paste0(
    "data/GIS/DEM_analysis/",
    temp_site_id, "/"
  )
  
  # ----------------------------------------------------------
  # Load spatial data
  # ----------------------------------------------------------
  
  # Original DEM
  dem <- terra::rast(
    paste0(site_path, temp_site_id, "_elevation_3m_masked.tif")
  )
  
  # Watershed
  watershed <- terra::rast(
    paste0(site_path, temp_site_id, "_flume_watershed.tif")
  )
  
  # Snapped pour point
  pour_point <- read_sf(
    paste0(site_path, temp_site_id, "_flume_snapped.shp")
  )
  
  # Water mask
  waterMask <- terra::rast(
    paste0(
      large_file_path,
      "waterMasks/",
      temp_site_id,
      "_waterMask.tif"
    )
  )
  
  # ----------------------------------------------------------
  # Load flux tower footprint if available
  # ----------------------------------------------------------
  if (! is.na(lateral_flux_stations$FluxTowerFootprint[i])) {
        
    flux_tower_footprint <- read_sf(paste0("data/EC_footprints/",
                                           lateral_flux_stations$FluxTowerFootprint[i]
                                           )) %>%
          st_make_valid()
  
  }
        

  
  
  # ----------------------------------------------------------
  # Clip rasters by watershed
  # ----------------------------------------------------------
  
  flume_dem <- terra::mask(dem, watershed)
  flume_watermask <- terra::mask(waterMask, watershed)
  
  # Subset empirical flood elevation distribution
  probability_table <- emp_distributions %>%
    filter(site_id == lateral_flux_stations$site_id[i])
  
  if (nrow(probability_table) == 0) {
    
    warning(paste("No flood elevations for", temp_site_id))
    next
    
  }
  
  temp_rast_list <- list()
  pixel_vect <- numeric(nrow(probability_table))
  
  pb <- txtProgressBar(
    min = 0,
    max = nrow(probability_table),
    style = 3
  )
  
  # ----------------------------------------------------------
  # Iterate through flood elevations
  # ----------------------------------------------------------
  
  for (j in seq_len(nrow(probability_table))) {
    
    # Classify cells below flood elevation
    below_flood_line <- terra::ifel(
      flume_dem < probability_table$flood_elevation[j],
      1,
      NA
    )
    
    # Segment connected flooded areas
    segmented_floods <- terra::patches(below_flood_line)
    
    # Identify segment connected to pour point
    which_patch <- terra::extract(
      segmented_floods,
      pour_point
    )
    
    # Subset to connected flooded area
    connected_floods <- below_flood_line
    
    if (is.na(which_patch$patches[1])) {
      
      # Pour point is not flooded
      connected_floods[] <- NA
      
    } else {
      
      connected_floods[
        segmented_floods != which_patch$patches[1]
      ] <- NA
      
    }
    
    # Remove standing water
    connected_floods <- terra::mask(
      connected_floods,
      flume_watermask
    )
    
    # Add to raster list
    temp_rast_list[[j]] <- connected_floods
    
    # Calculate flooded area
    areas <- terra::cellSize(
      connected_floods,
      unit = "m"
    )
    
    floodAreas <- terra::mask(
      areas,
      connected_floods
    )
    
    number_of_pixels_m2 <- sum(
      terra::values(floodAreas),
      na.rm = TRUE
    )
    
    pixel_vect[j] <- number_of_pixels_m2
    
    # Update progress bar
    setTxtProgressBar(pb, j)
    
  } # End flood elevation loop
  
  close(pb)
  
  # ----------------------------------------------------------
  # Save area versus flood elevation output
  # ----------------------------------------------------------
  
  probability_table_out <- probability_table %>%
    mutate(
      area_m2 = pixel_vect,
      analysis_id = temp_site_id
    )
  
  output_table_list[[i]] <- probability_table_out
  
  # ----------------------------------------------------------
  # Calculate footprint probability surface
  # ----------------------------------------------------------
  
  temp_rast_stack <- terra::rast(temp_rast_list)
  
  temp_rast_stack[is.na(temp_rast_stack)] <- 0
  
  # Proportion of flood elevations at which each pixel is flooded
  prob_surface <- terra::app(
    temp_rast_stack,
    fun = mean,
    na.rm = TRUE
  )
  
  prob_surface[prob_surface == 0] <- NA
  
  terra::writeRaster(
    prob_surface,
    paste0(site_path, temp_site_id, "_footprint.tif"),
    overwrite = TRUE
  )
  
  # ----------------------------------------------------------
  # Project spatial layers for mapping
  # ----------------------------------------------------------
  
  map_crs <- "EPSG:3857"
  
  dem_proj <- terra::project(
    dem,
    map_crs,
    method = "bilinear"
  )
  
  prob_proj <- terra::project(
    prob_surface,
    map_crs,
    method = "near"
  )
  
  pour_point_proj <- pour_point %>%
    st_transform(map_crs)
  
  flux_tower_footprint_proj <- NULL
  
  if (!is.null(flux_tower_footprint)) {
    
    flux_tower_footprint_proj <- flux_tower_footprint %>%
      st_transform(map_crs)
    
  }
  
  # ----------------------------------------------------------
  # Calculate common map extent
  # ----------------------------------------------------------
  
  # Skip mapping if there are no flooded pixels
  if (all(is.na(terra::values(prob_proj)))) {
    
    warning(paste("No flooded pixels for", temp_site_id))
    next
    
  }
  
  e <- terra::ext(terra::trim(prob_proj))
  
  # Include pour point in map extent
  e <- terra::union(
    e,
    terra::ext(terra::vect(pour_point_proj))
  )
  
  # Include flux tower footprint in map extent, if available
  if (!is.null(flux_tower_footprint_proj)) {
    
    e <- terra::union(
      e,
      terra::ext(terra::vect(flux_tower_footprint_proj))
    )
    
  }
  
  # Add padding
  dx <- (e[2] - e[1]) * buffer_frac
  dy <- (e[4] - e[3]) * buffer_frac
  
  map_extent <- terra::ext(
    e[1] - dx,
    e[2] + dx,
    e[3] - dy,
    e[4] + dy
  )
  
  # Convert extent to polygon with explicit CRS for maptiles
  map_extent_sf <- terra::as.polygons(
    map_extent,
    crs = map_crs
  ) %>%
    st_as_sf()
  
  # Crop DEM to mapping extent
  dem_proj <- terra::crop(
    dem_proj,
    map_extent
  )
  
  # ----------------------------------------------------------
  # Download satellite basemap
  # ----------------------------------------------------------
  
  basemap <- maptiles::get_tiles(
    x = map_extent_sf,
    provider = "Esri.WorldImagery",
    crop = TRUE,
    zoom = 17
  )
  
  basemap_proj <- terra::project(
    basemap,
    map_crs
  )
  
  # ----------------------------------------------------------
  # Define reusable plotting functions
  # ----------------------------------------------------------
  
  # Plot lateral flux footprint
  plot_lateral_footprint <- function() {
    
    plot(
      prob_proj,
      add = TRUE,
      col = footprint_colors,
      alpha = footprint_alpha,
      range = c(0, 1),
      legend = TRUE,
      plg = list(
        title = "Flood event\nfraction",
        cex = 1
      )
    )
    
  }
  
  # Plot flux tower footprint
  plot_tower_footprint <- function() {
    
    if (!is.null(flux_tower_footprint_proj)) {
      
      plot(
        st_geometry(flux_tower_footprint_proj),
        add = TRUE,
        border = "cyan",
        col = adjustcolor("cyan", alpha.f = 0.15),
        lwd = 2
      )
      
    }
    
  }
  
  # Plot sensor location
  plot_sensor <- function() {
    
    points(
      pour_point_proj,
      pch = 24,
      cex = 1.6,
      bg = "white",
      col = "black",
      lwd = 1.5
    )
    
  }
  
  # Plot scale bar
  plot_scalebar <- function() {
    
    terra::sbar(
      type = "bar",
      below = "meters",
      cex = 0.7
    )
    
  }
  
  # Plot footprint legend
  plot_footprint_legend <- function(text_color = "black") {
    
    if (!is.null(flux_tower_footprint_proj)) {
      
      legend(
        "topright",
        legend = c(
          "Sensor location",
          "Flux tower footprint"
        ),
        pch = c(24, NA),
        lty = c(NA, 1),
        lwd = c(1.5, 2),
        col = c("black", "cyan"),
        pt.bg = c("white", NA),
        bty = "n",
        cex = 0.8,
        text.col = text_color
      )
      
    } else {
      
      legend(
        "topright",
        legend = "Sensor location",
        pch = 24,
        col = "black",
        pt.bg = "white",
        bty = "n",
        cex = 0.8,
        text.col = text_color
      )
      
    }
    
  }
  
  # ==========================================================
  # FIGURE 1: Satellite imagery + footprints
  # ==========================================================
  
  png(
    paste0(
      "footprint_maps/",
      temp_site_id,
      "_footprint_map.png"
    ),
    width = 2000,
    height = 2000,
    res = 300
  )
  
  terra::plotRGB(
    basemap_proj,
    ext = map_extent,
    mar = c(2, 2, 2, 4)
  )
  
  plot_lateral_footprint()
  plot_tower_footprint()
  plot_sensor()
  plot_scalebar()
  plot_footprint_legend(text_color = "white")
  
  dev.off()
  
  # ==========================================================
  # FIGURE 2: Original DEM
  # ==========================================================
  
  png(
    paste0(
      "footprint_maps/",
      temp_site_id,
      "_DEM_map.png"
    ),
    width = 2000,
    height = 2000,
    res = 300
  )
  
  plot(
    dem_proj,
    col = dem_colors,
    ext = map_extent,
    mar = c(2, 2, 2, 4),
    axes = FALSE,
    legend = TRUE,
    plg = list(
      title = "Elevation (m)",
      cex = 1
    )
  )
  
  plot_sensor()
  plot_scalebar()
  
  dev.off()
  
  # ==========================================================
  # FIGURE 3: Original DEM + footprints
  # ==========================================================
  
  png(
    paste0(
      "footprint_maps/",
      temp_site_id,
      "_DEM_footprint_map.png"
    ),
    width = 2000,
    height = 2000,
    res = 300
  )
  
  # Grayscale DEM background
  plot(
    dem_proj,
    col = dem_colors,
    ext = map_extent,
    mar = c(2, 2, 2, 4),
    axes = FALSE,
    legend = FALSE
  )
  
  plot_lateral_footprint()
  plot_tower_footprint()
  plot_sensor()
  plot_scalebar()
  plot_footprint_legend()
  
  dev.off()
  
  print(paste0(temp_site_id, " complete."))
  
} # End site iteration loop

# ------------------------------------------------------------
# Combine output tables
# ------------------------------------------------------------

output_table <- bind_rows(output_table_list)

write_csv(output_table, "output/NASA/tabs/empirical_flood_heights_vs_areas.csv")
output_table <- read_csv("output/NASA/tabs/empirical_flood_heights_vs_areas.csv")


datum_vis <- read_csv("output/NASA/tabs/datums_output.csv") %>% 
  mutate(Datum = recode(Datum, "HHA" =  "HAT",
                        "HHS" = "MHHWS", 
                        "HH" = "MHHW", 
                        "LH"= "MLHW")) %>% 
  filter(Datum %in% c("HOT", "HAT", "MHHWS", "MHHW", "MLHW"))

ggplot(output_table, aes(x = flood_elevation, y = area_m2)) +
  geom_point() +
  geom_line(aes(group = analysis_id)) +
  geom_vline(data = datum_vis, aes(xintercept=meters, lty = Datum, color = Datum)) +
  facet_wrap(.~site_id, scale = "free") +
  ylab(expression("Area (m"^2*")"))  +
  xlab("Flood Elevation (m NAVD88)") +
  scale_y_continuous(labels = scales::comma)

ggsave("Flood Elevation Versus Bathtub Area.jpg")

# Iterate through sites

# Filter by site id

# Approx areas at tidal datum
output_list_1 <- list()
output_list_2 <- list()

for (i in 1:nrow(lateral_flux_stations)) {
  
  # Load up DEM
  hydrograph <- output_table %>% 
    filter(analysis_id ==  lateral_flux_stations$analysis_id[i])
  
  site_datums <- datum_vis %>% 
    filter(site_id == lateral_flux_stations$site_id[i]) %>% 
    mutate(analysis_id = lateral_flux_stations$analysis_id[i])
  
  area_per_datum_fun <- splinefun(
    x = hydrograph$flood_elevation,
    y = hydrograph$area_m2,
    method = "monoH.FC"
  )
  
  area_per_wl_deriv <- area_per_datum_fun(hydrograph$flood_elevation, deriv=1)
  
  area_per_datum <- area_per_datum_fun(site_datums$meters)
  area_per_datum_deriv <- area_per_datum_fun(site_datums$meters, deriv=1)
  
  site_datums$area_m2 <- area_per_datum
  site_datums$deriv <- area_per_datum_deriv
  
  hydrograph$deriv <- area_per_wl_deriv
  
  output_list_1[[i]] <- site_datums
  output_list_2[[i]] <- hydrograph
  
}

datum_areas <- bind_rows(output_list_1)
hydrographs <- bind_rows(output_list_2)

Uncertainty_4cm <- hydrographs %>% 
  filter(! grepl("_alt", analysis_id)) %>% 
  mutate(y_sd = sqrt(0.04^2*deriv^2),
         ymin = qnorm(0.1, area_m2, y_sd),
         ymax = qnorm(0.9, area_m2, y_sd),
         xmin = qnorm(0.1, flood_elevation, 0.04),
         xmax = qnorm(0.9, flood_elevation, 0.04)
         ) %>% 
  group_by(analysis_id) %>% 
  mutate(max_area = max(area_m2)) %>% 
  mutate(ymin = ifelse(ymin<0, 0, ymin),
         ymax = ifelse(ymax>max_area, max_area, ymax))
 
datum_uncertainty <- datum_areas %>% 
  mutate(y_sd = sqrt(0.04^2*deriv^2),
         ymin = qnorm(0.1, area_m2, y_sd),
         ymax = qnorm(0.9, area_m2, y_sd),
         xmin = qnorm(0.1, meters, 0.04),
         xmax = qnorm(0.9, meters, 0.04)
         )

datum_uncertainty_pct <- datum_uncertainty %>% 
  group_by(analysis_id) %>% 
  mutate(max_area = max(area_m2)) %>% 
  ungroup() %>% 
  mutate(area_sd_pct = y_sd / max_area * 100,)

write_csv(datum_uncertainty_pct, "datum_areas_info_output.csv")

library(gganimate)
library(gifski)


# output_table_animate <- datum_uncertainty %>% 
#   filter(! grepl("_alt", analysis_id))

# site_limits <- Uncertainty_4cm %>%
#   filter(! grepl("_alt", analysis_id)) %>% 
#   group_by(site_id) %>%
#   summarise(
#     x_min = min(flood_elevation, na.rm = TRUE),
#     x_max = max(flood_elevation, na.rm = TRUE),
#     y_min = min(area_m2, na.rm = TRUE),
#     y_max = max(area_m2, na.rm = TRUE),
#     .groups = "drop"
#   )

uncertainty <- Uncertainty_4cm %>%
  rename(
    x = flood_elevation,
    y = area_m2,
  ) %>% 
  group_by(analysis_id) %>% 
  mutate(frame = 1:n())

# uncertainty <- uncertainty %>%
#   left_join(site_limits, by = "site_id")

datum_vis <- read_csv("output/NASA/tabs/datums_output.csv") %>% 
  mutate(Datum = recode(Datum, "HHA" =  "HAT",
                        "HHS" = "MHHWS", 
                        "HH" = "MHHW", 
                        "LH"= "MLHW")) %>% 
  filter(Datum %in% c("HOT", "HAT", "MHHWS", "MHHW", "MLHW")) %>% 
  filter(site_id == "GCREW")

ggplot(output_table %>% filter(analysis_id == "GCREW"), aes(x = flood_elevation, y = area_m2)) +
  geom_point() +
  geom_line(aes(group = analysis_id)) +
  geom_vline(data = datum_vis, aes(xintercept=meters, lty = Datum, color = Datum)) +
  facet_wrap(.~site_id, scale = "free") +
  ylab(expression("Area (m"^2*")"))  +
  xlab("Flood Elevation (m NAVD88)") +
  scale_y_continuous(labels = scales::comma) +
  theme_minimal()

ggsave("GCREW hydrograph.jpg", height = 4.25, width = 6)


p <- ggplot(Uncertainty_4cm %>% 
              select(-flood_probability) %>% 
              filter(analysis_id == "GCREW"),
            aes(x = flood_elevation, y = area_m2)
            ) +
  
  # horizontal ribbon: output uncertainty
  geom_hline(
    data = uncertainty %>% filter(analysis_id == "GCREW"),
    aes(
      yintercept = ymin,
      group = site_id
    ),
    # inherit.aes = FALSE,
    color = "firebrick"
    #alpha = 0.2
  ) +
  
  geom_hline(
    data = uncertainty %>% filter(analysis_id == "GCREW"),
    aes(
      yintercept = ymax,
      group = site_id
    ),
    # inherit.aes = FALSE,
    color = "firebrick"
    #alpha = 0.2
  ) +
  # # Horizontal ribbon: output uncertainty
  # geom_rect(
  #   data = uncertainty,
  #   aes(
  #     xmin = -Inf,
  #     xmax = Inf,
  #     ymin = ymin,
  #     ymax = ymax,
  #     group = site_id
  #   ),
  #   inherit.aes = FALSE,
  #   fill = "firebrick",
  #   alpha = 0.2
  # ) +
  # 
  # Static relationship
  geom_line() +
  
  # Moving central estimate
  geom_point(
    data = uncertainty %>% filter(analysis_id == "GCREW"),
    aes(x = x, y = y),
    size = 3
  ) +
  
  facet_wrap(~site_id, scale = "free") +
  theme_minimal() +
  
  transition_time(frame) +
  ease_aes("linear") +
  
  ylab("Area (m2)")  +
  xlab("Flood Elevation (m NAVD88)") +
  scale_y_continuous(labels = scales::comma)

animation <- animate(
  p,
  nframes = 150,
  fps = 15,
  width = 600,
  height = 600,
  res = 120,
  renderer = gifski_renderer()
)

anim_save("uncertainty_animation.gif", animation)  


