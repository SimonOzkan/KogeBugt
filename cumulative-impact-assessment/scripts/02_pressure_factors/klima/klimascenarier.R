###### Klimaforandringer temperatur #############

# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

# Hent tilgængelige project paths
PATHS <- set_project_paths()



folder_name_ssp245_north<- file.path(PATHS$input_pressure, "klimaforandringer","ssp245_north")

#folder_name_ssp245_baltic<- file.path(PATHS$input_pressure, "klimaforandringer","ssp245_baltic")
folder_name_ssp126_north<- file.path(PATHS$input_pressure, "klimaforandringer","ssp126_north")

folder_name_ssp126_baltic<- file.path(PATHS$input_pressure, "klimaforandringer","ssp126_baltic")

## ------------------------------------------------------------------
## Hjælpefunktion: indlæs rasters for området
## ------------------------------------------------------------------
load_climate_raster <- function(folder, parameter) {
  tif_files <- list.files(folder, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
  if (length(tif_files) == 0) { warning("Ingen .tif i: ", folder); return(NULL) }
  
  keep     <- stringr::str_detect(basename(tif_files),
                                  stringr::regex(parameter, ignore_case = TRUE))
  selected <- tif_files[keep]
  if (length(selected) == 0) { warning("Ingen filer med '", parameter, "' i: ", folder); return(NULL) }
  
  r <- terra::rast(selected)
  names(r) <- tools::file_path_sans_ext(basename(selected))   # navngiv lag efter fil
  r
}
## ------------------------------------------------------------------
## Indlæs 
## ------------------------------------------------------------------

# minmax_tabel <- read.csv(file.path(PATHS$input_pressure, "klimaforandringer","ssp245","delta_minmax_fuldt_omraade.csv"))

ph_north_ssp245 <- load_climate_raster(folder = folder_name_ssp245_north, parameter = "pH" )
temp_north_ssp245 <- load_climate_raster(folder = folder_name_ssp245_north, parameter = "thetao")

ph_north_ssp126 <- load_climate_raster(folder = folder_name_ssp126_north, parameter = "pH" )
temp_north_ssp126 <- load_climate_raster(folder = folder_name_ssp126_north, parameter = "thetao")


ph_baltic_ssp126<- load_climate_raster(folder = folder_name_ssp126_baltic, parameter = "pH" )
temp_baltic_ssp126 <- load_climate_raster(folder = folder_name_ssp126_baltic, parameter = "thetao")


# Finder min og max for baltic sea som anvendes til normalisering


# pH min og max
nm_ph <- names(ph_north_ssp126)

lag <- function(dybde, aar) ph_north_ssp126[[grep(paste0(dybde, ".*", aar), nm_ph)]]

ph_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(ph_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")

min_max_ph_north <- terra::global(ph_delta, "range", na.rm = TRUE)


# Temperature min og max
nm_temp <- names(temp_north_ssp126)

lag <- function(dybde, aar) temp_north_ssp126[[grep(paste0(dybde, ".*", aar), nm_temp)]]

temp_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(temp_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")


min_max_temp_north <- terra::global(temp_delta, "range", na.rm = TRUE)



##### min max for scenarie ssp245 for at sammenligne ############


# pH min og max
nm_ph <- names(ph_north_ssp245)

lag <- function(dybde, aar) ph_north_ssp245[[grep(paste0(dybde, ".*", aar), nm_ph)]]

ph_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(ph_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")

min_max_ph_north_245 <- terra::global(ph_delta, "range", na.rm = TRUE)


# Temperature min og max
nm_temp <- names(temp_north_ssp245)

lag <- function(dybde, aar) temp_north_ssp245[[grep(paste0(dybde, ".*", aar), nm_temp)]]

temp_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(temp_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")


min_max_temp_north_245 <- terra::global(temp_delta, "range", na.rm = TRUE)



##### min max for Østerseøn for at sammenligne ############


# pH min og max
nm_ph <- names(ph_baltic_ssp126)

lag <- function(dybde, aar) ph_baltic_ssp126[[grep(paste0(dybde, ".*", aar), nm_ph)]]

ph_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(ph_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")

min_max_ph_baltic_126 <- terra::global(ph_delta, "range", na.rm = TRUE)


# Temperature min og max
nm_temp <- names(temp_baltic_ssp126)

lag <- function(dybde, aar) temp_baltic_ssp126[[grep(paste0(dybde, ".*", aar), nm_temp)]]

temp_delta <- c(
  lag("bottom", "2025") - lag("bottom", "baseline"),
  lag("bottom", "2050") - lag("bottom", "baseline"),
  lag("d5",     "2025") - lag("d5",     "baseline"),
  lag("d5",     "2050") - lag("d5",     "baseline")
)
names(temp_delta) <- c("bottom_2025", "bottom_2050", "d5_2025", "d5_2050")


min_max_temp_baltic_126 <- terra::global(temp_delta, "range", na.rm = TRUE)




## Projicer og fill raster lag til Koge

proj_climate <- function(r) {
  r_proj <- terra::project(r, grid_raster, method = "bilinear")   # alle lag på én gang
  
  lag <- lapply(names(r_proj), function(n) {
    fill_na(r_proj[[n]], grid_raster, w = 3)                       # fyld huller lag for lag
  })
  
  terra::rast(lag)
}


ph_koge_2025     <- proj_climate(ph_north_ssp126$ssp126_pH_bottom_2025)
ph_koge_baseline    <- proj_climate(ph_north_ssp126$ssp126_pH_bottom_baseline)
ph_koge_bund <- ph_koge_2025-ph_koge_baseline

temp_koge <- proj_climate(temp_north)

### Finder absolut max for østersøen som anvendes til max


delta_norm_temp <- function(r, max) {
  terra::clamp(r / max , 0, 1)
}

# temperature
temp_bot_norm_2025 <- delta_norm_temp(temp_koge$ssp245_thetao_bottom_2025-temp_koge$ssp245_thetao_bottom_baseline, max = min_max_temp["bottom_2025", "max"])
temp_bot_norm_2050 <- delta_norm_temp(temp_koge$ssp245_thetao_bottom_2050-temp_koge$ssp245_thetao_bottom_baseline, max = min_max_temp["bottom_2050", "max"])

temp_surf_norm_2025 <- delta_norm_temp(temp_koge$ssp245_thetao_d5_2025-temp_koge$ssp245_thetao_d5_baseline, max = min_max_temp["d5_2025", "max"])
temp_surf_norm_2050 <- delta_norm_temp(temp_koge$ssp245_thetao_d5_2050-temp_koge$ssp245_thetao_d5_baseline, max = min_max_temp["d5_2050", "max"])

# pH
# For pH er det  forsuring der anses som "forringelse" og derfor anvendes min, da min netop er et fald i pH

delta_norm_ph <- function(r, mn) {
  terra::clamp( r / mn , 0, 1)
}


ph_bot_norm_2025 <- delta_norm_ph(ph_koge$ssp245_pH_bottom_2025-ph_koge$ssp245_pH_bottom_baseline, mn = min_max_ph["bottom_2025","min"])
ph_bot_norm_2050 <- delta_norm_ph(ph_koge$ssp245_pH_bottom_2050-ph_koge$ssp245_pH_bottom_baseline, mn =min_max_ph["bottom_2050","min"])

ph_surf_norm_2025 <- delta_norm_ph(ph_koge$ssp245_pH_d5_2025-ph_koge$ssp245_pH_d5_baseline, mn = min_max_ph["d5_2025","min"])
ph_surf_norm_2050 <- delta_norm_ph(ph_koge$ssp245_pH_d5_2050-ph_koge$ssp245_pH_d5_baseline, mn = min_max_ph["d5_2050","min"])

klima_stack <- c(temp_bot_norm_2025,  temp_bot_norm_2050,
                 temp_surf_norm_2025, temp_surf_norm_2050,
                 ph_bot_norm_2025,    ph_bot_norm_2050,
                 ph_surf_norm_2025,   ph_surf_norm_2050)

rast_save <- function(raster,climate) {
  
  terra::writeRaster(raster,
                     file.path(PATHS$output_pressure_tif, "klimaforandringer",paste0(climate,".tif")),
                     overwrite = TRUE)
}
rast_save(raster = temp_bot_norm_2025,climate = "temp_bot_2025_norm")
rast_save(raster = temp_bot_norm_2050,climate = "temp_bot_2050_norm")

rast_save(raster = temp_surf_norm_2025,climate = "temp_surf_norm_2025")
rast_save(raster = temp_surf_norm_2050,climate = "temp_surf_norm_2050")

rast_save(raster = ph_bot_norm_2025,climate = "ph_bot_norm_2025")
rast_save(raster = ph_bot_norm_2050,climate = "ph_bot_norm_2050")

rast_save(raster = ph_surf_norm_2025,climate = "ph_surf_norm_2025")
rast_save(raster = ph_surf_norm_2050,climate = "ph_surf_norm_2050")


### kun for de normaliserede plots
rast_to_spat_plot <- function(raster){
  
  r_i <- raster
    
    name_plot_save <- names(r_i)
  
  names(r_i)[1] <- "value"
  # make sf 
  sf_r_i <- r_i %>%
    terra::as.polygons(dissolve = FALSE) %>%
    st_as_sf()%>%
    st_make_valid()
  
  ### plot
  
  map_climate <- ggplot() +
    geom_spatraster_rgb(data = tiles, maxcell = 5e6) +                     # baggrund: relief
    geom_sf(data = sf_r_i, aes(fill = value, color = after_scale(fill))) +
    color_viridis+
    boundary+
    theme_minimal()+
    my_theme+
    north_arrow+
    scale_bar
  
  
  gem_trim(map_climate,
           file.path(PATHS$output_pressure_png, "klimaforandringer",save_dir, paste0(name_plot_save,".png")),
           dpi = 360, width_cm = 18)
  
}


### kun for de normaliserede plots
rast_to_spat_plot <- function(raster){
  
  for (nm_i in names(raster)){
    
    r_i <- raster[[nm_i]]
    names(r_i) <- "value"

  # make sf 
  sf_r_i <- r_i %>%
    terra::as.polygons(dissolve = FALSE) %>%
    st_as_sf()%>%
    st_make_valid()
  
  ### plot
  
  map_climate <- ggplot() +
    geom_spatraster_rgb(data = tiles, maxcell = 5e6) +                     # baggrund: relief
    geom_sf(data = sf_r_i, aes(fill = value, color = after_scale(fill))) +
    color_viridis+
    boundary+
    theme_minimal()+
    my_theme+
    north_arrow+
    scale_bar
  
  
  gem_trim(map_climate,
           file.path(PATHS$output_pressure_png, "klimaforandringer",paste0(nm_i,".png")),
           dpi = 360, width_cm = 18)
  }
}

rast_to_spat_plot(klima_stack)

