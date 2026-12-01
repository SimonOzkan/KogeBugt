library(dplyr)
library(ggplot2)
library(terra)
library(sf)



setwd("C:/Users/SIO/OneDrive - NIVA/Projekter/2026/tikta/tikta_testing/CEA")

#### 2025 pressures
MM3_pressures <- read.table("CEA_input_data\\pressures_2025.csv", sep=",", header=T) 


MM3_EC <- read.table("CEA_input_data\\ecocomps.csv", sep=",", header=T)

layer_type <- "PRESSURE"
#layer_type <- "WADDEN_ECOSYSTEM" # we will add this information to the layer name - it makes it easier to get an overview in Tikta
df <- MM3_pressures
layer_names <- names(df)
layer_names <- layer_names[!layer_names %in% c("x","y")]

##### create tif for pressure and EC layers for all of Europe
### Loop over all layers, save ALL data to tif --------- ####

for(i in 1:length(layer_names)){
  
  layeri <- layer_names[i]
  
  # get the data for the selected layer
  dfi <- df[,c("x","y",layeri)]
  
  # create a raster from the x,y,z data
  r <- terra::rast(dfi, crs="EPSG:3035")
  
  # replace the dots (.) in the layer name (cosmetic)
  names(r) <- names(r) %>% 
    stringr::str_replace_all("\\.", " ")
  names(r) <- paste0(layer_type, " ", names(r))
  
  # use underscore for file names
  filename_tif <- names(r) %>%
    stringr::str_replace_all(" ", "_")
  filename_tif <- paste0("CEA2.0\\EU\\P_2025\\", filename_tif, ".tif")
  
  terra::writeRaster(r, filename_tif, overwrite=T)
  
  message("Saved (all data): ", layeri, " (", i, "/", length(layer_names), ")")
}


#--------- Same but only North-Sea Area data ----------## 

grid_minus_land <- st_read("assessment grid 100x20km/assessment_grid_100_20_minus_land.shp")
grid_north_sea <- grid_minus_land %>%
  filter(Region == "North-east Atlantic Ocean",
         Subregn %in% c("Greater North Sea, incl. the Kattegat and the English Channel"))
# Convert grid_north_sea to terra vector (reproject to EPSG:3035 to match rasters)
north_sea_vect <- grid_north_sea %>%
  st_transform(crs = 3035) %>%
  terra::vect()

# Loop over all layers, crop + mask to North Sea, save to tif/NorthSea
for(i in 1:length(layer_names)){
  
  layeri <- layer_names[i]
  
  # get the data for the selected layer
  dfi <- df[, c("x","y", layeri)]
  
  # create a raster from the x,y,z data
  r <- terra::rast(dfi, crs="EPSG:3035")
  
  # crop to North Sea extent, then mask to polygon shape
  r_ns <- terra::crop(r, north_sea_vect) %>%
    terra::mask(north_sea_vect)
  
  # replace the dots (.) in the layer name (cosmetic)
  names(r_ns) <- names(r_ns) %>%
    stringr::str_replace_all("\\.", " ")
  names(r_ns) <- paste0(layer_type, " ", names(r_ns))
  
  # use underscore for file names
  filename_tif_ns <- names(r_ns) %>%
    stringr::str_replace_all(" ", "_")
  filename_tif_ns <- paste0("CEA2.0\\NorthSea\\P_2025\\", filename_tif_ns, ".tif")
  
  terra::writeRaster(r_ns, filename_tif_ns, overwrite=T)
  
  message("Saved (North Sea): ", layeri, " (", i, "/", length(layer_names), ")")
}


########################################### WADDEN SEA ############################################

wadden <- st_read("CEA_input_data\\Wadden_Sea\\worldheritagemarineprogramme\\worldheritagemarineprogramme.shp")

wadden_vect <- wadden %>%
  st_transform(.,crs = 3035) %>%
  terra::vect(.)


# Loop over all layers, crop + mask to Wadden Sea, save to tif
for(i in 1:length(layer_names)){
  
  layeri <- layer_names[i]
  
  # get the data for the selected layer
  dfi <- df[, c("x","y", layeri)]
  
  # create a raster from the x,y,z data
  r <- terra::rast(dfi, crs="EPSG:3035")
  
  # crop to Wadden extent, then mask
  r_wadden <- terra::crop(r, wadden_vect) %>%
    terra::mask(wadden_vect)
  
  # replace the dots (.) in the layer name (cosmetic)
  names(r_wadden) <- names(r_wadden) %>%
    stringr::str_replace_all("\\.", " ")
  names(r_wadden) <- paste0(layer_type, " ", names(r_wadden))
  
  # use underscore for file names
  filename_tif_wadden <- names(r_wadden) %>%
    stringr::str_replace_all(" ", "_")
  filename_tif_wadden <- paste0("CEA2.0\\WaddenSea\\P_2025\\", filename_tif_wadden, ".tif")
  
  terra::writeRaster(r_wadden, filename_tif_wadden, overwrite=T)
  
  message("Saved (Wadden Sea): ", layeri, " (", i, "/", length(layer_names), ")")
}



#### find all max values for all of Europe pressures for tikta normalization


temp <- list.files(
  path    = "CEA2.0/WaddenSea/P_2025",  
  pattern = "\\.tif$",                      
  full.names = TRUE                          
)


# tom dataframe
min_max_values <- data.frame(
  name = character(),
  min = numeric(),
  max = numeric(),
  stringsAsFactors = FALSE
)

# Loop over dataframes
for (i in 1:length(temp)){
  file_i <- temp[i]
  
  r <- terra::rast(file_i)
  
  min_val <- terra::global(r, "min", na.rm = TRUE)[[1]]
  
  max_val <- terra::global(r, "max", na.rm = TRUE)[[1]]
  
  layer_name <- basename(file_i) %>%
    stringr::str_remove("\\.tif$") 
    #stringr::str_replace(.,"PRESSURE","Pressure")
  
  #tilføj til dataframe
  min_max_values <- rbind(min_max_values,data.frame(
    name = layer_name,
    min = min_val,
    max = max_val
  ))
  
}


min_max_values <- min_max_values %>%
  mutate(transform = case_when(
    name %in% c("PRESSURE_Bottom_pH", "PRESSURE_Bottom_temperature", "PRESSURE_Input_of_hazardous_substances",
                "PRESSURE_Inputs_of_nutrients", "PRESSURE_Surface_pH","PRESSURE_Surface_temperature"  ) ~ "none",
    .default = "log"
  ))


write.table(min_max_values, file = "CEA2.0/WaddenSea/min_max_values_wadden_iso.csv", row.names = FALSE,sep = ";")
