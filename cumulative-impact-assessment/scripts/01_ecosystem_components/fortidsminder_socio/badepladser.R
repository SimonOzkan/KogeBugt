############## Fritidsdykning

# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

# Hent tilgængelige project paths
PATHS <- set_project_paths()

## Hent fritidsdykkersteder

fritidsdyk <- st_read(file.path(PATHS$input_pressure, "fritidsdykning","Fritidsdykning.shp")) %>%
  st_transform(, crs = target_crs) 
