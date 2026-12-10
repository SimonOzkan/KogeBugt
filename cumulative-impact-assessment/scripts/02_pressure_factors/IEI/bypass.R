#----------------------------------- Bypass ----------------------- ##
source(here::here("scripts/00_setup.R"))
PATHS <- set_project_paths()

## ------------------------------------------------------------------
## Hent Bypass data fra WFS
## ------------------------------------------------------------------

wfs_url_bypass <- "https://gisportal.mst.dk/server/services/ekstern/KDI_Bypass/MapServer/WFSServer"

request_bypass <- paste0(
  wfs_url_bypass,
  "?service=WFS",
  "&version=2.0.0",
  "&request=GetFeature",
  "&typeNames=esri:Bypassomraader",
  "&outputFormat=GEOJSON"
)

bypass_all <- st_read(request_bypass) %>%
  st_transform(crs = target_crs) %>%
  st_make_valid() %>%
  dplyr::select(OBJECTID,Maengde, geometry,STATUS) %>%
  filter(STATUS == "Gældende") %>%
  mutate(area_bypass = as.numeric(st_area(.)),
         m3_per_km2 = (as.numeric(Maengde) / area_bypass )*10^6,
         m3_per_km2_lg = log10(m3_per_km2+1))


## Tilføjer Sverige. HELCOM har angivet som punkt data, tilføjer areal som gennemsnitet af arealet for de danske 

#### Forbereder SE data der lægges sammen med data fra miljøportalen for DK
bypass_HELCOM_pt <- st_read(file.path(PATHS$input_pressure, "\\klapning\\_ags_depositing_points_HOLAS3\\depositing_points_HOLAS3.shp")) %>%
  st_transform(., crs = target_crs)

mn_area <- mean(bypass_all$area_bypass)

bypass_swe_area <- st_intersection(klapning_HELCOM_pt, assessment_area_dissolved) %>%
  filter(Country == "Sweden") %>%
  dplyr::select(OBJECTID,Maengde = Amount_ben, geometry,STATUS = Beneficial) %>%
  mutate(area_bypass = mn_area,
         m3_per_km2 = (as.numeric(Maengde) / area_bypass )*10^6,
         m3_per_km2_lg = log10(m3_per_km2+1))


bypass_all <- bind_rows(bypass_all,bypass_swe_area )

#
max_bypass <- max(bypass_all$m3_per_km2, na.rm = TRUE)
max_bypass_log <- max(bypass_all$m3_per_km2_lg, na.rm = TRUE)


bypass_cells <- st_intersection(bypass_all, grid_sf) %>%
  st_drop_geometry() %>%
  mutate(value = m3_per_km2, 
         value_lg      = m3_per_km2_lg,                # log AF celle-intensiteten
         value_norm    = value    / max_bypass,             # min=0 -> = (value-0)/(max-0)
         value_norm_lg = value_lg / max_bypass_log) %>%          # max_bypass_log = log10(max_bypass + 1)       # 0-1
  dplyr::select(id,value,value_norm,value_lg,value_norm_lg )


## 3. Fordel til grid, 0 hvor ingen bypass ----------------------------------
bypass_gridded <- grid_sf %>%
  left_join(bypass_cells, by = "id") %>%
  mutate(value = tidyr::replace_na(value,0),
         value_norm = tidyr::replace_na(value_norm, 0),
         value_norm_lg = tidyr::replace_na(value_norm_lg,0)) %>%
  st_make_valid()


## ------------------------------------------------------------------
## 4. Lav til raster
## ------------------------------------------------------------------

## ------------------------------------------------------------------
## 3 Konverter til raster og gem
## ------------------------------------------------------------------

bypass_rast <- terra::rasterize(
  terra::vect(bypass_gridded),
  grid_raster,
  field      = "value_norm",
  fun        = "max",      # hvis overlap: tag max fraktion
  background = NA          # celler udenfor assessment area sættes NA
)



bypass_rast_lg_norm <- terra::rasterize(
  terra::vect(bypass_gridded),
  grid_raster,
  field      = "value_norm_lg",
  fun        = "max",      # hvis overlap: tag max fraktion
  background = NA          # celler udenfor assessment area sættes NA
)

par(mfrow = c(1,2))
plot(bypass_rast)
plot(bypass_rast_lg_norm)

# Bypass fra ØKOMAR ("Dredging in harbours and shipping lanes")
max_dist <- 6400

bypass_decay <- decay_focal(bypass_rast, max_dist)
bypass_lg_decay <- decay_focal(bypass_rast_lg_norm, max_dist)


par(mfrow = c(1,2))
plot(bypass_decay)
plot(bypass_lg_decay)



save_raster <-function(r, save_name){
  terra::writeRaster(
    r,
    filename = file.path(PATHS$output_pressure_tif, "iei",paste0(save_name,".tif")),
    overwrite = TRUE
  )
}

save_raster(bypass_decay, save_name = "bypass_decay_norm")
save_raster(bypass_lg_decay, save_name = "bypass_lg_decay")
## ------------------------------------------------------------------
## Plot 
## ------------------------------------------------------------------

bypass_lg_sf <- bypass_rast_lg_norm %>%
  terra::as.polygons(dissolve = FALSE) %>%
  st_as_sf() %>%
  st_make_valid()

map_bypass_lg <- ggplot() +
  geom_spatraster_rgb(data = tiles, maxcell = 5e6) + #baggrund: relief
  geom_sf(data = bypass_lg_sf, aes(fill = value_norm_lg), color = NA) +
  color_viridis+
  boundary+
  theme_minimal()+
  my_theme+
  north_arrow+
  scale_bar


map_bypass_lg

gem_trim(map_bypass_lg,
         file.path(PATHS$output_pressure_png, "iei", "bypass_lg.png"),
         dpi = 360, width_cm = 18)

