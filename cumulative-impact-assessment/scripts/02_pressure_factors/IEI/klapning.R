#---------------------- Klapning (dumpning af opmudret materiale) -----------------
# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

PATHS <- set_project_paths()

## ------------------------------------------------------------------
## 1 Indlæs klapningsdata (se data folder / metadata_log)
## ------------------------------------------------------------------

# Sverige udfører ikke klapning i undersøgelsesområdet, men har to punktområder angivet under "deposit of dredged materials",
# ved undersøgelse af stederne, viser det sig dog at der er tale om bypass, altså flyttelse af sediment i havne.
# Derfor er datapunkterne medtaget i bypass 


# DK
Klapning <- read_excel(file.path(PATHS$input_pressure,"klapning/Klapning.xlsx"))

Klapning_data <- read_excel(file.path(PATHS$input_pressure,"klapning/Klapning_data_GIS.xlsx")) %>%
  rename("id_klap" = "id") 

# Arealinformation

# ── Hent Holmene fra WFS ───────────────────────────────────────────────────


request <- paste0(
  "https://wfs2-miljoegis.mim.dk/vp3_2endelig2025/ows",
  "?service=WFS",
  "&version=2.0.0",
  "&request=GetFeature",
  "&typeNames=vp3_2endelig2025:vp3_2e2025_klappladser",
  "&outputFormat=application/json"
)

klapning_arealinfo <- st_read(request) %>%
  st_transform(crs = target_crs) %>%
  dplyr::select(-c(id,vandomra_1,vandomrade,area,navn,perimeter))

klapning_all <- klapning_arealinfo %>%
  left_join(Klapning_data, by = "klapplads") %>%          # <- tjek nøglen
  filter(!is.na(Gennemsn_1)) %>%
  mutate(area_klap = as.numeric(st_area(.)),
         m3_per_km2 = (as.numeric(Gennemsn_1) / area_klap )*10^6,
         m3_per_km2_lg = log10(m3_per_km2+1))  # intensitet pr. plads

  
max_klap <- max(klapning_all$m3_per_km2, na.rm = TRUE)
max_klap_log <- max(klapning_all$m3_per_km2_lg, na.rm = TRUE)


## ------------------------------------------------------------------
## 3 Konverter til raster og gem
## ------------------------------------------------------------------

# Denne bruges til at visse normalisering kun indenfor Køge bugt
klapning_rast <- terra::rasterize(
  terra::vect(klapning_gridded),
  grid_raster,
  field      = "value",
  fun        = "max",      # hvis overlap: tag max fraktion
  background = NA          # celler udenfor assessment area sættes NA
)

par(mfrow = c(1,1))
plot(klapning_rast) 

# Max norm uden log med Østerseøn holdepunkt
klapning_norm <- klapning_rast / max_klap

# Max norm på log10 med Østersøen holdepunkt
klapning_log_norm <- log10(klapning_rast+1) / max_klap_log

# Log og normalisering indenfor Køge Bugt
klapning_koge_log_norm<- log10(klapning_rast+1) / log10(terra::global(klapning_rast, "max", na.rm = TRUE)[1,1])

par(mfrow = c(1,3))
plot(klapning_norm)
plot(klapning_log_norm)
plot(klapning_koge_log_norm)
#####
# Klapning 8900
max_dist <- 8900

klapning_decay <- decay_focal(klapning_norm, max_dist)
klapning_log_decay <- decay_focal(klapning_log_norm, max_dist)
klapning_koge_log_norm_decay <- decay_focal(klapning_koge_log_norm, max_dist)

par(mfrow = c(1,2))
plot(klapning_decay)
plot(klapning_koge_norm_decay)



save_raster <-function(r, save_name){
  terra::writeRaster(
    r,
    filename = file.path(PATHS$output_pressure_tif,paste0(save_name,".tif")),
    overwrite = TRUE
  )
}

save_raster(klapning_decay, save_name = "all_tif_max_norm/klapning_norm_decay")
save_raster(klapning_log_decay, save_name = "iei/klapning_lg_decay")

# Normalisering med Køge Bugt grænser
save_raster(klapning_koge_norm_decay, save_name = "all_tif_koge_norm/klapning_koge_norm_decay")

## ------------------------------------------------------------------
## 4.1  Plotting for bilag - ikke log transformeret
## ------------------------------------------------------------------

klapning_sf <- klapning_rast %>%
  terra::as.polygons(dissolve = FALSE) %>%
  st_as_sf() %>%
  st_make_valid()

map_klapning_norm <- ggplot() +
  geom_spatraster_rgb(data = tiles, maxcell = 5e6) + #baggrund: relief
  geom_sf(data = klapning_sf, aes(fill = value_norm), color = NA) +
  color_viridis+
  boundary+
  theme_minimal()+
  my_theme+
  north_arrow+
  scale_bar


map_klapning_norm

gem_trim(map_klapning_norm,
         file.path(PATHS$output_pressure_png, "anlaeg", "klapning_norm.png"),
         dpi = 360, width_cm = 18)



## ------------------------------------------------------------------
## 4.2  Plotting for bilag - log transformeret
## ------------------------------------------------------------------

klapning_sf_lg <- klapning_rast_lg_norm %>%
  terra::as.polygons(dissolve = FALSE) %>%
  st_as_sf() %>%
  st_make_valid()

map_klapning_lg <- ggplot() +
  geom_spatraster_rgb(data = tiles, maxcell = 5e6) + #baggrund: relief
  geom_sf(data = klapning_sf_lg, aes(fill = value_norm_lg), color = NA) +
  color_viridis+
  boundary+
  theme_minimal()+
  my_theme+
  north_arrow+
  scale_bar


map_klapning_lg

gem_trim(map_klapning_lg,
         file.path(PATHS$output_pressure_png, "anlaeg", "klapning_lg_norm.png"),
         dpi = 360, width_cm = 18)



