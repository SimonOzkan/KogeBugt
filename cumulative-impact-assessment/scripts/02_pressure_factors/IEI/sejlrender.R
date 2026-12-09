# Sejlrender - Se også Onenote note 

#Hentet sejlrender fra arealinformation, så det dækker kun Danmark.
#Forsøgte at finde svenske, men det ligner umiddelbart at de er i gang med at producere disse datalag, så de er ikke tilgængelige



# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

# Hent tilgængelige project paths
PATHS <- set_project_paths()

max_dist <- 6.4*10^3

## ------------------------------------------------------------------
wfs_url <- "https://wfs2-miljoegis.mim.dk/vp3_2endelig2025/ows"

request_data <- paste0(
  wfs_url,
  "?service=WFS",
  "&version=2.0.0",
  "&request=GetFeature",
  "&typeNames=vp3_2endelig2025:vp3_2e2025_storresejlrender",
  "&outputFormat=application/json"
)


sejlrender <- st_read(request_data) 



# sejlrende inden for undersøgelsesområdet (til kort og tjek)
sejlrende_koge <- sejlrender %>%
  st_intersection(assessment_area_dissolved)

## Rasterisér til 250 m grid --------------------------------------------------

# Celler som en bro rører = 1, øvrige celler i området = 0, udenfor = NA
sf_to_rast <- function(x) {
  x %>%
    terra::vect() %>%
    terra::rasterize(grid_raster, field = 1, touches = TRUE, background = 0) %>%
    terra::mask(grid_raster)
}

sejlrende_rast  <- sejlrende_koge %>% 
  sf_to_rast()

plot(sejlrende_rast,  main = "Vejsejlrende")


## Effektdistance (lineært decay) ---------------------------------------------

sejlrende_decay  <- decay_focal(sejlrende_rast,  max_dist)

plot(sejlrende_decay, main = "Samlet")


## Gem rastere ----------------------------------------------------------------

terra::writeRaster(sejlrende_decay,  file.path(PATHS$output_pressure_tif,"iei", "sejlrende_decay.tif"), overwrite = TRUE)
terra::writeRaster(sejlrende_decay,  file.path(PATHS$output_pressure_tif,"all_tif_comb", "sejlrende_decay.tif"), overwrite = TRUE)


## Kort til bilag -------------------------------------------------------------

map_sejlrende <- ggplot() +
  geom_spatraster_rgb(data = tiles, maxcell = 5e6) +                     # baggrund: relief
  geom_sf(data = assessment_area_dissolved,
          aes(fill = "Ikke tilstede"), color = "black", alpha = 1) +
  geom_sf(data = sejlrende_koge,
          aes(fill = "Tilstede"), shape = 21, color = "red", size = 1.5) +
  scale_fill_manual(name = NULL,
                    values = c("Tilstede" = "red", "Ikke tilstede" = "#9FBDD8"))+
  boundary +
  theme_minimal() +
  my_theme +
  theme(legend.position = c(.95, .95),
        legend.justification = c("right", "top"),
        legend.background = element_rect(fill = "transparent", colour = NA),
        legend.text = element_text(size = 30))+
  north_arrow +
  scale_bar

map_sejlrende

gem_trim(map_sejlrende,
         file.path(PATHS$output_pressure_png, "iei", "sejlrende.png"),
         dpi = 360, width_cm = 18)
