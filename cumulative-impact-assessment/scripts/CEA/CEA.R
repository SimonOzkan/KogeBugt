## Formatting
### CHASE PREP FOR TIKTA
#Install and load required packages
required_packages <- c("terra","dplyr","sf","ggplot2", "tidyr", "purrr", "readr","readxl","patchwork", "raster","tidyterra",
                       "lubridate", "stringr", "forcats", "scales","sf","gridExtra","grid","lattice","ggpubr","gt","writexl")

new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) {
  install.packages(new_packages)
}
# Load packages
lapply(required_packages, library, character.only = TRUE)

setwd("C:/Users/SIO/OneDrive - NIVA/Projekter/2026/tikta/tikta_testing/CEA")

sensitivityweights <-  read_csv("CEA_input_data\\sensitivityweights.csv")

names_col1 <- sensitivityweights$...1 ## creates vector with pressure names from the first column

sensitivityweights_t <- as.data.frame(t(sensitivityweights[,-1])) ## Transpose the data

colnames(sensitivityweights_t) <- names_col1  ## Add pressure names to column header

sensitivityweights_t$myfactor <- factor(row.names(sensitivityweights_t)) #

sensitivityweights_t_final <- sensitivityweights_t %>%
  dplyr::select(-myfactor)
 

tst <- sensitivityweights %>%
  dplyr::select(...1,`Coastal water column habitat`, `Offshore water column habitat`)


write.csv(sensitivityweights_t_final, "C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA\\sensitivity_transpose.csv", row.names = TRUE)


##### Import CEA results done in tikta #######

CEA_tikta <- raster("CEA2.0/EU/effect_map_eu.asc") 


cea_df <- as.data.frame(CEA_tikta, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "effect_map_eu")

# Plot
plot_CEA <- ggplot(cea_df, aes(x = x, y = y, fill = value)) +
  geom_raster() +
  scale_fill_viridis_c(
    name = "Multiple\npressure index",
    limits = c(0, 3.5),
    oob = scales::squish,
    breaks = c(0, 3.5),
    labels = c("Low (0)", "High (>3.5)")
  ) +
  coord_equal() +
  theme_minimal() +
  labs(title = NULL,
       x = NULL,
       y = NULL) +
  theme(
    legend.position = c(0.8, 0.7),
    legend.justification = c(0, 0),
    legend.background = element_rect(
      fill = "white", colour = "black", linewidth = 0.5
    ),
    legend.margin = margin(t = 18, r = 12, b = 18, l = 10),   # luft rundt om hele legend-indholdet
    legend.text = element_text(size = 30),
    legend.title = element_text(size = 32, margin = margin(b = 10)),
    title = element_blank(),
    axis.text = element_blank()
  )

plot_CEA

ggsave(plot = plot_CEA, 
       filename = "CEA2.0\\EU\\result\\cea_resultEU.png",
       bg = "white",
       width = 18,
       height = 18,
       dpi = 300)


##### ------------- Now for NORTH SEA ---------- #######
# Load grid EEA 100x20km grid
grid_minus_land <- st_read("assessment grid 100x20km/assessment_grid_100_20_minus_land.shp")
grid_north_sea <- grid_minus_land %>%
  filter(Region == "North-east Atlantic Ocean",
         Subregn %in% c("Norwegian Sea","Bay of Biscay and the Iberian Coast","Celtic Seas","Greater North Sea, incl. the Kattegat and the English Channel"))

ggplot(data = grid_north_sea)+
  geom_sf(aes(geometry = geometry, fill = Subregn))+
  theme_minimal()


# Sørgrg for at CRS matcher
grid_north_sea_3035 <- grid_north_sea %>%
  st_transform(crs = st_crs(CEA_tikta))

# Konverter raster (raster-pakke objekt) til terra SpatRaster hvis n??dvendigt
CEA_tikta_terra <- terra::rast(CEA_tikta)

# Konverter sf polygon til terra vector
grid_north_sea_vect <- terra::vect(grid_north_sea_3035)

# Crop til extent (hurtigere), derefter mask til selve polygon-formen
CEA_north_sea <- terra::crop(CEA_tikta_terra, grid_north_sea_vect) %>%
  terra::mask(grid_north_sea_vect)

# Gem resultatet
dir.create("tif/north_sea", recursive = TRUE, showWarnings = FALSE)
terra::writeRaster(CEA_north_sea, "tif/north_sea/CEA_north_sea.tif", overwrite = TRUE)


cea_df_north_sea <- as.data.frame(CEA_north_sea, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "mm3_method_from_tikta")

# Tjek visuelt
plot_CEA_north_sea <- ggplot(cea_df_north_sea, aes(x = x, y = y, fill = value)) +
  geom_raster() +
  scale_fill_viridis_c(
    name = "Multiple\npressure index",
    limits = c(0, 3.5),
    oob = scales::squish,
    breaks = c(0, 3.5),
    labels = c("Low (0)", "High (>3.5)")
  ) +
  coord_equal() +
  theme_minimal() +
  labs(title = NULL,
       x = NULL,
       y = NULL) +
  theme(
    legend.position = c(0.8, 0.8),
    legend.justification = c(0, 0),
    legend.background = element_rect(
      fill = "white", colour = "black", linewidth = 0.5
    ),
    legend.margin = margin(t = 12, r = 12, b = 12, l = 10),   # luft rundt om hele legend-indholdet
    legend.text = element_text(size = 22),
    legend.title = element_text(size = 28, margin = margin(b = 10)),
    title = element_blank(),
    axis.text = element_blank()
  )

ggsave(plot = plot_CEA_north_sea, 
       filename = "C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA\\results_tikta\\cea_result_north_sea.png",
       bg = "white",
       width = 18,
       height = 18,
       dpi = 300)





### 10x10 grid




cea_df <- as.data.frame(CEA_tikta, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "mm3_method_from_tikta")

eea_10 <- st_read("C:\\Users\\SIO\\Downloads\\EEA_10km_grid_masked\\EEA_10km_grid_masked\\EEA_10km_grid_masked.shp")


eea_10_plot <- ggplot(data = eea_10) +
  geom_sf(fill = "white", color = "black",linewidth = 0.05) +
  theme_minimal()

ggsave(eea_10_plot,
       filename = "C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA\\eea10km.png",
       height = 18, width = 18,
       dpi = 300, limitsize = FALSE,
       bg = "white")


# zoom ind
eea_10_plot<- ggplot(eea_10) +
  geom_sf(fill = "white", color = "black", linewidth = 0.1) +
  coord_sf(
    xlim = c(3800000, 4500000),   # vest (Irland/Biscayen) → øst (Danmark/Tyskland)
    ylim = c(2900000, 4500000),   # syd (Sydfrankrig) → nord (Sydnorge)
    crs = st_crs(eea_10),
    expand = FALSE
  ) +
  theme_minimal()

