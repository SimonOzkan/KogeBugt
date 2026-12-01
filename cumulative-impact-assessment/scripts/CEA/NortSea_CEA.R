### CEA 2025 and 2050 scenarios for North Sea
#Install and load required packages
required_packages <- c("terra","dplyr","sf","ggplot2", "tidyr", "purrr", "readr","readxl","patchwork", "raster","tidyterra",
                       "lubridate", "stringr", "forcats", "scales","sf","gridExtra","grid","lattice","ggpubr","gt","writexl",
                       "ggsankey")

new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) {
  install.packages(new_packages)
}
# Load packages
lapply(required_packages, library, character.only = TRUE)

setwd("C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\tikta\\tikta_testing\\CEA")


CEA_tikta_NorthSea <- raster("CEA2.0/NorthSea/Effect_map_min_max_EU.asc")

CEA_MM3 <- read_csv("Results_MM3\\ii_mean.csv")


df_nort_sea <- as.data.frame(CEA_tikta_NorthSea, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "Effect_map_min_max_EU")


### Wadden sea boundary 
wadden_terra <- terra::rast("Results_tikta\\Results_2025\\wadden\\ImpactWadden.asc")

# Plot
# Konverter wadden raster til dataframe (kun ikke-NA celler)
# Konverter wadden raster til sf polygon (kun én gang før plot)
wadden_outline <- wadden_terra %>%
  terra::as.polygons() %>%        # raster celler -> polygoner
  terra::aggregate() %>%          # saml alle celler til ét samlet polygon
  st_as_sf() %>%
  st_transform(crs = 3035)

plot_CEA_NorthSea <- ggplot(df_nort_sea, aes(x = x, y = y, fill = value)) +
  geom_raster() +
  geom_sf(data = wadden_outline,
          fill = NA,              # ingen udfyldning - kun omridshttp://127.0.0.1:29157/graphics/plot_zoom_png?width=1904&height=1090
          color = "red",
          linewidth = 0.8,
          inherit.aes = FALSE) +
  scale_fill_viridis_c(
    name = "Multiple\npressure index",
    limits = c(0, 3.5),
    oob = scales::squish,
    breaks = c(0, 3.5),
    labels = c("Low (0)", "High (>3.5)")
  ) +
  coord_sf(crs = 3035) +
  theme_minimal() +
  labs(title = NULL, x = NULL, y = NULL) +
  theme(
    legend.position      = c(0.8, 0.85),
    legend.justification = c(0, 0),
    legend.background    = element_rect(fill = "white", colour = "black", linewidth = 0.5),
    legend.margin        = margin(t = 12, r = 12, b = 12, l = 10),
    legend.text          = element_text(size = 22),
    legend.title         = element_text(size = 28, margin = margin(b = 10)),
    title                = element_blank(),
    axis.text            = element_blank()
  )

plot_CEA_NorthSea



ggsave(filename = "CEA2.0\\NorthSea\\result\\nort_sea_cea.png",
       plot = plot_CEA_NorthSea,
       bg = "white",
       height = 16,
       width = 16,
       dpi= 300)




