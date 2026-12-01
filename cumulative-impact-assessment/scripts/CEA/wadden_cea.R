### CEA 2025 and 2050 scenarios for Wadden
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


CEA_tikta_wadden<- raster("CEA2.0/WaddenSea/Effect_map_min_max_EU.asc")


df_Wadden <- as.data.frame(CEA_tikta_wadden, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "Effect_map_min_max_EU")


# Plot
plot_CEA_Wadden <- ggplot(df_Wadden, aes(x = x, y = y, fill = value)) +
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
    legend.position = c(0.1, 0.75),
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

plot_CEA_Wadden


ggsave(filename = "CEA2.0\\WaddenSea\\result\\wadden_cea.png",
       plot = plot_CEA_Wadden,
       bg = "white",
       height = 16,
       width = 16,
       dpi= 300)
