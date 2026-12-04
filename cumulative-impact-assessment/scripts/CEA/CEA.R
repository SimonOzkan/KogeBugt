## Formatting
##### Import CEA results done in tikta #######

folder_path <- "C:\\Users\\SIO\\OneDrive - NIVA\\Projekter\\2026\\KogeBugt\\tikta\\result_folder"


#CEA_tikta <- raster(paste0(folder_path,"/Effect_map.asc"))
CEA_tikta <- raster(paste0(folder_path,"/CEA_SCAIRM_score/","Effect_map_SCAIRM.asc"))


cea_df <- as.data.frame(CEA_tikta, xy = TRUE) %>%
  na.omit() %>%
  rename("value" =  "Effect_map_SCAIRM")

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




plot_CEA <- ggplot(cea_df, aes(x = x, y = y, fill = value)) +
  geom_raster() +
  scale_fill_viridis_c(
    name = "Multiple\npressure index") +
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

