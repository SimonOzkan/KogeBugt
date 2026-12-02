#### Klimaforandringer ##########

# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

# Hent tilgængelige project paths
PATHS <- set_project_paths()

## ---- parametre ----


# # ##### ssp126 - North Sea#############
temp5  <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp126\\thetao\\depth 5"
tempbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp126\\thetao\\depth_bottom"


ph5   <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp126\\ph\\depth 5"
phbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp126\\ph\\depth_bottom"
# 
# 
# # ##### ssp126 - Baltic Sea #############
temp5  <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\BalticSea\\ssp126\\thetao\\depth 5"
tempbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\BalticSea\\ssp126\\thetao\\depth_bottom"


ph5   <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\BalticSea\\ssp126\\ph\\depth 5"
phbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\BalticSea\\ssp126\\ph\\depth_bottom"


# ##### ssp245 ############
# temp5   <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp245\\thetao\\depth 5"
# tempbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp245\\thetao\\depth_bottom"
# 
# 
# ph5   <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp245\\ph\\depth 5"
# phbot <- "D:\\PRA\\ETC BE\\Multiple pressures\\Multiple_pressures\\Helle paper\\geotiffs\\geotiffs\\NorthSea\\ssp245\\ph\\depth_bottom"


out_dir <- "C:\\Users\\SIO\\NIVA\\Køge Bugt - General\\data\\Pressure\\klimaforandringer"

# undersøgelsesområde: enten en polygon-fil ELLER en extent

# alternativ: grid_raster <- ext(xmin, xmax, ymin, ymax)
# 
# ## ---- funktion: cellevist gennemsnit over en årsperiode, klippet til grid_raster ----
# periode_gennemsnit <- function(mappe, aar_start, aar_slut, grid_raster, out_fil) {
#   f <- list.files(mappe, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
# 
#   # træk årstal ud af filnavnet: thetao_mean_1993-01_stats.tif -> 1993
#   aar   <- as.integer(sub(".*_(\\d{4})-\\d{2}_.*", "\\1", basename(f)))
#   f_sub <- f[!is.na(aar) & aar >= aar_start & aar <= aar_slut]
# 
#   if (length(f_sub) == 0) stop("Ingen filer i ", aar_start, "-", aar_slut)
#   message(sprintf("%d-%d: %d månedsfiler", aar_start, aar_slut, length(f_sub)))
# 
#   # stak alle månedsfiler -> gennemsnit pr. celle
#   r_mean <- mean(rast(f_sub), na.rm = TRUE)
# 
#   r_max <- terra::global(r_mean, "max", na.rm = TRUE)[1,1]
#   r_min <- terra::global(r_mean, "min", na.rm = TRUE)[1,1]
# 
#   # klip til undersøgelsesområde
#   r_out <- terra::project(r_mean, grid_raster, method = "bilinear")
# 
#   r_out <- fill_na(r_out, grid_raster, w =3)
# 
#   writeRaster(r_out, out_fil, overwrite = TRUE)
#   message("Gemt: ", out_fil)
#   r_out
# }

periode_gennemsnit <- function(mappe, aar_start, aar_slut, out_fil, navn = NULL) {
  f     <- list.files(mappe, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
  aar   <- as.integer(sub(".*_(\\d{4})-\\d{2}_.*", "\\1", basename(f)))
  f_sub <- f[!is.na(aar) & aar >= aar_start & aar <= aar_slut]
  if (length(f_sub) == 0) stop("Ingen filer i ", aar_start, "-", aar_slut)
  message(sprintf("%d-%d: %d månedsfiler", aar_start, aar_slut, length(f_sub)))
  
  r_mean <- mean(rast(f_sub), na.rm = TRUE)                 # FULD udstrækning
  
  # rng   <- terra::global(r_mean, "range", na.rm = TRUE)     # absolut min/max, HELE området
  # r_min <- rng[1, 1]; r_max <- rng[1, 2]
  
  writeRaster(r_mean, out_fil, overwrite = TRUE)
  message("Gemt: ", out_fil)
  
  if (is.null(navn)) navn <- tools::file_path_sans_ext(basename(out_fil))
  # 
  # list(
  #   navn      = navn,
  #   koge      = r_out,      # klippet til Køge (til delta + plot)
  #   fuld_mean = r_mean,     # FULD udstrækning (til deltaens range)
  #   min_abs   = r_min,
  #   max_abs   = r_max
  # )
}



#scen_fold<-"ssp245_baltic"
#scen_fold<-"ssp245_north"


#scen_fold<-"ssp126_north"
scen_fold<-"ssp126_baltic"


scen_txt <- "ssp126"
#scen_txt <- "ssp245"

res <- list()

## ================= TEMP depth 5 =================
#res <- list()
res$baseline <- periode_gennemsnit(temp5, 1993, 2015, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_d5_baseline.tif")))
res$fut2025  <- periode_gennemsnit(temp5, 2010, 2040, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_d5_2025.tif")))
res$fut2050  <- periode_gennemsnit(temp5, 2035, 2065, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_d5_2050.tif")))

## ================= TEMP bottom =================
res <- list()
res$baseline <- periode_gennemsnit(tempbot, 1993, 2015, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_bottom_baseline.tif")))
res$fut2025  <- periode_gennemsnit(tempbot, 2010, 2040, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_bottom_2025.tif")))
res$fut2050  <- periode_gennemsnit(tempbot, 2035, 2065, file.path(out_dir, scen_fold, paste0(scen_txt,"_thetao_bottom_2050.tif")))

## ================= pH depth 5  (både + og −) =================
res <- list()
res$baseline <- periode_gennemsnit(ph5, 1993, 2015, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_d5_baseline.tif")))
res$fut2025  <- periode_gennemsnit(ph5, 2010, 2040, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_d5_2025.tif")))
res$fut2050  <- periode_gennemsnit(ph5, 2035, 2065, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_d5_2050.tif")))

## ================= pH bottom  (både + og −) =================
res <- list()
res$baseline <- periode_gennemsnit(phbot, 1993, 2015, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_bottom_baseline.tif")))
res$fut2025  <- periode_gennemsnit(phbot, 2010, 2040, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_bottom_2025.tif")))
res$fut2050  <- periode_gennemsnit(phbot, 2035, 2065, file.path(out_dir, scen_fold, paste0(scen_txt,"_pH_bottom_2050.tif")))

## ================= SAML min/max i én tabel =================
minmax_tabel <- purrr::imap_dfr(deltas, ~ tibble::tibble(lag = .y, min = .x$min, max = .x$max))
print(minmax_tabel)

write.csv(minmax_tabel, file.path(out_dir, scen, "delta_minmax_fuldt_omraade.csv"), row.names = FALSE)

