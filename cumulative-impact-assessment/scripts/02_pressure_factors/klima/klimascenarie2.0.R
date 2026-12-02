############ Klimaforandringer ssp126: normalisering for Køge Bugt ############
# Indlæser gemte periodegennemsnit (baseline, 2025, 2050) for Nordsø- og Østersø-modellen.
# Delta = fremtid - baseline. Pres: temperatur = opvarmning, pH = forsuring.
# Normalisering: 0 = ingen ændring, 1 = største ændring i referenceområdet
#   1) reference = Nordsøens maksimum
#   2) reference = Østersøens maksimum
###############################################################################

source("scripts/00_setup.R")   # pakker, grid_raster, fill_na()
PATHS <- set_project_paths()


## ---- 0. Parametre ------------------------------------------------------------

scen      <- "ssp126"
klima_dir <- file.path(PATHS$input_pressure, "klimaforandringer")   # hvor ssp126_north/ og ssp126_baltic/ ligger

modeller   <- c(NorthSea = paste0(scen, "_north"),
                Baltic   = paste0(scen, "_baltic"))
koge_model <- "NorthSea"   # model som Køge Bugt-værdierne hentes fra

# Variabel, dybde og fortegn (+1: stigning er pres, -1: fald er pres)
variabler <- tribble(
  ~fil_var,  ~fil_dybde, ~navn,             ~sign,
  "thetao",  "d5",       "temp_overflade",   1,
  "thetao",  "bottom",   "temp_bund",        1,
  "pH",      "d5",       "pH_overflade",    -1,
  "pH",      "bottom",   "pH_bund",         -1
)
horisonter <- c("2025", "2050")

out_dir <- file.path(PATHS$output_pressure_tif, paste0("klima_",scen))



## ---- 1. Hjælpefunktioner -----------------------------------------------------

laes <- function(model, fil_var, fil_dybde, periode) {
  f <- file.path(klima_dir, modeller[[model]],
                 paste0(scen, "_", fil_var, "_", fil_dybde, "_", periode, ".tif"))
  if (!file.exists(f)) stop("Mangler fil: ", f)
  terra::toMemory(terra::rast(f))          # undgår problemer med æøå i stien
}

proj_fill <- function(r) {
  terra::project(r, grid_raster, method = "bilinear") %>%
    fill_na(grid_raster, w = 3)
}


## ---- 2. Deltaer og referencemaksimum -----------------------------------------

deltas <- list()
ref    <- list()

for (m in names(modeller)) {
  for (k in seq_len(nrow(variabler))) {
    v    <- variabler[k, ]
    base <- laes(m, v$fil_var, v$fil_dybde, "baseline")
    
    for (h in horisonter) {
      lag_navn <- paste0(v$navn, "_", h)                     # fx "pH_bund_2050"
      delta    <- laes(m, v$fil_var, v$fil_dybde, h) - base
      
      deltas[[m]][[lag_navn]] <- delta
      ref[[length(ref) + 1]] <- tibble(
        model     = m,
        lag       = lag_navn,
        sign      = v$sign,
        delta_min = terra::global(delta, "min", na.rm = TRUE)[1, 1],
        delta_max = terra::global(delta, "max", na.rm = TRUE)[1, 1],
        ref_max   = terra::global(v$sign * delta, "max", na.rm = TRUE)[1, 1]   # største ændring i pres-retningen
      )
    }
  }
}

ref_tabel <- bind_rows(ref)
print(ref_tabel)


## ---- 3. Køge Bugt: delta og normalisering ------------------------------------

lag_navne <- names(deltas[[koge_model]])

delta_koge <- terra::rast(lapply(lag_navne, function(n) proj_fill(deltas[[koge_model]][[n]])))
names(delta_koge) <- lag_navne


normaliser <- function(ref_model) {
  r <- terra::rast(lapply(lag_navne, function(n) {
    rr <- ref_tabel %>% filter(model == ref_model, lag == n)
    terra::clamp(rr$sign * delta_koge[[n]] / rr$ref_max, 0, 1)
  }))
  names(r) <- lag_navne
  terra::mask(r, grid_raster)
}

norm_nordsoe   <- normaliser("NorthSea")
norm_oestersoe <- normaliser("Baltic")


## ---- 4. Gem og tjek ----------------------------------------------------------

terra::writeRaster(delta_koge,     file.path(out_dir, paste0(scen, "_klima_delta_koge.tif")),          overwrite = TRUE)
terra::writeRaster(norm_nordsoe,   file.path(out_dir, paste0(scen, "_klima_norm_ref_nordsoe.tif")),    overwrite = TRUE)
terra::writeRaster(norm_oestersoe, file.path(out_dir, paste0(scen, "_klima_norm_ref_oestersoe.tif")),  overwrite = TRUE)

norm_lag <- list(nordsoe = norm_nordsoe, oestersoe = norm_oestersoe)

for (ref_navn in names(norm_lag)) {
  r <- norm_lag[[ref_navn]]
  for (n in names(r)) {
    terra::writeRaster(r[[n]],
                       file.path(out_dir, paste0(scen, "_", n, "_norm_ref_", ref_navn, ".tif")),
                       overwrite = TRUE)
  }
}

tibble(
  lag            = lag_navne,
  delta_koge     = terra::global(delta_koge,     "mean", na.rm = TRUE)[, 1],
  norm_nordsoe   = terra::global(norm_nordsoe,   "mean", na.rm = TRUE)[, 1],
  norm_oestersoe = terra::global(norm_oestersoe, "mean", na.rm = TRUE)[, 1]
) %>% print()

plot(norm_nordsoe)
plot(norm_oestersoe)