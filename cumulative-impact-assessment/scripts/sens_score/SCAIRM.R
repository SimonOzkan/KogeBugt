# Indlæs pakker og set path fra source setup fil
source("scripts/00_setup.R")

# Hent tilgængelige project paths
PATHS <- set_project_paths()


## Parametre fra Excel (én række pr. EC × presfaktor)
par <- read_excel(file.path(PATHS$input_sensitivity, "SCAIRM_sensitivitet_Koge_Bugt.xlsx"),
                  sheet = "parameters") %>%
  transmute(EC, Pressure,
            Freq = suppressWarnings(as.numeric(Frequency)),   # NR -> NA = kontinuerlig
            H    = Hazard / 100,
            B    = Behaviour,
            T    = Resilience) %>%
  filter(!is.na(H), !is.na(T))

## EP i hver celle med preslaget som magnitude
ep_raster <- function(P, h, b, f, T) {
  f  <- if (is.na(f)) 1 else f
  x  <- terra::clamp(1 - h * P * b, lower = 1e-7)   # overlevelse pr. interaktion
  rd <- -f * log(x)                                 # depletion rate
  rr <- log(50) / T                                 # recovery rate
  rd / (rd + rr)
}

## Samlet tab for én økosystemkomponent: 1 - produktet af (1 - EP) over alle pres
scairm_ec <- function(ec_navn) {
  p_ec    <- par %>% filter(EC == ec_navn, Pressure %in% names(pres_r))
  overlev <- grid_raster * 0 + 1
  for (k in seq_len(nrow(p_ec))) {
    ep      <- ep_raster(pres_r[[p_ec$Pressure[k]]], p_ec$H[k], p_ec$B[k], p_ec$Freq[k], p_ec$T[k])
    overlev <- overlev * (1 - ep)
  }
  terra::mask(1 - overlev, terra::ifel(ec_r[[ec_navn]] > 0, 1, NA))   # kun hvor EC findes
}

IR <- terra::rast(lapply(names(ec_r), scairm_ec))
names(IR) <- names(ec_r)

IR_gns     <- terra::mean(IR, na.rm = TRUE)                                    # alle EC vægtes ens
IR_vaegtet <- sum(IR * ec_r, na.rm = TRUE) / sum(ec_r, na.rm = TRUE)           # vægtet med udbredelse