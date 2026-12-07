source(here::here("scripts/00_setup.R"))
PATHS <- set_project_paths()


## ------------------------------------------------------------------
## Hent kommune grænser fra WFS
## ------------------------------------------------------------------
wfs_url<- "https://wfs.datafordeler.dk/GEODKV/GEODKV_WFS/1.0.0/WFS?apikey=xxx"

request_wfs <- paste0(
  wfs_url,
  "?service=WFS",
  "&version=2.0.0",
  "&request=GetFeature",
  "&typeNames=geodkv_v001:kommuneomraade_current",
  "&outputFormat=GEOJSON"
)



bypass_all <- st_read(request_wfs)
