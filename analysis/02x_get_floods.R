# Script to get the Grassland Mowing Events from Copernicus
#   River flood hazard maps for Europe and the Mediterranean Basin region
#   https://data.jrc.ec.europa.eu/dataset/1d128b6c-a4ee-4858-9e34-6210707f3c81
#   https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/CEMS-EFAS/flood_hazard/
#   3 arc seconds (~90m) grid
#
# input:
#   flood/Europe_RP100_filled_depth.tif # 90m resolution
#   flood/Europe_permanent_water_bodies.tif # 90m resolution
# output:
#   indicators_csv/MAILLEXkm_FLOOD.csv
#   indicators_csv/COMMUNE_FLOOD.csv
#   figure/FLOOD_XXX_MAILLEXkm.png
#   figure/FLOOD_XXX_COMMUNE.png

# 1. Load and set parameters -------------------------------------
devtools::load_all()
library(terra)

ref_folder <- here::here("data", "derived-data", "ref")
data_folder <- here::here("data", "raw-data", "flood")
ind_folder <- here::here("data", "derived-data", "indicators_csv")
fig_folder <- here::here("figure")

scales <- c("commune", "mailles_10km", "mailles_5km", "mailles_1km")

# 2. Load fragmentation data ------------------------------------
rp100 <- rast(file.path(data_folder, "Europe_RP100_filled_depth.tif"))
water <- rast(file.path(data_folder, "Europe_permanent_water_bodies.tif"))

# 3. Overlay and calculate statistics -----------------------------
for (i in scales) {
  print(i)
  if (i == "commune") {
    shp <- vect(file.path(ref_folder, "commune_4326.gpkg"))
    shp$id <- shp$INSEE_COM
  } else {
    shp <- vect(file.path(ref_folder, paste0(i, "_4326.gpkg")))
    shp$id <- shp$cd_sig
  }

  labi <- gsub("KM$", "km", toupper(gsub("_", "", i)))

  # extract the extent (count) and the volume (sum) of water when flooded
  rpi <- exactextractr::exact_extract(
    rp100,
    sf::st_as_sf(shp),
    fun = c("count", "sum"),
    coverage_area = TRUE #in m2 or m3
  )
  # extract the extent (count) of water in normal conditions
  wti <- exactextractr::exact_extract(
    water,
    sf::st_as_sf(shp),
    fun = "count",
    coverage_area = TRUE #in m2
  )

  shp$FLOOD_RP100_AREA_HA <- round(rpi$count * 0.0001, 3)
  shp$FLOOD_RP100_VOLUME_MCM <- round(rpi$sum * 0.000001, 3)
  shp$FLOOD_WATER_BODIES_AREA_HA <- round(wti * 0.0001, 3)
  shp$FLOOD_RISK_AREA_HA <- ifelse(
    wti > rpi$count,
    0,
    round((rpi$count - wti) * 0.0001, 3)
  )
  # simple version of the percentage
  # shp$FLOOD_RISK_AREA_PCT <-
  #  round(shp$FLOOD_RISK_AREA_HA / shp$AREA_HA * 100, 3)
  # better one removing the constant water bodies
  shp$FLOOD_RISK_AREA_PCT <- ifelse(
    shp$AREA_HA - (wti * 0.0001) > 0,
    round(shp$FLOOD_RISK_AREA_HA / (shp$AREA_HA - (wti * 0.0001)) * 100, 4),
    NA
  )
  shp$FLOOD_RISK_AREA_PCT <-
    ifelse(shp$FLOOD_RISK_AREA_PCT > 100, 100, shp$FLOOD_RISK_AREA_PCT)

  # plot the indicators
  var <- c(
    "FLOOD_RP100_AREA_HA",
    "FLOOD_RP100_VOLUME_MCM",
    "FLOOD_WATER_BODIES_AREA_HA",
    "FLOOD_RISK_AREA_HA",
    "FLOOD_RISK_AREA_PCT"
  )

  for (j in var) {
    fj <- paste0(j, "_", labi, ".png")
    png(
      file = file.path(fig_folder, fj),
      width = 1200,
      height = 1000,
      res = 200
    )
    plot(
      shp,
      y = j,
      border = NA,
      main = paste(j, "-", i),
    )
    dev.off()
  }
  # export
  out_fi <- paste0(gsub("S", "", labi), "_FLOOD.csv")

  write.csv(
    data.frame(shp)[, names(shp) != "id"],
    file.path(ind_folder, out_fi),
    row.names = FALSE
  )
}

# check out the correlation among indicators
df <- read.csv(file.path(ind_folder, "COMMUNE_FLOOD.csv"))
df <- df[, grep("FLOOD_", names(df))]
names(df) <- gsub("FLOOD_", "", names(df))
png(
  file = file.path(fig_folder, "FLOOD_Correlation_COMMUNE.png"),
  width = 1200,
  height = 1000,
  res = 200
)
pairs(df, lower.panel = panel.smooth.max, upper.panel = panel.cor)
dev.off()
