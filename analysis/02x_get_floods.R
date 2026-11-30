# Script to get the Grassland Mowing Events from Copernicus
#   River flood hazard maps for Europe and the Mediterranean Basin region
#   https://data.jrc.ec.europa.eu/dataset/1d128b6c-a4ee-4858-9e34-6210707f3c81
#   https://jeodpp.jrc.ec.europa.eu/ftp/jrc-opendata/CEMS-EFAS/flood_hazard/

#   Other possible candidate:
#   - Satellite-derived flood depth maps for Europe
#   https://data.jrc.ec.europa.eu/dataset/0bc96690-b89c-4909-9166-c2c322a20130
#   Europe_RP100_filled_depth.tif
#   Europe_permanent_water_bodies.tif
#   - ECFAS Pan-EU Flood Catalogue
#   https://nhess.copernicus.org/articles/23/3585/2023/
#   https://zenodo.org/records/7488978
# input:
#   copernicus/CLMS_HRLVLCC_GRAME_FR_2020.tif # 10m resolution
# output:
#   indicators_csv/MAILLEXkm_COPERNICUS_2020.csv
#   indicators_csv/COMMUNE_COPERNICUS_2020.csv
#   figure/MOWING_EVENTS_MAILLEXkm.png
#   figure/MOWING_EVENTS_COMMUNE.png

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
# 1 if water body, NA else
if (!file.exist(file.path(data_folder, "Europe_RP100-water.tif"))) {
  flood <- !is.na(rp100) & !is.na(water)
  flood <- as.numeric(flood)
  NAflag(flood) <- 0
  writeRaster(flood, file.path(data_folder, "Europe_RP100-water.tif"))
} else {
  flood <- rast(file.path(data_folder, "Europe_RP100-water.tif"))
}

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

  rpi <- exactextractr::exact_extract(
    rp100,
    sf::st_as_sf(shp),
    fun = "count"
  )

  fdi <- exactextractr::exact_extract(
    flood,
    sf::st_as_sf(shp),
    fun = "count"
  )
  cor(rpi, fdi)
  plot(rpi, fdi)
  max(rpi)
  terra::expanse(shp)
  png(
    file = file.path(fig_folder, paste0("MOWING_EVENTS_", labi, ".png")),
    width = 1200,
    height = 1000,
    res = 200
  )
  plot(
    shp,
    y = "MOWING_EVENTS_2020",
    border = NA,
    main = paste("MOWING_EVENTS_2020 -", i),
  )
  dev.off()

  # export
  out_fi <- paste0(gsub("S", "", labi), "_COPERNICUS_2020.csv")

  write.csv(
    data.frame(shp)[, names(shp) != "id"],
    file.path(ind_folder, out_fi),
    row.names = FALSE
  )
}
