# Script to merge all indicators together
# input:
#   indicators_csv/MAILLEXkm_XXX.csv
#   indicators_csv/COMMUNE_XXX.csv
# output:
#   indicators_csv/Dataset_maille_Xkm.csv
#   indicators_csv/Dataset_commune.csv

# Load home made functions
devtools::load_all()

ref_folder <- here::here("data", "derived-data", "ref")
ind_folder <- here::here("data", "derived-data", "indicators_csv")
out_app <- here::here("app", "data")

scales <- c("commune", "mailles_10km", "mailles_5km", "mailles_1km")

# commune <- terra::vect(file.path(ref_folder, "commune_simple0005_4326.gpkg"))
# mailles <- terra::vect(file.path(ref_folder, "mailles_10km_4326.gpkg"))

meta <- readxl::read_xlsx(
  here::here("data", "derived-data", "megatrends_metadata.xlsx")
)
# save the last update in the app folder
write.csv(
  meta,
  file.path(out_app, "megatrends_metadata.csv"),
  row.names = FALSE
)

srch <- "^XX_.*csv$"
# Same process for commune and maille
for (i in scales) {
  if (i == "commune") {
    shp <- terra::vect(file.path(ref_folder, "commune_simple0005_4326.gpkg"))
    id <- shp$INSEE_COM
    lab <- "INSEE_COM"
  } else {
    shp <- terra::vect(file.path(ref_folder, paste0(i, "_4326.gpkg")))
    id <- shp$cd_sig
    lab <- "cd_sig"
  }

  labi <- gsub("KM$", "km", toupper(gsub("_", "", i)))
  srchi <- gsub("XX", gsub("S", "", labi), srch)

  ifiles <- list.files(ind_folder, srchi, full.names = TRUE)
  # remove EauFrance indicators
  ifiles <- ifiles[!grepl("EauFrance", ifiles)]

  # load all csv
  ind <- lapply(ifiles, read.csv)
  ind <- lapply(ind, function(x) x[match(id, x[, lab]), ])
  # lapply(ind, function(x) all(x$INSEE_COM == id))
  ind <- lapply(ind, rm_col, col = names(shp))
  ind <- do.call(cbind, ind)
  ind <- cbind(data.frame(shp), ind)

  # quick patch for Chelsa data (might not be needed at the end)
  names(ind) <- gsub("\\.", "_", names(ind))

  # calculate new indicators when needed
  # percentage area of organic farming
  maxarea <- ifelse(
    ind$CULTIVATED_AREA_HA < ind$BIO_AREA_HA_2024,
    ind$BIO_AREA_HA_2024,
    ind$CULTIVATED_AREA_HA
  )

  ind$BIO_AREA_PCT_2024 <- ifelse(
    maxarea > 0,
    round(ind$BIO_AREA_HA_2024 / maxarea * 100, 3),
    NA
  )

  # percentage area of organic farming
  ind$GREENSUBS_kEUR_per_HA_2022 <- ifelse(
    ind$CULTIVATED_AREA_HA > 0.1,
    round(ind$GREENSUBS_kEUR_2022 / ind$CULTIVATED_AREA_HA, 3),
    NA
  )

  # merge fraisetlocal.fr and amap
  ind$LOCALSHOPS_DIST_KM_2026 <- apply(
    cbind(ind$AMAP_DIST_KM_2026, ind$FRAISLOCAL_SHOPS_DIST_KM_2026),
    1,
    min,
    na.rm = TRUE
  )

  #re-order indicators
  # meta$Name[!meta$Name %in% names(ind)]

  ind <- ind[, unique(c(names(shp), meta$Name))]
  # apply(is.na(ind), 2, sum)

  # export as csv file
  outi <- paste0("Dataset_", i, ".csv")
  write.csv(
    ind,
    file.path(ind_folder, outi),
    row.names = FALSE
  )

  # export as geopackage for shinyapp
  shp <- cbind(shp, ind[, !names(ind) %in% names(shp)])

  if (i %in% c("commune", "mailles_10km")) {
    # need to be casted as POLYGON
    shp_sf <- sf::st_as_sf(shp)
    shp_poly <- sf::st_cast(shp_sf, "MULTIPOLYGON") |>
      sf::st_cast("POLYGON", do_split = TRUE, warn = FALSE)

    # other slower option
    # shp2 <- st_collection_extract(shp_sf, "POLYGON") |>
    #   st_cast("POLYGON", do_split = TRUE)

    # check that we don't remove areas
    # all.equal(
    #   sum(terra::expanse(shp)),
    #   sum(terra::expanse(terra::vect(shp_poly)))
    # )

    sf::st_write(
      shp_poly,
      file.path(out_app, paste0(i, ".gpkg")),
      append = FALSE
    )
  }
}
