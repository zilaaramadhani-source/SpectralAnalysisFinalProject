olah_data <- function() {

safe_lhl <- file.path(
  raw_dir,
  "S2C_MSIL2A_20261115T022951_N0513_R046_T49LHL_20261115T045509.SAFE"
)

safe_mhm <- file.path(
  raw_dir,
  "S2C_MSIL2A_20261205T023101_N0513_R046_T49MHM_20261205T054828.SAFE"
)

shp_path <- file.path(
  raw_dir,
  "KAB. BANYUWANGI",
  "ADMINISTRASIDESA_AR_25K.shp"
)

if (!dir.exists(safe_lhl)) stop("Folder SAFE T49LHL tidak ditemukan: ", safe_lhl)
if (!dir.exists(safe_mhm)) stop("Folder SAFE T49MHM tidak ditemukan: ", safe_mhm)
if (!file.exists(shp_path)) stop("Shapefile tidak ditemukan: ", shp_path)

find_band <- function(safe_folder, band, resolution) {

  pattern <- paste0("_", band, "_", resolution, "m\\.jp2$")

  files <- list.files(
    safe_folder,
    pattern = pattern,
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(files) != 1) {
    stop(
      "Seharusnya ditemukan tepat 1 file ", band,
      " pada ", basename(safe_folder),
      ", tetapi ditemukan ", length(files),
      ". Periksa folder SAFE."
    )
  }

  return(files)
}

file_b03_1 <- find_band(safe_lhl, "B03", 10)
file_b04_1 <- find_band(safe_lhl, "B04", 10)
file_b08_1 <- find_band(safe_lhl, "B08", 10)
file_b11_1 <- find_band(safe_lhl, "B11", 20)

file_b03_2 <- find_band(safe_mhm, "B03", 10)
file_b04_2 <- find_band(safe_mhm, "B04", 10)
file_b08_2 <- find_band(safe_mhm, "B08", 10)
file_b11_2 <- find_band(safe_mhm, "B11", 20)

cat("\nFile band yang digunakan:\n")
print(c(file_b03_1, file_b04_1, file_b08_1, file_b11_1))
print(c(file_b03_2, file_b04_2, file_b08_2, file_b11_2))

admin_desa <- sf::st_read(shp_path, quiet = TRUE)

if (!("WADMKK" %in% names(admin_desa))) {
  stop("Kolom WADMKK tidak ditemukan pada shapefile.")
}

if (!("WADMKC" %in% names(admin_desa))) {
  stop("Kolom WADMKC tidak ditemukan pada shapefile.")
}

admin_bwi <- admin_desa %>%
  filter(toupper(trimws(WADMKK)) == "BANYUWANGI") %>%
  st_make_valid()

if (nrow(admin_bwi) == 0) {
  stop("Tidak ada fitur dengan WADMKK = BANYUWANGI. Periksa isi atribut.")
}

batas_kecamatan <- admin_bwi %>%
  group_by(WADMKC) %>%
  summarise(geometry = st_union(geometry), .groups = "drop") %>%
  st_make_valid()

cat("\nJumlah kecamatan pada shapefile:", nrow(batas_kecamatan), "\n")
print(batas_kecamatan$WADMKC)

b03_1 <- terra::rast(file_b03_1)
b04_1 <- terra::rast(file_b04_1)
b08_1 <- terra::rast(file_b08_1)
b11_1 <- terra::rast(file_b11_1)

b03_2 <- terra::rast(file_b03_2)
b04_2 <- terra::rast(file_b04_2)
b08_2 <- terra::rast(file_b08_2)
b11_2 <- terra::rast(file_b11_2)

cat("\nCRS B04 tile 1:\n")
print(terra::crs(b04_1))

cat("\nCRS B04 tile 2:\n")
print(terra::crs(b04_2))

if (terra::crs(b04_1) == "" || terra::crs(b04_2) == "") {
  stop("CRS raster tidak terbaca. Periksa konfigurasi PROJ/GDAL.")
}

crs_target <- terra::crs(b04_1)

if (!(terra::same.crs(b03_1, b04_1) &&
      terra::same.crs(b08_1, b04_1) &&
      terra::same.crs(b11_1, b04_1) &&
      terra::same.crs(b03_2, b04_2) &&
      terra::same.crs(b08_2, b04_2) &&
      terra::same.crs(b11_2, b04_2) &&
      terra::same.crs(b04_1, b04_2))) {
  stop("CRS antarband atau antartile tidak sama. Jangan lanjut mosaic.")
}

stopifnot(all(terra::res(b03_1) == c(10, 10)))
stopifnot(all(terra::res(b04_1) == c(10, 10)))
stopifnot(all(terra::res(b08_1) == c(10, 10)))
stopifnot(all(terra::res(b11_1) == c(20, 20)))

b03_mosaic <- terra::mosaic(
  b03_1, b03_2,
  fun = "first",
  filename = file.path(pre_dir, "B03_Mosaic.tif"),
  overwrite = TRUE
)

b04_mosaic <- terra::mosaic(
  b04_1, b04_2,
  fun = "first",
  filename = file.path(pre_dir, "B04_Mosaic.tif"),
  overwrite = TRUE
)

b08_mosaic <- terra::mosaic(
  b08_1, b08_2,
  fun = "first",
  filename = file.path(pre_dir, "B08_Mosaic.tif"),
  overwrite = TRUE
)

b11_mosaic <- terra::mosaic(
  b11_1, b11_2,
  fun = "first",
  filename = file.path(pre_dir, "B11_Mosaic_20m.tif"),
  overwrite = TRUE
)

cat("\nExtent B03:\n"); print(terra::ext(b03_mosaic))
cat("\nExtent B04:\n"); print(terra::ext(b04_mosaic))
cat("\nExtent B08:\n"); print(terra::ext(b08_mosaic))
cat("\nExtent B11:\n"); print(terra::ext(b11_mosaic))

b11_10m <- terra::resample(
  b11_mosaic,
  b04_mosaic,
  method = "bilinear",
  filename = file.path(pre_dir, "B11_10m.tif"),
  overwrite = TRUE
)

grid_ok <- terra::compareGeom(
  b03_mosaic,
  b04_mosaic,
  b08_mosaic,
  b11_10m,
  crs = TRUE,
  ext = TRUE,
  rowcol = TRUE,
  res = TRUE,
  stopOnError = FALSE
)

cat("\nApakah grid seluruh band sama? ", grid_ok, "\n")

if (!isTRUE(grid_ok)) {
  stop("Grid band belum sama. Periksa kembali raster.")
}

batas_kecamatan_raster <- sf::st_transform(batas_kecamatan, terra::crs(b04_mosaic))
batas_vect <- terra::vect(batas_kecamatan_raster)
b03_area <- terra::mask(terra::crop(b03_mosaic, batas_vect), batas_vect)
b04_area <- terra::mask(terra::crop(b04_mosaic, batas_vect), batas_vect)
b08_area <- terra::mask(terra::crop(b08_mosaic, batas_vect), batas_vect)
b11_area <- terra::mask(terra::crop(b11_10m, batas_vect), batas_vect)
terra::writeRaster(b03_area, file.path(pre_dir, "B03_Banyuwangi.tif"), overwrite = TRUE)
terra::writeRaster(b04_area, file.path(pre_dir, "B04_Banyuwangi.tif"), overwrite = TRUE)
terra::writeRaster(b08_area, file.path(pre_dir, "B08_Banyuwangi.tif"), overwrite = TRUE)
terra::writeRaster(b11_area, file.path(pre_dir, "B11_Banyuwangi_10m.tif"), overwrite = TRUE)

red <- b04_area / 10000
green <- b03_area / 10000
nir <- b08_area / 10000
swir <- b11_area / 10000

ndvi_new <- (nir - red) / (nir + red)
terra::plot(
  ndvi_new,
  main = "Peta NDVI Kabupaten Banyuwangi",
  col = hcl.colors(100, "RdYlGn", rev = FALSE)
)

ndbi_new <- (swir - nir) / (swir + nir)
terra::plot(
  ndbi_new,
  main = "Peta NDBI Kabupaten Banyuwangi",
  col = hcl.colors(100, "RdYlGn", rev = FALSE)
)

ndwi_new <- (green - nir) / (green + nir)
terra::plot(
  ndwi_new,
  main = "Peta NDWI Kabupaten Banyuwangi",
  col = hcl.colors(100, "RdYlGn", rev = FALSE)
)

ndci_new <- (red - swir) / (red + swir)
terra::plot(
  ndci_new,
  main = "Peta NDCI Kabupaten Banyuwangi",
  col = hcl.colors(100, "RdYlGn", rev = FALSE)
)

terra::writeRaster(ndvi_new, file.path(pre_dir, "NDVI_Banyuwangi_New.tif"), overwrite = TRUE)
terra::writeRaster(ndbi_new, file.path(pre_dir, "NDBI_Banyuwangi_New.tif"), overwrite = TRUE)
terra::writeRaster(ndwi_new, file.path(pre_dir, "NDWI_Banyuwangi_New.tif"), overwrite = TRUE)
terra::writeRaster(ndci_new, file.path(pre_dir, "NDCI_Banyuwangi_New.tif"), overwrite = TRUE)

print(terra::compareGeom(
  ndvi_new, ndbi_new, ndwi_new, ndci_new,
  stopOnError = FALSE
))

print(terra::global(ndvi_new, "range", na.rm = TRUE))
print(terra::global(ndbi_new, "range", na.rm = TRUE))
print(terra::global(ndwi_new, "range", na.rm = TRUE))
print(terra::global(ndci_new, "range", na.rm = TRUE))

png(file.path(pre_dir, "Histogram_Indeks.png"),
    width = 2000, height = 1600, res = 200)

par(mfrow = c(2, 2))

s_ndvi <- terra::spatSample(ndvi_new, size = 100000, method = "random",
                            na.rm = TRUE, values = TRUE)
s_ndbi <- terra::spatSample(ndbi_new, size = 100000, method = "random",
                            na.rm = TRUE, values = TRUE)
s_ndwi <- terra::spatSample(ndwi_new, size = 100000, method = "random",
                            na.rm = TRUE, values = TRUE)
s_ndci <- terra::spatSample(ndci_new, size = 100000, method = "random",
                            na.rm = TRUE, values = TRUE)

graphics::hist(s_ndvi[, 1], main = "Histogram NDVI", xlab = "NDVI")
graphics::hist(s_ndbi[, 1], main = "Histogram NDBI", xlab = "NDBI")
graphics::hist(s_ndwi[, 1], main = "Histogram NDWI", xlab = "NDWI")
graphics::hist(s_ndci[, 1], main = "Histogram NDCI Proxy", xlab = "NDCI proxy")
par(mfrow = c(1, 1))
dev.off()

rcl_ndvi <- matrix(c(
  -1, 0.2, 1,
  0.2, 0.4, 2,
  0.4, 0.6, 3,
  0.6, 1.01, 4
), ncol = 3, byrow = TRUE)
ndvi_class_new <- terra::classify(ndvi_new, rcl_ndvi, right = FALSE, others = NA)
terra::writeRaster(ndvi_class_new, file.path(class_dir, "NDVI_Class_New.tif"), overwrite = TRUE)
rcl_ndbi <- matrix(c(
  -1, 0, 1,
  0, 0.1, 2,
  0.1, 0.2, 3,
  0.2, 0.3, 4
), ncol = 3, byrow = TRUE)
ndbi_class_new <- terra::classify(ndbi_new, rcl_ndbi, right = FALSE, others = NA)
terra::writeRaster(ndbi_class_new, file.path(class_dir, "NDBI_Class_New.tif"), overwrite = TRUE)
rcl_ndwi <- matrix(c(
  -1, -0.3, 1,
  -0.3, 0, 2,
  0, 0.2, 3,
  0.2, 1.01, 4
), ncol = 3, byrow = TRUE)
ndwi_class_new <- terra::classify(ndwi_new, rcl_ndwi, right = FALSE, others = NA)
terra::writeRaster(ndwi_class_new, file.path(class_dir, "NDWI_Class_New.tif"), overwrite = TRUE)
rcl_ndci <- matrix(c(
  -1, 0, 1,
  0, 0.1, 2,
  0.1, 0.5, 3,
  0.5, 1.01, 4
), ncol = 3, byrow = TRUE)
ndci_class_new <- terra::classify(ndci_new, rcl_ndci, right = FALSE, others = NA)
terra::writeRaster(ndci_class_new, file.path(class_dir, "NDCI_Class_New.tif"), overwrite = TRUE)

composite <- terra::ifel(
  !is.na(ndvi_new) & ndvi_new >= 0.2,
  1,
  NA
)

composite <- terra::ifel(
  !is.na(ndbi_new) & ndbi_new >= 0,
  2,
  composite
)

composite <- terra::ifel(
  !is.na(ndwi_new) & ndwi_new >= 0.2,
  3,
  composite
)

composite <- terra::ifel(
  !is.na(ndci_new) & ndci_new >= 0.1 & ndci_new <= 0.5,
  4,
  composite
)

composite_final <- terra::mask(
  terra::crop(composite, batas_vect),
  batas_vect
)

terra::writeRaster(
  composite_final,
  file.path(class_dir, "Composite_Banyuwangi_Final.tif"),
  overwrite = TRUE
)

png(file.path(class_dir, "Composite_Banyuwangi_Final.png"),
    width = 2600, height = 1800, res = 200)

terra::plot(
  composite_final,
  type = "classes",
  col = c("#269447", "#D94B45", "#2879D0", "#A6A6A6"),
  main = "Land Cover Classification - Banyuwangi",
  axes = TRUE
)

legend(
  "bottomleft",
  legend = c("Vegetation", "Buildings", "Water", "Clouds"),
  fill = c("#269447", "#D94B45", "#2879D0", "#A6A6A6"),
  title = "Land Cover",
  cex = 0.8,
  bg = "white"
)

plot(sf::st_geometry(batas_kecamatan_raster),
     add = TRUE, border = "black", lwd = 0.3)
dev.off()

batas_kecamatan_raster <- st_transform(
  batas_kecamatan,
  crs = terra::crs(ndvi_new)
)

hitung_statistik <- function(r, batas, prefix) {

  hasil <- exactextractr::exact_extract(
    r,
    batas,
    fun = c("mean", "min", "max", "median", "stdev")
  )

  hasil <- as.data.frame(hasil)

  hasil <- cbind(
    Kecamatan = batas$WADMKC,
    hasil
  )

  names(hasil) <- c(
    "Kecamatan",
    paste0(prefix, "_", c(
      "Mean", "Minimum", "Maximum", "Median", "Std_Dev"
    ))
  )

  return(hasil)
}

stat_ndvi_new <- hitung_statistik(ndvi_new, batas_kecamatan_raster, "NDVI")
stat_ndbi_new <- hitung_statistik(ndbi_new, batas_kecamatan_raster, "NDBI")
stat_ndwi_new <- hitung_statistik(ndwi_new, batas_kecamatan_raster, "NDWI")
stat_ndci_new <- hitung_statistik(ndci_new, batas_kecamatan_raster, "NDCI")

zonal_stats_new <- stat_ndvi_new %>%
  left_join(stat_ndbi_new, by = "Kecamatan") %>%
  left_join(stat_ndwi_new, by = "Kecamatan") %>%
  left_join(stat_ndci_new, by = "Kecamatan")

print(zonal_stats_new)

write.csv(
  zonal_stats_new,
  file.path(stats_dir, "Zonal_Statistics_Banyuwangi_New.csv"),
  row.names = FALSE
)

sf::st_write(
  batas_kecamatan_raster,
  file.path(class_dir, "Batas_Kecamatan_Banyuwangi.gpkg"),
  delete_dsn = TRUE,
  quiet = TRUE
)

cat("\n============================================\n")
cat("WORKFLOW PEMSPA SELESAI\n")
cat("Jumlah kecamatan:", nrow(batas_kecamatan_raster), "\n")
cat("Output raster:", pre_dir, "\n")
cat("Output klasifikasi:", class_dir, "\n")
cat("Output zonal statistics:", stats_dir, "\n")
cat("============================================\n")

}
