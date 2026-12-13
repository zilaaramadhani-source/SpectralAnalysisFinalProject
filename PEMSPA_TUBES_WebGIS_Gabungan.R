OLAH_ULANG <- FALSE
JALANKAN_SERVER <- TRUE
PORT_WEB <- 4321L
MAKS_SEL_WEB <- 500000L

BASE_DIR <- ""
FILE_BATAS <- ""
FILE_STATISTIK <- ""

Sys.unsetenv(c("PROJ_LIB", "PROJ_DATA", "GDAL_DATA"))
packages <- c("terra", "sf", "dplyr", "exactextractr", "leaflet",
              "htmlwidgets", "htmltools", "DT", "servr", "jsonlite")
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
library(terra)
library(sf)
library(dplyr)
library(leaflet)
terraOptions(memfrac = 0.5, progress = 1)

if (nzchar(BASE_DIR)) {
  base_dir <- normalizePath(BASE_DIR, winslash = "/", mustWork = TRUE)
} else {
  message("Pilih script gabungan ini yang disimpan di folder utama proyek.")
  base_dir <- dirname(normalizePath(file.choose(), winslash = "/", mustWork = TRUE))
}
raw_dir <- file.path(base_dir, "Raw_Data")
pre_dir <- file.path(base_dir, "Preprocessing")
class_dir <- file.path(base_dir, "Peta_Klasifikasi")
stats_dir <- file.path(base_dir, "Zonal_Statistic")
web_dir <- file.path(base_dir, "WebGIS")
for (d in c(pre_dir, class_dir, stats_dir, web_dir)) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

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

if (OLAH_ULANG) olah_data()

bangun_webgis <- function() {

harus_ada <- function(path) {
  if (!file.exists(path)) stop("File tidak ditemukan: ", path,
    "\nPeriksa BASE_DIR atau aktifkan OLAH_ULANG jika data mentah lengkap.")
  path
}
file_batas <- harus_ada(if (nzchar(FILE_BATAS)) FILE_BATAS else file.path(class_dir, "Batas_Kecamatan_Banyuwangi.gpkg"))
file_stat <- harus_ada(if (nzchar(FILE_STATISTIK)) FILE_STATISTIK else file.path(stats_dir, "Zonal_Statistics_Banyuwangi_New.csv"))
file_comp <- harus_ada(file.path(class_dir, "Composite_Banyuwangi_Final.tif"))
batas <- sf::st_read(file_batas, quiet = TRUE)
statistik <- read.csv(file_stat, stringsAsFactors = FALSE, check.names = FALSE,
                      na.strings = c("NA", ""))
indeks_nama <- c("NDVI", "NDBI", "NDWI", "NDCI")
sufiks <- c("Mean", "Minimum", "Maximum", "Median", "Std_Dev")
kolom_stat <- unlist(lapply(indeks_nama, function(x) paste(x, sufiks, sep = "_")))
if (!"WADMKC" %in% names(batas)) stop("Batas tidak memiliki kolom WADMKC.")
if (!all(c("Kecamatan", kolom_stat) %in% names(statistik))) {
  stop("Kolom CSV tidak sesuai. Gunakan Zonal_Statistics_Banyuwangi_New.csv.")
}
batas <- batas[, c("WADMKC", attr(batas, "sf_column"))]
batas$WADMKC <- toupper(trimws(batas$WADMKC))
statistik$Kecamatan <- toupper(trimws(statistik$Kecamatan))
if (anyDuplicated(statistik$Kecamatan)) stop("Nama kecamatan pada CSV duplikat.")
if (!nrow(statistik)) stop("CSV statistik tidak memiliki baris data.")
batas <- batas[batas$WADMKC %in% statistik$Kecamatan, ]
if (!nrow(batas)) stop("Tidak ada batas kecamatan yang cocok dengan CSV.")
for (k in kolom_stat) {
  if (all(is.na(statistik[[k]]))) statistik[[k]] <- as.numeric(statistik[[k]])
}

if (anyDuplicated(batas$WADMKC)) stop("Batas harus satu fitur per kecamatan.")
if (!all(vapply(statistik[kolom_stat], is.numeric, logical(1)))) {
  stop("Kolom statistik harus numerik. Periksa format desimal CSV.")
}
tidak_cocok <- setdiff(batas$WADMKC, statistik$Kecamatan)
if (length(tidak_cocok)) warning("Tanpa statistik: ", paste(tidak_cocok, collapse = ", "))
batas <- batas |>
  sf::st_make_valid() |>
  dplyr::left_join(statistik, by = c("WADMKC" = "Kecamatan")) |>
  sf::st_transform(4326)
message("Jumlah kecamatan pada data sumber: ", nrow(batas),
        ". Kelengkapan administrasi tetap perlu diverifikasi.")

aman <- function(x) as.character(htmltools::htmlEscape(as.character(x)))
angka <- function(x) ifelse(is.na(x), "Tidak tersedia", sprintf("%.3f", x))
batas$popup <- vapply(seq_len(nrow(batas)), function(i) {
  baris <- vapply(indeks_nama, function(ind) {
    nilai <- vapply(paste(ind, sufiks, sep = "_"),
                    function(k) angka(batas[[k]][i]), character(1))
    paste0("<tr><td>", ind, "</td>",
           paste0("<td>", nilai, "</td>", collapse = ""), "</tr>")
  }, character(1))
  paste0("<b>Kecamatan ", aman(batas$WADMKC[i]), "</b><br><br>",
    "<table border='1' cellpadding='4' style='border-collapse:collapse;font-size:11px'>",
    "<tr><th>Indeks</th><th>Mean</th><th>Min</th><th>Max</th><th>Median</th><th>SD</th></tr>",
    paste(baris, collapse = ""), "</table>")
}, character(1))

warna_class <- list(
  NDVI = c("#D73027", "#FEE08B", "#A6D96A", "#1A9850"),
  NDBI = c("#FFFFCC", "#A1DAB4", "#41B6C4", "#225EA8"),
  NDWI = c("#FEE8C8", "#FDBB84", "#67A9CF", "#2166AC"),
  NDCI = c("#FFFFD4", "#FED98E", "#FE9929", "#CC4C02")
)
warna_indeks <- list(
  NDVI = c("#D73027", "#FFFFBF", "#1A9850"),
  NDBI = c("#FFFFCC", "#FD8D3C", "#800026"),
  NDWI = c("#A6611A", "#F5F5F5", "#0571B0"),
  NDCI = c("#542788", "#F7F7F7", "#E08214")
)
label_class <- list(
  NDVI = c("1: [-1, 0.2)", "2: [0.2, 0.4)", "3: [0.4, 0.6)", "4: [0.6, 1.01)"),
  NDBI = c("1: [-1, 0)", "2: [0, 0.1)", "3: [0.1, 0.2)", "4: [0.2, 0.3)"),
  NDWI = c("1: [-1, -0.3)", "2: [-0.3, 0)", "3: [0, 0.2)", "4: [0.2, 1.01)"),
  NDCI = c("1: [-1, 0)", "2: [0, 0.1)", "3: [0.1, 0.5)", "4: [0.5, 1.01)")
)
warna_comp <- c("#269447", "#D94B45", "#2879D0", "#A6A6A6")
baca_raster <- function(path) {
  r <- terra::rast(harus_ada(path))
  if (terra::nlyr(r) != 1 || !nzchar(terra::crs(r))) {
    stop("Raster harus satu band dan memiliki CRS valid: ", path)
  }
  r
}
ringankan <- function(r, kelas = FALSE) {
  f <- max(1L, as.integer(ceiling(sqrt(terra::ncell(r) / MAKS_SEL_WEB))))
  if (f > 1) terra::aggregate(r, fact = f,
    fun = if (kelas) "modal" else "mean", na.rm = TRUE) else r
}
cek_kelas <- function(r, nama) {
  f <- terra::freq(r, digits = 8)
  if (!nrow(f)) stop("Raster kelas seluruhnya kosong: ", nama)
  if (!all(f$value %in% 1:4)) {
    stop("Nilai raster ", nama, " bukan hanya kode 1–4. Periksa klasifikasi sumber.")
  }
}

tile_kosong <- paste0("data:image/png;base64,",
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGNgAAIAAAUAAXpeqz8AAAAASUVORK5CYII=")
peta <- leaflet(options = leafletOptions(preferCanvas = TRUE),
                width = "100%", height = "100vh") |>
  addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
           group = "OpenStreetMap") |>
  addProviderTiles(providers$Esri.WorldImagery, group = "Citra Satelit") |>
  addProviderTiles(providers$CartoDB.Positron, group = "Peta Terang") |>
  addTiles(urlTemplate = tile_kosong, group = "Tanpa Basemap",
           attribution = "")
komposit <- baca_raster(file_comp)
cek_kelas(komposit, "Komposit")
peta <- peta |>
  addRasterImage(ringankan(komposit, TRUE),
    colors = colorFactor(warna_comp, levels = 1:4, domain = 1:4,
                         na.color = "transparent"),
    method = "ngb", opacity = 0.8, group = "Tutupan Lahan",
    maxBytes = 16 * 1024 * 1024) |>
  addLegend(colors = warna_comp,
    labels = c("Vegetasi", "Bangunan", "Air", "Awan (proxy)"),
    title = "Tutupan Lahan", group = "Tutupan Lahan", position = "bottomright")

diagnostik <- list()
for (ind in indeks_nama) {
  message("Menyiapkan layer ", ind, " dan ", ind, " Class ...")
  r <- baca_raster(file.path(pre_dir, paste0(ind, "_Banyuwangi_New.tif")))
  rc <- baca_raster(file.path(class_dir, paste0(ind, "_Class_New.tif")))

  frek_kelas <- terra::freq(rc, digits = 8)
  if (!nrow(frek_kelas) || !all(frek_kelas$value %in% 1:4)) {
    warning(ind, " Class memiliki nilai di luar kode 1–4; membuat salinan kelas dari indeks asli.")
    ambang <- switch(ind,
      NDVI = c(-1, 0.2, 0.4, 0.6, 1.01),
      NDBI = c(-1, 0, 0.1, 0.2, 0.3),
      NDWI = c(-1, -0.3, 0, 0.2, 1.01),
      NDCI = c(-1, 0, 0.1, 0.5, 1.01)
    )
    matriks_kelas <- cbind(ambang[1:4], ambang[2:5], 1:4)
    folder_kelas_web <- file.path(base_dir, "Kelas_WebGIS_Diperbaiki")
    dir.create(folder_kelas_web, showWarnings = FALSE, recursive = TRUE)
    rc <- terra::classify(r, matriks_kelas, right = FALSE, others = NA,
      filename = file.path(folder_kelas_web, paste0(ind, "_Class_WebGIS.tif")),
      overwrite = TRUE)
  }
  cek_kelas(rc, paste(ind, "Class"))
  if (!terra::compareGeom(r, rc, stopOnError = FALSE)) {
    stop("Grid raster indeks dan kelas berbeda: ", ind)
  }
  tanpa_kelas <- as.numeric(terra::global(
    !is.na(r) & is.na(rc), "sum", na.rm = TRUE)[1, 1])
  diagnostik[[ind]] <- data.frame(
    Indeks = ind,
    Sel_Indeks_Valid = as.numeric(terra::global(!is.na(r), "sum", na.rm = TRUE)[1, 1]),
    Sel_Indeks_Valid_Tanpa_Kelas = tanpa_kelas
  )
  if (tanpa_kelas > 0) warning(ind, ": ", tanpa_kelas,
    " sel indeks valid tidak memiliki kelas; periksa ambang. Tidak diisi otomatis.")
  pal <- colorNumeric(warna_indeks[[ind]], domain = c(-1, 1), na.color = "transparent")
  palc <- colorFactor(warna_class[[ind]], levels = 1:4, domain = 1:4,
                     na.color = "transparent")
  grup <- paste(ind, "Class")
  peta <- peta |>
    addRasterImage(ringankan(r), colors = pal, method = "bilinear",
      opacity = 0.8, group = ind, maxBytes = 16 * 1024 * 1024) |>
    addLegend(pal = pal, values = c(-1, 1), title = ind,
      position = "bottomright", group = ind) |>
    addRasterImage(ringankan(rc, TRUE), colors = palc, method = "ngb",
      opacity = 0.8, group = grup, maxBytes = 16 * 1024 * 1024) |>
    addLegend(colors = warna_class[[ind]], labels = label_class[[ind]],
      title = grup, position = "bottomright", group = grup)
}
write.csv(do.call(rbind, diagnostik),
          file.path(web_dir, "Diagnostik_Klasifikasi.csv"), row.names = FALSE)

peta <- peta |>
  addMapPane("batasPane", zIndex = 450) |>
  addMapPane("namaPane", zIndex = 650) |>
  addPolygons(data = batas, color = "#222222", weight = 1, fill = FALSE,
    label = ~WADMKC, popup = ~popup,
    popupOptions = popupOptions(maxWidth = 650),
    options = pathOptions(pane = "batasPane"), group = "Batas Kecamatan")
titik_nama <- batas |>
  sf::st_transform(32749) |>
  sf::st_point_on_surface() |>
  sf::st_transform(4326)
xy <- sf::st_coordinates(titik_nama)
titik_nama$lon <- xy[, 1]
titik_nama$lat <- xy[, 2]
peta <- peta |>
  addLabelOnlyMarkers(data = titik_nama, lng = ~lon, lat = ~lat,
    label = ~WADMKC, group = "Nama Kecamatan",
    options = markerOptions(pane = "namaPane", interactive = FALSE),
    labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE,
      style = list("color" = "#111111", "font-size" = "10px", "font-weight" = "bold",
        "text-shadow" = "-1px -1px 2px white, 1px 1px 2px white",
        "pointer-events" = "none"))) |>
  addLayersControl(
    baseGroups = c("OpenStreetMap", "Citra Satelit", "Peta Terang", "Tanpa Basemap"),
    overlayGroups = c("Nama Kecamatan", "Batas Kecamatan", "Tutupan Lahan",
      indeks_nama, paste(indeks_nama, "Class")),
    options = layersControlOptions(collapsed = FALSE)) |>
  hideGroup(c("Citra Satelit", "Peta Terang", "Tanpa Basemap",
              indeks_nama, paste(indeks_nama, "Class"))) |>
  addScaleBar(position = "bottomleft")
bb <- sf::st_bbox(batas)
peta <- peta |>
  fitBounds(as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
            as.numeric(bb["xmax"]), as.numeric(bb["ymax"]))

htmlwidgets::saveWidget(peta, file.path(web_dir, "peta.html"),
  selfcontained = FALSE, title = "Peta Banyuwangi")
write.csv(statistik, file.path(web_dir, "Zonal_Statistics_Banyuwangi_New.csv"), row.names = FALSE, na = "")
dashboard <- r"---(<!DOCTYPE html>
<html lang="id"><head><meta charset="UTF-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Statistik Zonal Banyuwangi</title>
<style>
:root{--navy:#1d2d50;--green:#429465;--muted:#68758a;--line:#e6ebf2}*{box-sizing:border-box}body{margin:0;background:#eef2f8;color:#23304a;font-family:Arial,sans-serif;font-size:14px}main{padding:24px;max-width:1600px;margin:auto}h1{font-size:24px;margin:0 0 7px}h2{font-size:16px;margin:0}p{line-height:1.55}.sub{color:var(--muted);margin:0 0 20px}.cards{display:grid;grid-template-columns:repeat(4,1fr);gap:16px;margin-bottom:20px}.card{padding:21px;color:white;border-radius:13px;box-shadow:0 5px 14px #23304a10;min-height:112px}.card strong{display:block;font-size:34px;margin-bottom:9px}.card small{display:block;font-size:12px;margin-top:7px;opacity:.9}.blue{background:#2f76ad}.green{background:#449b66}.orange{background:#df8b32}.purple{background:#6861a3}.content{display:grid;grid-template-columns:240px minmax(0,1fr);gap:20px;align-items:start}.panel{background:white;border:1px solid var(--line);border-radius:13px;box-shadow:0 5px 15px #23304a06;overflow:hidden}.panel-title{padding:17px 19px;border-bottom:1px solid var(--line)}.controls{padding:18px}.controls label{display:block;font-weight:bold;font-size:12px;margin:0 0 8px}.controls select,.controls input[type=search]{width:100%;border:1px solid #cfd8e4;border-radius:6px;padding:10px;background:white;color:#23304a;margin-bottom:20px}input[type=range]{width:100%;accent-color:var(--green)}.ranges{display:flex;justify-content:space-between;font-variant-numeric:tabular-nums;font-size:12px;color:var(--muted);margin:5px 0 14px}.controls p{font-size:12px;color:var(--muted)}button{cursor:pointer;border:1px solid #cbd5e1;background:#f8fafc;border-radius:6px;padding:8px 11px;color:#253655}.controls button{width:100%}.chart-box{padding:15px 18px;overflow:auto}#chart{min-height:110px}svg{width:100%;display:block}.coverage{margin:18px 0;padding:13px 16px;background:#fff6df;border:1px solid #f1dfaa;border-radius:9px;color:#775b1c;font-size:12px;line-height:1.6}.table-panel{margin-top:20px}.toolbar{padding:15px 19px;display:flex;justify-content:space-between;gap:12px;flex-wrap:wrap}.toolbar input{padding:9px;border:1px solid #cbd5e1;border-radius:6px;min-width:220px}.table-wrap{overflow:auto}table{width:100%;border-collapse:collapse;font-size:12px;white-space:nowrap}th,td{padding:12px 14px;border-bottom:1px solid var(--line);text-align:right}th{background:#f4f7fb;font-size:11px;color:#52617a;cursor:pointer;user-select:none}th:nth-child(2),td:nth-child(2),th:last-child,td:last-child{text-align:left}tr:nth-child(even){background:#fafbfd}tbody tr:hover{background:#edf5f0}.mean{position:relative;min-width:140px}.mean .fill{position:absolute;top:8px;bottom:8px;border-radius:3px;opacity:.19;background:var(--green)}.mean span{position:relative}.missing{color:#8792a4}.table-foot{padding:14px 19px;font-size:12px;color:var(--muted)}#chart-note{font-size:12px;color:var(--muted);margin:8px 0}a{color:#31669c}.hidden{display:none}@media(max-width:950px){.cards{grid-template-columns:repeat(2,1fr)}.content{grid-template-columns:1fr}.controls{display:grid;grid-template-columns:1fr 1fr;gap:12px}.controls p{grid-column:1/-1}.controls select{margin-bottom:0}}@media(max-width:520px){main{padding:14px}.card{padding:16px}.card strong{font-size:27px}.controls{display:block}.controls select{margin-bottom:16px}}
</style></head><body><main>
<h1>Statistik Zonal per Kecamatan</h1><p class="sub">Kabupaten Banyuwangi · Pilih indeks, lihat peringkat, lalu telusuri statistiknya.</p>
<div class="cards"><section class="card blue"><strong id="average">—</strong><span id="average-label">Rata-rata indeks</span><small>Rata-rata sederhana dari mean kecamatan yang tampil</small></section><section class="card green"><strong id="highest">—</strong><span id="highest-name">Tertinggi</span></section><section class="card orange"><strong id="lowest">—</strong><span id="lowest-name">Terendah</span></section><section class="card purple"><strong id="total-count">—</strong><span>Kecamatan dalam CSV</span><small id="available">Memuat data…</small></section></div>
<div class="content"><section class="panel"><h2 class="panel-title">Pilihan tampilan</h2><div class="controls"><div><label for="index">Indeks spektral</label><select id="index"><option value="NDVI">NDVI · Vegetasi</option><option value="NDBI">NDBI · Lahan terbangun</option><option value="NDWI">NDWI · Air</option><option value="NDCI">NDCI · Proxy awan</option></select></div><div><label for="status">Ketersediaan data</label><select id="status"><option value="all">Semua kecamatan dalam CSV</option><option value="valid">Memiliki nilai mean</option><option value="missing">Belum memiliki nilai mean</option></select></div><div><label for="minimum">Batas bawah nilai mean</label><input id="minimum" type="range" step="0.001"><label for="maximum">Batas atas nilai mean</label><input id="maximum" type="range" step="0.001"><div class="ranges"><span id="range-low">—</span><span id="range-high">—</span></div></div><div><label for="order">Urutan peringkat</label><select id="order"><option value="desc">Tertinggi ke terendah</option><option value="asc">Terendah ke tertinggi</option></select><button id="reset" type="button">Atur ulang filter</button></div><p>Peringkat dihitung dari nilai mean indeks, bukan peringkat kualitas lingkungan. Nilai mean yang sama mendapat peringkat yang sama. Data kosong tidak diberi peringkat.</p></div></section>
<section class="panel"><h2 class="panel-title" id="chart-title">Peringkat rata-rata tiap kecamatan</h2><div class="chart-box"><div id="chart"></div><p id="chart-note"></p></div></section></div>
<div class="coverage" id="coverage"></div>
<section class="panel table-panel"><h2 class="panel-title">Tabel rinci</h2><div class="toolbar"><div><button id="download" type="button">Unduh CSV tampilan</button> <button id="download-all" type="button">Unduh CSV seluruh indeks</button></div><input id="search" type="search" placeholder="Cari kecamatan…" aria-label="Cari kecamatan"></div><div class="table-wrap"><table><thead><tr><th data-key="rank">Peringkat ↓</th><th data-key="name">Kecamatan ↕</th><th data-key="mean">Rata-rata ↕</th><th data-key="min">Minimum ↕</th><th data-key="max">Maksimum ↕</th><th data-key="median">Median ↕</th><th data-key="sd">Simpangan baku ↕</th><th>Status</th></tr></thead><tbody id="rows"></tbody></table></div><div class="table-foot" id="table-note"></div></section>
<p class="sub" style="font-size:11px;margin-top:18px">Sumber nilai: CSV hasil pengolahan proyek. Daftar kecamatan mengikuti CSV yang digunakan. Nilai ditampilkan hingga tiga desimal; peringkat memakai presisi asli. NDCI mengikuti formula proxy pada skrip sumber.</p>
</main><script>
const DATA=__DATA_JSON__;
const MAP_NAMES=__MAP_JSON__;
const TOTAL=DATA.length;
const $=id=>document.getElementById(id), finite=x=>typeof x==='number'&&Number.isFinite(x),fmt=x=>finite(x)?x.toFixed(3):'—';
const titles={NDVI:'NDVI · Vegetasi',NDBI:'NDBI · Lahan terbangun',NDWI:'NDWI · Air',NDCI:'NDCI · Proxy awan'},colors={NDVI:'#499465',NDBI:'#d78437',NDWI:'#4289bc',NDCI:'#8971b1'};
let tableKey='rank',tableAsc=true,current=[],ranked=[];
$('total-count').textContent=TOTAL;
const esc=s=>String(s).replace(/[&<>"']/g,c=>({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
function records(){const ind=$('index').value;return DATA.map(d=>({name:d.Kecamatan,mean:d[ind+'_Mean'],min:d[ind+'_Minimum'],max:d[ind+'_Maximum'],median:d[ind+'_Median'],sd:d[ind+'_Std_Dev']}));}
function setRange(){const a=records().map(d=>d.mean).filter(finite);const lo=a.length?Math.floor(Math.min(...a)*1000)/1000:-1,hi=a.length?Math.ceil(Math.max(...a)*1000)/1000:1;for(const id of ['minimum','maximum']){$(id).min=lo;$(id).max=hi===lo?hi+.001:hi;} $('minimum').value=lo;$('maximum').value=hi;}
function svgEl(name,attrs,text){const e=document.createElementNS('http://www.w3.org/2000/svg',name);for(const[k,v]of Object.entries(attrs))e.setAttribute(k,v);if(text!==undefined)e.textContent=text;return e;}
function chart(rows){const host=$('chart');host.replaceChildren();if(!rows.length){host.textContent='Tidak ada nilai mean untuk pilihan ini.';return;}const width=980,left=158,right=68,top=18,bottom=38,rowh=25,height=top+rows.length*rowh+bottom;let lo=Math.min(0,...rows.map(d=>d.mean)),hi=Math.max(0,...rows.map(d=>d.mean));if(lo===hi)hi=lo+1;const span=hi-lo;lo-=span*.03;hi+=span*.04;const x=v=>left+(v-lo)/(hi-lo)*(width-left-right),svg=svgEl('svg',{viewBox:`0 0 ${width} ${height}`,role:'img','aria-label':titles[$('index').value]+' per kecamatan'});for(let i=0;i<=5;i++){const value=lo+(hi-lo)*i/5,xx=x(value);svg.append(svgEl('line',{x1:xx,x2:xx,y1:top,y2:height-bottom,stroke:'#e6ebf2'}));svg.append(svgEl('text',{x:xx,y:height-13,'text-anchor':'middle',fill:'#7b8799','font-size':11},value.toFixed(2)));}svg.append(svgEl('line',{x1:x(0),x2:x(0),y1:top,y2:height-bottom,stroke:'#9aa9b9'}));rows.forEach((d,i)=>{const y=top+i*rowh;svg.append(svgEl('text',{x:left-9,y:y+16,'text-anchor':'end',fill:'#4d5b73','font-size':11},d.name));const rect=svgEl('rect',{x:Math.min(x(0),x(d.mean)),y:y+4,width:Math.max(1,Math.abs(x(d.mean)-x(0))),height:17,rx:2,fill:colors[$('index').value]});rect.append(svgEl('title',{},`${d.name}: ${fmt(d.mean)} · Peringkat ${d.rank}`));svg.append(rect);svg.append(svgEl('text',{x:x(d.mean)+(d.mean<0?-6:6),y:y+16,'text-anchor':d.mean<0?'end':'start',fill:'#4d5b73','font-size':11},fmt(d.mean)));});host.append(svg);}
function render(){let all=records();ranked=all.filter(d=>finite(d.mean)).sort((a,b)=>b.mean-a.mean||a.name.localeCompare(b.name));let last=null,rank=0;ranked.forEach((d,i)=>{if(i===0||d.mean!==last)rank=i+1;d.rank=rank;last=d.mean;});const ranks=new Map(ranked.map(d=>[d.name,d.rank]));all.forEach(d=>d.rank=ranks.get(d.name)??null);const low=+$('minimum').value,high=+$('maximum').value;$('range-low').textContent=fmt(low);$('range-high').textContent=fmt(high);const status=$('status').value,q=$('search').value.trim().toUpperCase();current=all.filter(d=>d.name.includes(q)&&(status!=='valid'||finite(d.mean))&&(status!=='missing'||!finite(d.mean))&&(!finite(d.mean)||(d.mean>=low&&d.mean<=high)));const valid=current.filter(d=>finite(d.mean)).sort((a,b)=>b.mean-a.mean||a.name.localeCompare(b.name));$('average').textContent=valid.length?fmt(valid.reduce((a,b)=>a+b.mean,0)/valid.length):'—';$('average-label').textContent='Rata-rata '+$('index').value;$('highest').textContent=valid.length?fmt(valid[0].mean):'—';$('highest-name').textContent=valid.length?'Tertinggi · '+valid[0].name:'Tertinggi · Tidak ada data';$('lowest').textContent=valid.length?fmt(valid.at(-1).mean):'—';$('lowest-name').textContent=valid.length?'Terendah · '+valid.at(-1).name:'Terendah · Tidak ada data';$('available').textContent=`${ranked.length} memiliki mean · ${TOTAL-ranked.length} belum tersedia`;$('chart-title').textContent='Peringkat rata-rata · '+titles[$('index').value];chart($('order').value==='asc'?[...valid].reverse():valid);$('chart-note').textContent=`${valid.length} kecamatan pada grafik. Peringkat mengacu pada seluruh kecamatan dengan mean valid untuk indeks terpilih, sebelum filter.`;const missing=all.filter(d=>!finite(d.mean)).map(d=>d.name),missingMap=DATA.filter(d=>!MAP_NAMES.includes(d.Kecamatan)).map(d=>d.Kecamatan);$('coverage').textContent=`Jumlah kecamatan dalam CSV: ${TOTAL}. Mean ${$('index').value} tersedia: ${ranked.length}/${TOTAL}. Batas peta tersedia: ${MAP_NAMES.length}/${TOTAL}.`+(missing.length?' Belum ada mean: '+missing.join(', ')+'.':'')+(missingMap.length?' Belum ada batas peta: '+missingMap.join(', ')+'.':'');table();}
function table(){const rows=[...current].sort((a,b)=>{let x=a[tableKey],y=b[tableKey];if(x===null||x===undefined)return y===null||y===undefined?0:1;if(y===null||y===undefined)return-1;return(typeof x==='string'?x.localeCompare(y):x-y)*(tableAsc?1:-1);});const extent=Math.max(.001,...ranked.map(d=>Math.abs(d.mean)));$('rows').innerHTML=rows.map(d=>`<tr class="${finite(d.mean)?'':'missing'}"><td>${d.rank??'—'}</td><td>${esc(d.name)}</td><td class="mean"><div class="fill" style="left:8px;width:${finite(d.mean)?Math.abs(d.mean)/extent*88:0}%;background:${colors[$('index').value]}"></div><span>${fmt(d.mean)}</span></td><td>${fmt(d.min)}</td><td>${fmt(d.max)}</td><td>${fmt(d.median)}</td><td>${fmt(d.sd)}</td><td>${finite(d.mean)?'Mean tersedia':'Belum ada mean'}</td></tr>`).join('');$('table-note').textContent=`Menampilkan ${rows.length} dari ${TOTAL} kecamatan · ${rows.filter(d=>finite(d.mean)).length} memiliki nilai mean. Klik judul kolom untuk mengurutkan.`;}
function csvDownload(name,rows){const csv='\ufeff'+rows.map(r=>r.map(x=>'"'+String(x??'').replace(/"/g,'""')+'"').join(',')).join('\r\n'),url=URL.createObjectURL(new Blob([csv],{type:'text/csv;charset=utf-8;'})),a=document.createElement('a');a.href=url;a.download=name;a.click();setTimeout(()=>URL.revokeObjectURL(url),1000);}
$('download').onclick=()=>csvDownload('Peringkat_'+$('index').value+'_Banyuwangi.csv',[['Peringkat','Kecamatan','Mean','Minimum','Maximum','Median','Std_Dev'],...[...current].sort((a,b)=>(a.rank??999)-(b.rank??999)).map(d=>[d.rank,d.name,d.mean,d.min,d.max,d.median,d.sd])]);$('download-all').onclick=()=>{const keys=Object.keys(DATA[0]);csvDownload('Zonal_Statistics_Banyuwangi.csv',[keys,...DATA.map(d=>keys.map(k=>d[k]))]);};$('index').onchange=()=>{setRange();tableKey='rank';tableAsc=true;render();};for(const id of ['status','order','search'])$(id).addEventListener('input',render);$('minimum').oninput=()=>{if(+$('minimum').value>+$('maximum').value)$('maximum').value=$('minimum').value;render();};$('maximum').oninput=()=>{if(+$('maximum').value<+$('minimum').value)$('minimum').value=$('maximum').value;render();};$('reset').onclick=()=>{$('status').value='all';$('order').value='desc';$('search').value='';setRange();tableKey='rank';tableAsc=true;render();};document.querySelectorAll('th[data-key]').forEach(th=>th.onclick=()=>{tableAsc=tableKey===th.dataset.key?!tableAsc:true;tableKey=th.dataset.key;table();});setRange();render();
</script></body></html>
)---"
data_json <- as.character(jsonlite::toJSON(statistik, dataframe = "rows", na = "null", digits = NA))
data_json <- gsub("<", "\\u003c", data_json, fixed = TRUE)
map_json <- as.character(jsonlite::toJSON(sort(unique(batas$WADMKC)), auto_unbox = FALSE))
dashboard <- sub("__DATA_JSON__", data_json, dashboard, fixed = TRUE)
dashboard <- sub("__MAP_JSON__", map_json, dashboard, fixed = TRUE)
writeLines(enc2utf8(dashboard), file.path(web_dir, "statistik.html"), useBytes = TRUE)

halaman <- r"---(<!DOCTYPE html><html lang="id"><head><meta charset="UTF-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>WebGIS Banyuwangi</title><style>
*{box-sizing:border-box}html,body{height:100%;margin:0;font-family:Arial,sans-serif}body{display:grid;grid-template-columns:215px 1fr;grid-template-rows:56px 1fr;background:#eef2f8}header{grid-column:1/-1;background:linear-gradient(105deg,#1b2946,#36588f);color:white;display:flex;align-items:center;padding:0 22px;font-size:14px;font-weight:bold}aside{background:#19243e;color:#c4cede;padding:22px 12px}aside a{display:block;padding:14px 12px;color:#dce5f1;text-decoration:none;border-radius:7px;margin-bottom:6px;font-size:13px}aside a:hover,aside a.active{background:#30466d;color:white}.info{background:#24324e;border-radius:9px;padding:15px 12px;font-size:11px;line-height:1.7;margin-top:28px}.info b{color:white}iframe{width:100%;height:100%;min-height:0;min-width:0;border:0;background:white}@media(max-width:700px){body{grid-template-columns:1fr;grid-template-rows:50px 50px 1fr}aside{display:flex;padding:5px}.info{display:none}aside a{padding:12px}header{font-size:12px}}
</style></head><body><header>WebGIS Indeks Spektral Kabupaten Banyuwangi</header><aside><a href="peta.html" target="konten" class="active">Peta interaktif</a><a href="statistik.html" target="konten">Statistik zonal</a><div class="info"><b>Indeks Spektral Sentinel-2</b><br>Kabupaten Banyuwangi<br>__CSV_COUNT__ kecamatan dalam CSV<br><br><b>Dibuat oleh</b><br>Renzo Buala Harefa<br>Azila Faradina Ramadhani<br>Teknik Geomatika ITS</div></aside><iframe src="peta.html" name="konten" title="Peta dan statistik Banyuwangi"></iframe><script>document.querySelectorAll("aside a").forEach(a=>a.addEventListener("click",()=>{document.querySelectorAll("aside a").forEach(x=>x.classList.remove("active"));a.classList.add("active");}));</script></body></html>)---"
halaman <- sub("__CSV_COUNT__", as.character(nrow(statistik)), halaman, fixed = TRUE)
writeLines(enc2utf8(halaman), file.path(web_dir, "index.html"), useBytes = TRUE)

peluncur <- c(
  'if (!requireNamespace("servr", quietly = TRUE)) install.packages("servr", repos = "https://cloud.r-project.org")',
  'file_index <- file.choose()',
  'if (basename(file_index) != "index.html") stop("Pilih index.html.")',
  'servr::httd(dir = dirname(file_index), port = 4321L, browser = FALSE)',
  'browseURL("http://127.0.0.1:4321/index.html")'
)
writeLines(peluncur, file.path(web_dir, "Jalankan_WebGIS.R"))
writeLines(c(
  "WEBGIS BANYUWANGI — PETUNJUK",
  "1. Ekstrak seluruh folder; jangan pisahkan HTML dan folder *_files.",
  "2. Di RStudio buka Jalankan_WebGIS.R, klik Source, pilih index.html.",
  "3. Biarkan sesi R dan server aktif selama website digunakan.",
  "4. Gunakan HTTP lokal; membuka HTML dengan klik ganda dapat menyebabkan OSM 403.",
  "5. Internet diperlukan untuk basemap. localhost bukan tautan publik.",
  "6. Untuk dibagikan tanpa RStudio, unggah isi folder ini ke hosting statis.",
  "7. Indeks dan kelas dapat on/off; gunakan satu raster agar warna tidak bertumpuk.",
  "8. Statistik memakai data analisis asli; raster web telah diperkecil.",
  "9. Area NoData tidak diisi buatan. Periksa Diagnostik_Klasifikasi.csv.",
  "10. Komposit: awan menimpa air, air menimpa bangunan, bangunan menimpa vegetasi.",
  "11. Pixel yang tidak memenuhi aturan komposit tetap NA (transparan).",
  "12. NDBI kelas sumber hanya mencakup [-1,0.3); nilai lain perlu evaluasi ambang.",
  "13. NDCI adalah proxy mengikuti formula dan ambang sumber; validasi tetap diperlukan.",
  "14. Jumlah/kelengkapan kecamatan dan dua tanggal akuisisi harus dijelaskan di laporan.",
  "15. PNG komposit dari pengolahan adalah gambar hasil, belum layout cetak lengkap."
), file.path(web_dir, "PETUNJUK.txt"))
stopifnot(all(file.exists(file.path(web_dir, c("peta.html", "statistik.html", "index.html")))))
message("Website berhasil disimpan: ", web_dir)

if (JALANKAN_SERVER) {
  tryCatch({
    servr::httd(dir = web_dir, port = PORT_WEB, browser = FALSE)
    browseURL(sprintf("http://127.0.0.1:%d/index.html", PORT_WEB))
  }, error = function(e) {
    message("HTML sudah tersimpan, tetapi server gagal dimulai: ", conditionMessage(e),
      "\nPeriksa port/server lama. Jangan mengulang pengolahan data.")
  })
}

}

bangun_webgis()

stopifnot(file.exists(file.path(web_dir, "index.html")))

servr::httd(
  dir = web_dir,
  port = 4323,
  browser = FALSE,
  daemon = TRUE
)

browseURL("http://127.0.0.1:4323/index.html")