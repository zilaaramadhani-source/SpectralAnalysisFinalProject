project_path <- function(...) {
  file.path(getwd(), ...)
}

load_project_data <- function() {
  boundary_path <- project_path("data", "vector", "Batas_Kecamatan_Banyuwangi.gpkg")
  stats_path <- project_path("data", "tabel", "Zonal_Statistics_Banyuwangi_New.csv")

  boundary <- NULL
  stats <- NULL

  if (file.exists(boundary_path)) {
    boundary <- sf::st_read(boundary_path, quiet = TRUE)
    if (!"WADMKC" %in% names(boundary)) {
      stop("GeoPackage batas harus memiliki kolom WADMKC.")
    }
    boundary <- sf::st_transform(boundary, 4326)
  }

  if (file.exists(stats_path)) {
    stats <- utils::read.csv(stats_path, stringsAsFactors = FALSE,
                             check.names = FALSE, na.strings = c("NA", ""))
    if (!"Kecamatan" %in% names(stats)) {
      stop("CSV statistik harus memiliki kolom Kecamatan.")
    }
  }

  if (is.null(boundary) && is.null(stats)) {
    warning("Data belum ditemukan. Isi folder data/vector dan data/tabel sesuai README.")
  }
  list(boundary = boundary, stats = stats)
}

get_selected_raster <- function(index, map_type) {
  if (identical(map_type, "class")) {
    return(project_path("data", "klasifikasi", paste0(index, "_Class_New.tif")))
  }
  if (identical(map_type, "index")) {
    return(project_path("data", "raster", paste0(index, "_Banyuwangi_New.tif")))
  }
  project_path("data", "klasifikasi", "Composite_Banyuwangi_Final.tif")
}
