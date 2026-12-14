BASE_DIR <- ""
OLAH_ULANG <- FALSE
MAKS_SEL_WEB <- 500000L

paket <- c("shiny", "shinydashboard", "leaflet", "sf", "terra", "dplyr", "DT", "plotly", "htmltools", "htmlwidgets")
belum_ada <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(belum_ada)) {
  stop("Pasang paket ini melalui Console sebelum Run App: install.packages(c(",
       paste(sprintf('"%s"', belum_ada), collapse = ", "), "))", call. = FALSE)
}
library(shiny)
library(shinydashboard)
library(leaflet)
library(sf)
library(terra)
library(dplyr)
terra::terraOptions(memfrac = 0.5, progress = 1)

APP_DIR <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
calon_folder <- unique(c(BASE_DIR, Sys.getenv("BANYUWANGI_PROJECT_DIR"), APP_DIR,
                         dirname(APP_DIR), dirname(dirname(APP_DIR))))
calon_folder <- calon_folder[nzchar(calon_folder)]
cocok <- vapply(calon_folder, function(p) {
  dir.exists(file.path(p, "Preprocessing")) && dir.exists(file.path(p, "Peta_Klasifikasi"))
}, logical(1))
folder_awal <- if (any(cocok)) calon_folder[which(cocok)[1]] else APP_DIR
indeks_nama <- c("NDVI", "NDBI", "NDWI", "NDCI")
sufiks <- c("Mean", "Minimum", "Maximum", "Median", "Std_Dev")
judul_indeks <- c(NDVI = "NDVI · Vegetasi", NDBI = "NDBI · Lahan terbangun",
                  NDWI = "NDWI · Air", NDCI = "NDCI · Proxy awan")
warna_grafik <- c(NDVI = "#469466", NDBI = "#D48A35", NDWI = "#3E8DBD", NDCI = "#8270B2")
warna_indeks <- list(NDVI = c("#D73027", "#FFFFBF", "#1A9850"),
                     NDBI = c("#FFFFCC", "#FD8D3C", "#800026"),
                     NDWI = c("#A6611A", "#F5F5F5", "#0571B0"),
                     NDCI = c("#542788", "#F7F7F7", "#E08214"))
warna_class <- list(NDVI = c("#D73027", "#FEE08B", "#A6D96A", "#1A9850"),
                    NDBI = c("#FFFFCC", "#A1DAB4", "#41B6C4", "#225EA8"),
                    NDWI = c("#FEE8C8", "#FDBB84", "#67A9CF", "#2166AC"),
                    NDCI = c("#FFFFD4", "#FED98E", "#FE9929", "#CC4C02"))
ambang <- list(NDVI = c(-1, 0.2, 0.4, 0.6, 1.01), NDBI = c(-1, 0, 0.1, 0.2, 0.3),
               NDWI = c(-1, -0.3, 0, 0.2, 1.01), NDCI = c(-1, 0, 0.1, 0.5, 1.01))
label_class <- lapply(ambang, function(x) {
  paste0(1:4, ": [", x[1:4], ", ", x[2:5], ")")
})
pilihan_layer <- c("Tutupan Lahan", indeks_nama, paste(indeks_nama, "Class"))
format_angka <- function(x) ifelse(is.finite(x), sprintf("%.3f", x), "—")
aman <- function(x) as.character(htmltools::htmlEscape(as.character(x)))

harus_ada <- function(path) {
  if (!file.exists(path)) stop("File tidak ditemukan: ", path, call. = FALSE)
  path
}

baca_proyek <- function(folder) {
  folder <- normalizePath(trimws(folder), winslash = "/", mustWork = TRUE)
  pre_dir <- file.path(folder, "Preprocessing")
  class_dir <- file.path(folder, "Peta_Klasifikasi")
  stats_dir <- file.path(folder, "Zonal_Statistic")
  if (isTRUE(OLAH_ULANG)) {
    if (!requireNamespace("exactextractr", quietly = TRUE)) {
      stop("Mode olah ulang membutuhkan paket exactextractr.", call. = FALSE)
    }
    source(harus_ada(file.path(APP_DIR, "pengolahan.R")), local = TRUE)
    base_dir <- folder
    raw_dir <- file.path(folder, "Raw_Data")
    for (p in c(pre_dir, class_dir, stats_dir)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
    olah_data()
  }
  csv <- harus_ada(file.path(stats_dir, "Zonal_Statistics_Banyuwangi_New.csv"))
  statistik <- read.csv(csv, stringsAsFactors = FALSE, check.names = FALSE,
                        na.strings = c("NA", "", "NaN"))
  kolom <- unlist(lapply(indeks_nama, function(x) paste(x, sufiks, sep = "_")))
  if (!nrow(statistik) || !all(c("Kecamatan", kolom) %in% names(statistik))) {
    stop("CSV harus berisi Kecamatan dan 20 kolom statistik empat indeks.", call. = FALSE)
  }
  statistik <- statistik[, c("Kecamatan", kolom), drop = FALSE]
  statistik$Kecamatan <- toupper(trimws(statistik$Kecamatan))
  if (anyNA(statistik$Kecamatan) || any(!nzchar(statistik$Kecamatan)) ||
      anyDuplicated(statistik$Kecamatan)) stop("Nama kecamatan CSV kosong atau duplikat.", call. = FALSE)
  for (k in kolom) {
    nilai <- suppressWarnings(as.numeric(statistik[[k]]))
    if (any(!is.na(statistik[[k]]) & is.na(nilai))) {
      stop("Kolom CSV bukan numerik: ", k, call. = FALSE)
    }
    nilai[!is.finite(nilai)] <- NA_real_
    statistik[[k]] <- nilai
  }
  gpkg <- file.path(class_dir, "Batas_Kecamatan_Banyuwangi.gpkg")
  shp <- file.path(class_dir, "Batas_Kecamatan_Banyuwangi.shp")
  path_batas <- if (file.exists(gpkg)) gpkg else harus_ada(shp)
  batas <- sf::st_read(path_batas, quiet = TRUE)
  if (!"WADMKC" %in% names(batas)) stop("Batas tidak memiliki kolom WADMKC.", call. = FALSE)
  if (is.na(sf::st_crs(batas))) stop("CRS batas tidak tersedia.", call. = FALSE)
  batas <- batas[, c("WADMKC", attr(batas, "sf_column"))]
  batas$WADMKC <- toupper(trimws(batas$WADMKC))
  batas <- batas[batas$WADMKC %in% statistik$Kecamatan, ]
  if (!nrow(batas)) stop("Nama kecamatan pada batas dan CSV tidak cocok.", call. = FALSE)
  batas <- sf::st_make_valid(batas)
  batas <- dplyr::summarise(dplyr::group_by(batas, WADMKC), .groups = "drop")
  batas <- dplyr::left_join(batas, statistik, by = c("WADMKC" = "Kecamatan"))
  batas <- sf::st_transform(batas, 4326)
  batas$popup <- vapply(seq_len(nrow(batas)), function(i) {
    baris <- vapply(indeks_nama, function(ind) {
      nilai <- vapply(paste(ind, sufiks, sep = "_"), function(k) {
        format_angka(batas[[k]][i])
      }, character(1))
      paste0("<tr><td>", ind, "</td>", paste0("<td>", nilai, "</td>", collapse = ""), "</tr>")
    }, character(1))
    paste0("<b>Kecamatan ", aman(batas$WADMKC[i]), "</b><br><br>",
      "<table border='1' cellpadding='4' style='border-collapse:collapse;font-size:11px'>",
      "<tr><th>Indeks</th><th>Mean</th><th>Min</th><th>Max</th><th>Median</th><th>SD</th></tr>",
      paste(baris, collapse = ""), "</table>")
  }, character(1))
  titik <- suppressWarnings(sf::st_point_on_surface(sf::st_transform(batas, 32749)))
  titik <- sf::st_transform(titik, 4326)
  xy <- sf::st_coordinates(titik)
  titik$lon <- xy[, 1]
  titik$lat <- xy[, 2]
  paths <- c("Tutupan Lahan" = file.path(class_dir, "Composite_Banyuwangi_Final.tif"))
  for (ind in indeks_nama) {
    paths[ind] <- file.path(pre_dir, paste0(ind, "_Banyuwangi_New.tif"))
    paths[paste(ind, "Class")] <- file.path(class_dir, paste0(ind, "_Class_New.tif"))
  }
  list(folder = folder, statistik = statistik, batas = batas, titik = titik,
       paths = paths, cache = new.env(parent = emptyenv()), bb = sf::st_bbox(batas),
       tanpa_batas = setdiff(statistik$Kecamatan, batas$WADMKC))
}

baca_layer <- function(dat, nama) {
  if (exists(nama, envir = dat$cache, inherits = FALSE)) return(get(nama, envir = dat$cache))
  kelas <- identical(nama, "Tutupan Lahan") || grepl(" Class$", nama)
  ind <- sub(" Class$", "", nama)
  path <- unname(dat$paths[nama])
  pesan <- NULL
  if (grepl(" Class$", nama) && !file.exists(path)) {
    r <- terra::rast(harus_ada(unname(dat$paths[ind])))
    if (!nzchar(terra::crs(r)) || terra::nlyr(r) != 1) stop("Raster indeks tidak valid: ", ind)
    x <- ambang[[ind]]
    r <- terra::classify(r, cbind(x[1:4], x[2:5], 1:4), right = FALSE, others = NA)
    pesan <- paste("Layer kelas", ind, "dibentuk dari indeks karena file kelas tidak ditemukan.")
  } else {
    r <- terra::rast(harus_ada(path))
  }
  if (terra::nlyr(r) != 1 || !nzchar(terra::crs(r))) stop("Raster harus satu band dan memiliki CRS: ", nama)
  if (kelas) {
    frek <- terra::freq(r, digits = 8)
    if (!nrow(frek)) stop("Raster seluruhnya NoData: ", nama)
    if (!all(frek$value %in% 1:4)) {
      if (identical(nama, "Tutupan Lahan")) stop("Komposit harus memakai kode kelas 1–4.")
      asli <- terra::rast(harus_ada(unname(dat$paths[ind])))
      x <- ambang[[ind]]
      r <- terra::classify(asli, cbind(x[1:4], x[2:5], 1:4), right = FALSE, others = NA)
      pesan <- paste("Nilai kelas lama", ind, "diperbaiki dalam memori; file asli tidak diubah.")
    }
  }
  f <- max(1L, as.integer(ceiling(sqrt(terra::ncell(r) / MAKS_SEL_WEB))))
  if (f > 1) r <- terra::aggregate(r, fact = f, fun = if (kelas) "modal" else "mean", na.rm = TRUE)
  if (identical(nama, "Tutupan Lahan")) {
    warna <- c("#269447", "#D94B45", "#2879D0", "#A6A6A6")
    labels <- c("Vegetasi", "Bangunan", "Air", "Awan (proxy)")
  } else if (kelas) {
    warna <- warna_class[[ind]]
    labels <- label_class[[ind]]
  } else {
    warna <- warna_indeks[[ind]]
    labels <- NULL
  }
  pal <- if (kelas) colorFactor(warna, levels = 1:4, domain = 1:4, na.color = "transparent") else {
    colorNumeric(warna, domain = c(-1, 1), na.color = "transparent")
  }
  hasil <- list(r = r, pal = pal, warna = warna, labels = labels,
                kelas = kelas, nama = nama, pesan = pesan)
  assign(nama, hasil, envir = dat$cache)
  hasil
}

pasang_layer <- function(peta, layer, opacity) {
  peta <- addRasterImage(peta, layer$r, colors = layer$pal,
    method = if (layer$kelas) "ngb" else "bilinear", opacity = opacity,
    group = "Raster Aktif", layerId = "raster_aktif", maxBytes = 16 * 1024 * 1024)
  if (layer$kelas) {
    addLegend(peta, colors = layer$warna, labels = layer$labels,
      title = layer$nama, position = "bottomright", layerId = "legenda_raster")
  } else {
    addLegend(peta, pal = layer$pal, values = c(-1, 1), title = layer$nama,
      position = "bottomright", layerId = "legenda_raster")
  }
}

pasang_basemap <- function(peta, nama) {
  if (nama == "OpenStreetMap") return(addTiles(peta,
    urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png"))
  if (nama == "Citra Satelit") return(addProviderTiles(peta, providers$Esri.WorldImagery))
  if (nama == "Peta Terang") return(addProviderTiles(peta, providers$CartoDB.Positron))
  peta
}

buat_peta <- function(dat, basemap, batas_on, nama_on) {
  p <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
    addMapPane("batasPane", zIndex = 450) |>
    addMapPane("namaPane", zIndex = 650)
  p <- pasang_basemap(p, basemap)
  p <- addPolygons(p, data = dat$batas, layerId = ~WADMKC, color = "#293246", weight = 1,
    fill = FALSE, label = ~WADMKC, popup = ~popup,
    options = pathOptions(pane = "batasPane"), popupOptions = popupOptions(maxWidth = 650),
    group = "Batas Kecamatan")
  p <- addLabelOnlyMarkers(p, data = dat$titik, lng = ~lon, lat = ~lat,
    label = ~WADMKC, group = "Nama Kecamatan",
    options = markerOptions(pane = "namaPane", interactive = FALSE),
    labelOptions = labelOptions(noHide = TRUE, direction = "center", textOnly = TRUE,
      style = list("color" = "#172033", "font-size" = "10px", "font-weight" = "bold",
        "text-shadow" = "-1px -1px 2px white, 1px 1px 2px white", "pointer-events" = "none")))
  if (!batas_on) p <- hideGroup(p, "Batas Kecamatan")
  if (!nama_on) p <- hideGroup(p, "Nama Kecamatan")
  bb <- dat$bb
  p |> addScaleBar(position = "bottomleft") |>
    fitBounds(as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
              as.numeric(bb["xmax"]), as.numeric(bb["ymax"]))
}

siapkan_statistik <- function(statistik, indeks) {
  d <- data.frame(Kecamatan = statistik$Kecamatan,
    Mean = statistik[[paste0(indeks, "_Mean")]],
    Minimum = statistik[[paste0(indeks, "_Minimum")]],
    Maximum = statistik[[paste0(indeks, "_Maximum")]],
    Median = statistik[[paste0(indeks, "_Median")]],
    Std_Dev = statistik[[paste0(indeks, "_Std_Dev")]], stringsAsFactors = FALSE)
  d$Peringkat <- rank(-d$Mean, ties.method = "min", na.last = "keep")
  d$Status <- ifelse(is.finite(d$Mean), "Mean tersedia", "Belum ada mean")
  d[, c("Peringkat", "Kecamatan", "Mean", "Minimum", "Maximum", "Median", "Std_Dev", "Status")]
}

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "WebGIS Banyuwangi", titleWidth = 260),
  dashboardSidebar(width = 260,
    sidebarMenu(id = "halaman",
      menuItem("Peta interaktif", tabName = "peta_tab", icon = icon("map"), selected = TRUE),
      menuItem("Statistik zonal", tabName = "statistik_tab", icon = icon("chart-bar")),
      menuItem("Data proyek", tabName = "data_tab", icon = icon("folder-open"))),
    div(class = "info-pembuat",
      strong("Indeks Spektral Sentinel-2"), p("Kabupaten Banyuwangi"),
      textOutput("jumlah_sidebar"), br(), strong("Dibuat oleh"),
      p("Renzo Buala Harefa", br(), "Azila Faradina Ramadhani"),
      p("Teknik Geomatika ITS"))),
  dashboardBody(
    tags$head(tags$style(HTML("
      .skin-blue .main-header .logo,.skin-blue .main-header .navbar{background:#213b63}
      .skin-blue .main-sidebar{background:#19243e}
      .skin-blue .sidebar-menu>li.active>a{background:#30466d;border-left-color:#6eabcf}
      .content-wrapper{background:#eef2f8}.box{border-radius:12px;border-top:0;box-shadow:0 4px 15px #23304a0c}
      .box-header{padding:16px 18px;border-bottom:1px solid #eef1f6}.box-body{padding:18px}
      .small-box{border-radius:12px}.small-box h3{font-size:30px}
      .info-pembuat{margin:24px 15px;background:#24324e;padding:16px;border-radius:9px;color:#d2dbe8;font-size:12px;line-height:1.6}
      .info-pembuat p{margin:6px 0}.info-pembuat strong{color:white}
      .judul-halaman{font-size:23px;font-weight:700;margin:0 0 6px}.keterangan{color:#64748b;font-size:12px;line-height:1.6}
      .status-proyek{margin-bottom:15px}.leaflet-container{background:#e7ebf0}
      .selectize-input,.form-control{border-radius:6px}.btn{border-radius:6px}
      #peta{height:calc(100vh - 175px)!important;min-height:520px}
      .shiny-output-error-validation{color:#6b7280;padding:14px}
      @media(max-width:767px){#peta{height:65vh!important;min-height:400px}}
    "))),
    tabItems(
      tabItem(tabName = "peta_tab",
        div(class = "judul-halaman", "Peta Indeks Spektral Kabupaten Banyuwangi"),
        p(class = "keterangan", "Pilih layer raster, ubah basemap, dan klik kecamatan untuk membuka statistik."),
        fluidRow(
          box(title = "Pengaturan peta", width = 3, status = "primary",
            selectInput("basemap", "Basemap", c("OpenStreetMap", "Citra Satelit", "Peta Terang", "Tanpa Basemap")),
            selectInput("layer_raster", "Layer hasil pengolahan", pilihan_layer, selected = "Tutupan Lahan"),
            checkboxInput("raster_on", "Tampilkan layer raster", TRUE),
            sliderInput("opacity", "Transparansi tampilan (opacity)", min = 0, max = 1, value = 0.8, step = 0.05),
            checkboxInput("batas_on", "Batas kecamatan", TRUE),
            checkboxInput("nama_on", "Nama kecamatan", TRUE),
            actionButton("zoom_semua", "Lihat seluruh wilayah", icon = icon("expand")),
            hr(), textOutput("status_layer"),
            p(class = "keterangan", "Nilai pada popup berasal dari CSV. Raster diperkecil khusus tampilan web; area NoData tetap transparan.")),
          box(title = "Peta interaktif", width = 9, leafletOutput("peta", height = "720px")))
      ),
      tabItem(tabName = "statistik_tab",
        div(class = "judul-halaman", "Statistik Zonal per Kecamatan"),
        p(class = "keterangan", "Daftar kecamatan mengikuti CSV. Peringkat dihitung dari nilai mean asli, bukan kode kelas."),
        fluidRow(valueBoxOutput("kpi_mean", width = 3), valueBoxOutput("kpi_max", width = 3),
                 valueBoxOutput("kpi_min", width = 3), valueBoxOutput("kpi_jumlah", width = 3)),
        fluidRow(
          box(title = "Pilihan tampilan", width = 3,
            selectInput("indeks", "Indeks spektral", choices = setNames(indeks_nama, unname(judul_indeks))),
            selectInput("status_data", "Ketersediaan data", c("Semua kecamatan dalam CSV" = "all",
              "Memiliki mean" = "valid", "Belum memiliki mean" = "missing")),
            uiOutput("filter_nilai"),
            selectInput("urutan", "Urutan grafik", c("Tertinggi ke terendah" = "desc", "Terendah ke tertinggi" = "asc")),
            textInput("cari", "Cari kecamatan", placeholder = "Nama kecamatan"),
            actionButton("reset_filter", "Atur ulang filter"), br(), br(),
            actionButton("lihat_indeks", "Tampilkan indeks di peta", icon = icon("map")),
            hr(), p(class = "keterangan", "Peringkat mengikuti seluruh kecamatan dengan mean valid sebelum filter. Mean yang sama mendapat peringkat yang sama. Kartu rata-rata menggunakan rata-rata sederhana mean kecamatan yang tampil, tanpa pembobotan luas.")),
          box(title = "Peringkat rata-rata tiap kecamatan", width = 9,
            uiOutput("wadah_grafik"), textOutput("catatan_grafik"))),
        fluidRow(box(title = "Tabel rinci zonal statistik", width = 12,
          downloadButton("unduh_tampilan", "Unduh CSV tampilan"),
          downloadButton("unduh_semua", "Unduh CSV seluruh indeks"), br(), br(),
          DT::DTOutput("tabel"), br(), textOutput("cakupan"),
          p(class = "keterangan", "Klik satu baris tabel untuk menyorot kecamatannya pada peta. Mean tidak menunjukkan persentase luas tutupan lahan. NDCI mengikuti proxy awan pada formula proyek.")))
      ),
      tabItem(tabName = "data_tab",
        div(class = "judul-halaman", "Data proyek"),
        fluidRow(box(title = "Lokasi folder utama", width = 12,
          textInput("folder_proyek", "Folder yang berisi Preprocessing, Peta_Klasifikasi, dan Zonal_Statistic",
                     value = folder_awal, width = "100%"),
          actionButton("muat_data", "Muat / muat ulang data", icon = icon("folder-open")),
          hr(), verbatimTextOutput("status_proyek"),
          p("Gunakan alamat folder dengan garis miring /, misalnya C:/GEOMATICS ENGINEERING/SEM 5/PEMSPA/PAK NEO/TUBES UAS."),
          p("Aplikasi memakai file raster dan CSV hasil pengolahan yang sudah ada. Untuk pemakaian normal, OLAH_ULANG tetap FALSE."))),
        fluidRow(box(title = "File yang digunakan", width = 12, DT::DTOutput("daftar_file")))
      )
    )
  )
)

server <- function(input, output, session) {
  data_proyek <- reactiveVal(NULL)
  status_proyek <- reactiveVal("Menyiapkan data proyek…")
  status_layer <- reactiveVal("Menunggu peta dan data.")

  observeEvent(input$muat_data, {
    folder <- input$folder_proyek
    req(nzchar(trimws(folder)))
    tryCatch({
      dat <- withProgress(message = "Membaca CSV dan batas kecamatan", value = 0.3, {
        hasil <- baca_proyek(folder)
        incProgress(0.7)
        hasil
      })
      data_proyek(dat)
      status_proyek(paste0("Data berhasil dimuat.\nFolder: ", dat$folder,
        "\nKecamatan dalam CSV: ", nrow(dat$statistik), "\nBatas tersedia: ", nrow(dat$batas),
        if (length(dat$tanpa_batas)) paste0("\nTanpa batas peta: ", paste(dat$tanpa_batas, collapse = ", ")) else ""))
      showNotification("Data proyek berhasil dimuat.", type = "message", duration = 4)
    }, error = function(e) {
      status_proyek(paste("Gagal memuat data:", conditionMessage(e)))
      showNotification(conditionMessage(e), type = "error", duration = NULL)
      updateTabItems(session, "halaman", selected = "data_tab")
    })
  }, ignoreNULL = FALSE)

  output$status_proyek <- renderText(status_proyek())
  output$status_layer <- renderText(status_layer())
  output$jumlah_sidebar <- renderText({
    dat <- data_proyek()
    if (is.null(dat)) "Data belum dimuat" else paste(nrow(dat$statistik), "kecamatan dalam CSV")
  })

  output$peta <- renderLeaflet({
    dat <- data_proyek()
    validate(need(!is.null(dat), "Buka menu Data proyek untuk memuat folder data."))
    p <- buat_peta(dat, isolate(input$basemap), isolate(input$batas_on), isolate(input$nama_on))
    htmlwidgets::onRender(p, "function(el,x){Shiny.setInputValue('peta_siap',Date.now(),{priority:'event'});}")
  })
  outputOptions(output, "peta", suspendWhenHidden = FALSE)

  observeEvent(list(input$basemap, input$peta_siap), {
    req(data_proyek(), input$peta_siap)
    p <- leafletProxy("peta", session = session) |> clearTiles()
    pasang_basemap(p, input$basemap)
  })

  observeEvent(list(input$layer_raster, input$raster_on, input$opacity, input$peta_siap), {
    dat <- data_proyek()
    req(dat, input$peta_siap, input$layer_raster)
    p <- leafletProxy("peta", session = session) |>
      clearImages() |> removeControl("legenda_raster")
    if (!isTRUE(input$raster_on)) {
      status_layer("Layer raster dimatikan.")
      return()
    }
    tryCatch({
      layer <- withProgress(message = paste("Menyiapkan", input$layer_raster), value = 0.3, {
        z <- baca_layer(dat, input$layer_raster)
        incProgress(0.7)
        z
      })
      pasang_layer(p, layer, input$opacity)
      status_layer(paste("Layer aktif:", layer$nama,
        if (!is.null(layer$pesan)) paste0("\n", layer$pesan) else ""))
    }, error = function(e) {
      status_layer(paste("Layer belum tampil:", conditionMessage(e)))
      showNotification(conditionMessage(e), type = "error", duration = 12)
    })
  })

  observeEvent(list(input$batas_on, input$peta_siap), {
    req(data_proyek(), input$peta_siap)
    p <- leafletProxy("peta", session)
    if (isTRUE(input$batas_on)) showGroup(p, "Batas Kecamatan") else hideGroup(p, "Batas Kecamatan")
  })
  observeEvent(list(input$nama_on, input$peta_siap), {
    req(data_proyek(), input$peta_siap)
    p <- leafletProxy("peta", session)
    if (isTRUE(input$nama_on)) showGroup(p, "Nama Kecamatan") else hideGroup(p, "Nama Kecamatan")
  })
  observeEvent(input$zoom_semua, {
    dat <- data_proyek()
    req(dat, input$peta_siap)
    bb <- dat$bb
    leafletProxy("peta", session) |> clearGroup("Sorotan") |>
      fitBounds(as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
                as.numeric(bb["xmax"]), as.numeric(bb["ymax"]))
  })

  statistik_indeks <- reactive({
    dat <- data_proyek()
    req(dat, input$indeks)
    siapkan_statistik(dat$statistik, input$indeks)
  })
  output$filter_nilai <- renderUI({
    d <- statistik_indeks()
    x <- d$Mean[is.finite(d$Mean)]
    if (!length(x)) return(p("Indeks ini belum memiliki mean valid."))
    lo <- floor(min(x) * 1000) / 1000
    hi <- ceiling(max(x) * 1000) / 1000
    if (lo == hi) hi <- lo + 0.001
    sliderInput("rentang", "Saring nilai mean", min = lo, max = hi,
                value = c(lo, hi), step = 0.001, sep = "")
  })
  data_tampil <- reactive({
    d <- statistik_indeks()
    if (identical(input$status_data, "valid")) d <- d[is.finite(d$Mean), , drop = FALSE]
    if (identical(input$status_data, "missing")) d <- d[!is.finite(d$Mean), , drop = FALSE]
    if (length(input$rentang) == 2 && all(is.finite(input$rentang))) {
      d <- d[!is.finite(d$Mean) | (d$Mean >= input$rentang[1] & d$Mean <= input$rentang[2]), , drop = FALSE]
    }
    if (!is.null(input$cari) && nzchar(trimws(input$cari))) {
      d <- d[grepl(toupper(trimws(input$cari)), d$Kecamatan, fixed = TRUE), , drop = FALSE]
    }
    d <- d[order(d$Peringkat, d$Kecamatan, na.last = TRUE), , drop = FALSE]
    rownames(d) <- NULL
    d
  })
  data_valid <- reactive({
    d <- data_tampil()
    d[is.finite(d$Mean), , drop = FALSE]
  })
  observeEvent(input$reset_filter, {
    updateSelectInput(session, "status_data", selected = "all")
    updateSelectInput(session, "urutan", selected = "desc")
    updateTextInput(session, "cari", value = "")
    x <- statistik_indeks()$Mean
    x <- x[is.finite(x)]
    if (length(x)) updateSliderInput(session, "rentang",
      value = c(floor(min(x) * 1000) / 1000, ceiling(max(x) * 1000) / 1000))
  })

  output$kpi_mean <- renderValueBox({
    d <- data_valid()
    valueBox(if (nrow(d)) format_angka(mean(d$Mean)) else "—",
      paste("Rata-rata", input$indeks), icon = icon("chart-line"), color = "aqua")
  })
  output$kpi_max <- renderValueBox({
    d <- data_valid()
    row <- if (nrow(d)) d[which.max(d$Mean), , drop = FALSE] else NULL
    valueBox(if (!is.null(row)) format_angka(row$Mean) else "—",
      if (!is.null(row)) paste("Mean tertinggi ·", row$Kecamatan) else "Mean tertinggi · Tidak ada data",
      icon = icon("arrow-up"), color = "green")
  })
  output$kpi_min <- renderValueBox({
    d <- data_valid()
    row <- if (nrow(d)) d[which.min(d$Mean), , drop = FALSE] else NULL
    valueBox(if (!is.null(row)) format_angka(row$Mean) else "—",
      if (!is.null(row)) paste("Mean terendah ·", row$Kecamatan) else "Mean terendah · Tidak ada data",
      icon = icon("arrow-down"), color = "yellow")
  })
  output$kpi_jumlah <- renderValueBox({
    dat <- data_proyek()
    req(dat)
    d <- statistik_indeks()
    valueBox(nrow(dat$statistik), paste("Kecamatan dalam CSV ·", sum(is.finite(d$Mean)), "memiliki mean"),
      icon = icon("map"), color = "purple")
  })
  output$wadah_grafik <- renderUI({
    d <- data_valid()
    plotly::plotlyOutput("grafik", height = paste0(max(380, 30 * nrow(d) + 85), "px"))
  })
  output$grafik <- plotly::renderPlotly({
    d <- data_valid()
    validate(need(nrow(d) > 0, "Tidak ada mean valid untuk pilihan ini."))
    d <- d[order(d$Mean, decreasing = identical(input$urutan, "desc")), , drop = FALSE]
    hover <- paste0(d$Kecamatan, "<br>Mean: ", format_angka(d$Mean), "<br>Peringkat: ", d$Peringkat)
    plotly::plot_ly(x = d$Mean, y = d$Kecamatan, type = "bar", orientation = "h",
      marker = list(color = unname(warna_grafik[input$indeks])),
      text = format_angka(d$Mean), textposition = "auto",
      hovertext = hover, hoverinfo = "text") |>
      plotly::layout(title = list(text = unname(judul_indeks[input$indeks]), font = list(size = 15)),
        xaxis = list(title = "Nilai mean", zeroline = TRUE),
        yaxis = list(title = "", categoryorder = "array", categoryarray = rev(d$Kecamatan)),
        margin = list(l = 120, r = 35, t = 45, b = 45), showlegend = FALSE) |>
      plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d"))
  })
  output$catatan_grafik <- renderText({
    paste(nrow(data_valid()), "kecamatan ditampilkan. Angka adalah mean indeks, bukan persentase luas.")
  })
  output$tabel <- DT::renderDT({
    d <- data_tampil()
    label <- c("Peringkat", "Kecamatan", "Rata-rata", "Minimum", "Maksimum", "Median", "Simpangan baku", "Status")
    tb <- DT::datatable(d, rownames = FALSE, colnames = label,
      selection = "single", filter = "top",
      options = list(pageLength = 25, lengthMenu = c(10, 25, 50), scrollX = TRUE,
        order = list(list(0, "asc")), language = list(search = "Cari tabel:",
        zeroRecords = "Data tidak ditemukan", paginate = list(previous = "Sebelumnya", "next" = "Berikutnya"))))
    DT::formatRound(tb, columns = c("Mean", "Minimum", "Maximum", "Median", "Std_Dev"), digits = 3)
  }, server = TRUE)
  output$cakupan <- renderText({
    dat <- data_proyek()
    req(dat)
    paste0("CSV: ", nrow(dat$statistik), " kecamatan. Batas peta: ", nrow(dat$batas),
      ". Tabel setelah filter: ", nrow(data_tampil()), ".",
      if (length(dat$tanpa_batas)) paste0(" Belum memiliki batas: ", paste(dat$tanpa_batas, collapse = ", "), ".") else "")
  })
  observeEvent(input$lihat_indeks, {
    updateSelectInput(session, "layer_raster", selected = input$indeks)
    updateCheckboxInput(session, "raster_on", value = TRUE)
    updateTabItems(session, "halaman", selected = "peta_tab")
  })
  observeEvent(input$tabel_rows_selected, {
    dat <- data_proyek()
    req(dat, input$peta_siap, length(input$tabel_rows_selected) == 1)
    d <- data_tampil()
    i <- input$tabel_rows_selected[1]
    req(i <= nrow(d))
    nama <- d$Kecamatan[i]
    fitur <- dat$batas[dat$batas$WADMKC == nama, ]
    if (!nrow(fitur)) {
      showNotification(paste("Batas belum tersedia untuk", nama), type = "warning")
      return()
    }
    updateTabItems(session, "halaman", selected = "peta_tab")
    bb <- sf::st_bbox(fitur)
    leafletProxy("peta", session) |> clearGroup("Sorotan") |>
      addPolygons(data = fitur, color = "#FFB300", weight = 4, fill = FALSE,
        options = pathOptions(pane = "batasPane"), group = "Sorotan") |>
      fitBounds(as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
                as.numeric(bb["xmax"]), as.numeric(bb["ymax"]))
  })
  output$unduh_tampilan <- downloadHandler(
    filename = function() paste0("Zonal_", input$indeks, "_Banyuwangi.csv"),
    content = function(file) write.csv(data_tampil(), file, row.names = FALSE, na = ""))
  output$unduh_semua <- downloadHandler(
    filename = function() "Zonal_Statistics_Banyuwangi.csv",
    content = function(file) {
      req(data_proyek())
      write.csv(data_proyek()$statistik, file, row.names = FALSE, na = "")
    })
  output$daftar_file <- DT::renderDT({
    dat <- data_proyek()
    req(dat)
    d <- data.frame(Layer = names(dat$paths), File = unname(dat$paths),
      Tersedia = ifelse(file.exists(dat$paths), "Ada", "Tidak ada"))
    DT::datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })
}

shinyApp(ui = ui, server = server)
