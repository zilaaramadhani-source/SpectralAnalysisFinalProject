# =============================================================================
# SPECTRAL ANALYSIS BANYUWANGI — SHINY + LEAFLET
# Jalankan dari root proyek: shiny::runApp()
#
# SUMBER DATA:
#   Raw_Data/                 : data mentah Sentinel-2 + shapefile asli
#   Preprocessing/            : raster NDVI, NDBI, NDWI, NDCI hasil kode awal
#   Peta_Klasifikasi/         : raster kelas, komposit, batas kecamatan
#   Zonal_Statistic/          : CSV statistik zonal hasil kode awal
#
# 
options(shiny.maxRequestSize = 100 * 1024^2)
Sys.unsetenv(c("PROJ_LIB", "PROJ_DATA", "GDAL_DATA"))

# ------------------------------- 1. LIBRARY ----------------------------------
packages <- c(
  "shiny", "shinydashboard", "leaflet", "sf", "terra",
  "dplyr", "DT", "plotly", "htmltools"
)
for (p in packages) {
  if (!requireNamespace(p, quietly = TRUE)) {
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
invisible(lapply(packages, library, character.only = TRUE))

# ----------------------------- 2. KONFIGURASI --------------------------------
OLAH_ULANG <- FALSE  # Pengolahan data tetap mengikuti script Banyuwangi asli.
MAKS_SEL_WEB <- 500000L

# App harus disimpan di folder utama proyek Banyuwangi.
base_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
raw_dir   <- file.path(base_dir, "Raw_Data")
pre_dir   <- file.path(base_dir, "Preprocessing")
class_dir <- file.path(base_dir, "Peta_Klasifikasi")
stats_dir <- file.path(base_dir, "Zonal_Statistic")

# Jika struktur folder berbeda, ubah path di atas saja.
file_batas <- file.path(class_dir, "Batas_Kecamatan_Banyuwangi.gpkg")
file_stat  <- file.path(stats_dir, "Zonal_Statistics_Banyuwangi_New.csv")
file_comp  <- file.path(class_dir, "Composite_Banyuwangi_Final.tif")

indeks <- c("NDVI", "NDBI", "NDWI", "NDCI")
sufiks <- c("Mean", "Minimum", "Maximum", "Median", "Std_Dev")
kolom_stat <- unlist(lapply(indeks, function(x) paste(x, sufiks, sep = "_")))

meta_indeks <- list(
  NDVI = list(label = "NDVI · Vegetasi", accent = "#429465",
              info = "Menggambarkan kehijauan dan kondisi vegetasi."),
  NDBI = list(label = "NDBI · Lahan Terbangun", accent = "#d78437",
              info = "Menggambarkan kecenderungan kawasan terbangun."),
  NDWI = list(label = "NDWI · Perairan", accent = "#4289bc",
              info = "Menggambarkan karakteristik kenampakan air."),
  NDCI = list(label = "NDCI · Proxy Awan", accent = "#8971b1",
              info = "Mengikuti formula NDCI proxy pada kode sumber Banyuwangi.")
)

warna_indeks <- list(
  NDVI = c("#D73027", "#FFFFBF", "#1A9850"),
  NDBI = c("#FFFFCC", "#FD8D3C", "#800026"),
  NDWI = c("#A6611A", "#F5F5F5", "#0571B0"),
  NDCI = c("#542788", "#F7F7F7", "#E08214")
)
warna_class <- list(
  NDVI = c("#D73027", "#FEE08B", "#A6D96A", "#1A9850"),
  NDBI = c("#FFFFCC", "#A1DAB4", "#41B6C4", "#225EA8"),
  NDWI = c("#FEE8C8", "#FDBB84", "#67A9CF", "#2166AC"),
  NDCI = c("#FFFFD4", "#FED98E", "#FE9929", "#CC4C02")
)
label_class <- list(
  NDVI = c("1: [-1, 0.2)", "2: [0.2, 0.4)", "3: [0.4, 0.6)", "4: [0.6, 1.01)"),
  NDBI = c("1: [-1, 0)", "2: [0, 0.1)", "3: [0.1, 0.2)", "4: [0.2, 0.3)"),
  NDWI = c("1: [-1, -0.3)", "2: [-0.3, 0)", "3: [0, 0.2)", "4: [0.2, 1.01)"),
  NDCI = c("1: [-1, 0)", "2: [0, 0.1)", "3: [0.1, 0.5)", "4: [0.5, 1.01)")
)
warna_comp <- c("#269447", "#D94B45", "#2879D0", "#A6A6A6")

harus_ada <- function(path) {
  if (!file.exists(path)) {
    stop(
      "File belum ditemukan: ", path,
      "\nPastikan app.R berada di folder utama proyek Banyuwangi dan ",
      "jalankan kode pengolahan Banyuwangi awal agar output tersedia."
    )
  }
  path
}

baca_raster <- function(path) {
  r <- terra::rast(harus_ada(path))
  if (terra::nlyr(r) != 1 || !nzchar(terra::crs(r))) {
    stop("Raster harus satu band dan memiliki CRS valid: ", path)
  }
  r
}

# Perkecil hanya untuk tampilan web. File raster analisis asli tidak diubah.
ringankan <- function(r, kelas = FALSE) {
  f <- max(1L, as.integer(ceiling(sqrt(terra::ncell(r) / MAKS_SEL_WEB))))
  if (f > 1L) {
    terra::aggregate(
      r, fact = f,
      fun = if (kelas) "modal" else "mean",
      na.rm = TRUE
    )
  } else {
    r
  }
}

normalisasi_nama <- function(x) toupper(trimws(as.character(x)))
fmt3 <- function(x) ifelse(is.finite(x), sprintf("%.3f", x), "Tidak tersedia")

# ---------------------------- 3. MEMUAT DATA ---------------------------------
batas <- sf::st_read(harus_ada(file_batas), quiet = TRUE)
statistik <- read.csv(
  harus_ada(file_stat),
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("NA", "")
)

if (!"WADMKC" %in% names(batas)) stop("Kolom WADMKC tidak ditemukan pada GeoPackage.")
if (!all(c("Kecamatan", kolom_stat) %in% names(statistik))) {
  stop("Kolom CSV tidak sesuai dengan output kode Banyuwangi awal.")
}
if (anyDuplicated(normalisasi_nama(statistik$Kecamatan))) {
  stop("Nama kecamatan pada CSV statistik duplikat.")
}
if (anyDuplicated(normalisasi_nama(batas$WADMKC))) {
  stop("Batas harus berisi satu fitur untuk setiap kecamatan.")
}

batas$WADMKC <- normalisasi_nama(batas$WADMKC)
statistik$Kecamatan <- normalisasi_nama(statistik$Kecamatan)
batas <- batas |>
  sf::st_make_valid() |>
  dplyr::left_join(statistik, by = c("WADMKC" = "Kecamatan")) |>
  sf::st_transform(4326)

# Raster sumber persis dari nama output kode Banyuwangi awal.
raster_indeks <- setNames(
  lapply(indeks, function(k) baca_raster(
    file.path(pre_dir, paste0(k, "_Banyuwangi_New.tif"))
  )),
  indeks
)
raster_kelas <- setNames(
  lapply(indeks, function(k) baca_raster(
    file.path(class_dir, paste0(k, "_Class_New.tif"))
  )),
  indeks
)
raster_comp <- baca_raster(file_comp)

# Validasi kode kelas; tidak mengubah nilai raster.
for (k in indeks) {
  freq <- terra::freq(raster_kelas[[k]], digits = 8)
  if (is.null(freq) || !nrow(freq) || !all(freq$value %in% 1:4)) {
    warning("Raster kelas ", k, " memiliki kode di luar 1–4 atau kosong.")
  }
}

# Statistik untuk tampilan. Semua angka berasal dari CSV hasil exact_extract.
zonal <- as.data.frame(statistik)
zonal$Kecamatan <- normalisasi_nama(zonal$Kecamatan)
zonal$Wilayah <- "Kabupaten Banyuwangi"

# Siapkan popup berdasarkan tabel statistik asli.
angka_popup <- function(x) ifelse(is.na(x), "Tidak tersedia", sprintf("%.3f", x))
batas$popup <- vapply(seq_len(nrow(batas)), function(i) {
  rows <- vapply(indeks, function(k) {
    vals <- vapply(
      paste(k, sufiks, sep = "_"),
      function(col) angka_popup(batas[[col]][i]),
      character(1)
    )
    paste0(
      "<tr><td>", k, "</td>",
      paste0("<td>", vals, "</td>", collapse = ""),
      "</tr>"
    )
  }, character(1))
  paste0(
    "<b>Kecamatan ", htmltools::htmlEscape(batas$WADMKC[i]), "</b><br><br>",
    "<table border='1' cellpadding='4' style='border-collapse:collapse;font-size:11px'>",
    "<tr><th>Indeks</th><th>Mean</th><th>Min</th><th>Max</th><th>Median</th><th>SD</th></tr>",
    paste(rows, collapse = ""), "</table>"
  )
}, character(1))

# Raster tampilan disiapkan sekali saat app mulai, bukan setiap sesi pengguna.
raster_web <- lapply(raster_indeks, ringankan)
kelas_web  <- lapply(raster_kelas, ringankan, kelas = TRUE)
komposit_web <- ringankan(raster_comp, kelas = TRUE)

# ---------------------------- 4. TAMPILAN UI ---------------------------------
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(
    titleWidth = 390,
    title = tags$span(
      class = "brand",
      tags$span(class = "brand-mark", icon("globe-asia")),
      "WebGIS Indeks Spektral Kabupaten Banyuwangi"
    )
  ),
  dashboardSidebar(
    width = 230,
    sidebarMenu(
      id = "menu",
      menuItem("Peta Interaktif", tabName = "peta", icon = icon("map")),
      menuItem("Statistik Zonal", tabName = "statistik", icon = icon("chart-bar"))
    ),
    tags$div(
      class = "sidebar-note",
      tags$div(class = "sidebar-note-title", "Indeks Spektral Sentinel-2"),
      tags$div("Kabupaten Banyuwangi"),
      tags$div(class = "sidebar-note-small", "Tile T49LHL dan T49MHM"),
      tags$div(class = "sidebar-note-creator",
               tags$b("Sumber data"),
               tags$div("Pengolahan Sentinel-2"),
               tags$div("Statistik zonal per kecamatan"))
    )
  ),
  dashboardBody(
    tags$head(
      tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"
      ),
      tags$style(HTML("
        :root{--ink:#17233d;--muted:#6b7686;--line:#e5eaf4}
        body,h1,h2,h3,h4,.box-title,.small-box,table{font-family:Inter,'Segoe UI',sans-serif}
        .main-header{background:linear-gradient(105deg,#1b2946,#36588f)!important}
        .main-header .logo,.main-header .navbar{background:transparent!important}
        .main-header .logo{font-weight:700}
        .brand{display:flex;align-items:center;gap:9px;font-size:13px;white-space:nowrap}
        .brand-mark{display:inline-flex;width:25px;height:25px;border-radius:8px;background:#ffffff25;align-items:center;justify-content:center}
        .main-sidebar{background:#19243e!important}
        .sidebar-menu>li>a{font-size:13px;font-weight:600}
        .sidebar-menu>li.active>a{background:#30466d!important;border-left:3px solid #4fc3f7}
        .sidebar-note{margin:18px 12px;padding:14px 13px;background:#ffffff0d;border-radius:10px;color:#c4cede;font-size:11px;line-height:1.7}
        .sidebar-note-title{font-weight:700;color:white;font-size:12px}
        .sidebar-note-small{color:#91a3c2}
        .sidebar-note-creator{border-top:1px dashed #ffffff30;margin-top:10px;padding-top:9px;color:#91a3c2}
        .sidebar-note-creator b{color:#fff}
        .content-wrapper{background:#eef2f8!important}
        .content{padding:18px}
        .page-head{display:flex;justify-content:space-between;align-items:center;gap:12px;flex-wrap:wrap;margin:2px 0 16px}
        .page-head h2{margin:0;font-size:22px;font-weight:700;color:var(--ink)}
        .page-head p{margin:5px 0 0;color:var(--muted);font-size:13px}
        .chip-row{display:flex;gap:7px;flex-wrap:wrap}
        .chip{background:#fff;border:1px solid var(--line);border-radius:30px;padding:6px 11px;font-size:12px;font-weight:600;color:#33405a}
        .chip-dot{display:inline-block;width:9px;height:9px;border-radius:50%;margin-right:6px}
        .box{border:1px solid var(--line)!important;border-radius:14px!important;box-shadow:0 5px 18px #17233d0c!important;border-top:0!important}
        .box-header{border-bottom:1px solid var(--line)!important}
        .box-title{font-weight:700;color:var(--ink)}
        .small-box{border-radius:13px!important;box-shadow:0 5px 16px #17233d18}
        .small-box h3{font-size:28px!important}
        .map-card{background:white;border-radius:15px;padding:7px;box-shadow:0 6px 22px #17233d12}
        .map-card .leaflet-container{height:calc(100vh - 190px)!important;min-height:520px;border-radius:11px}
        .leaflet-control-layers{border:0!important;border-radius:11px!important;box-shadow:0 5px 18px #17233d25!important;padding:9px 11px!important}
        .leaflet-control.legend{border:0!important;border-radius:10px!important;box-shadow:0 5px 18px #17233d25!important}
        .help-mini{color:var(--muted);font-size:11.5px;line-height:1.6}
        .app-footer{text-align:center;color:#718096;font-size:11px;padding:15px;border-top:1px solid var(--line)}
        @media(max-width:767px){.content{padding:10px}.map-card .leaflet-container{height:65vh!important;min-height:430px}}
      "))
    ),
    tabItems(
      tabItem(
        tabName = "peta",
        tags$div(
          class = "page-head",
          tags$div(
            tags$h2("Peta Indeks Spektral"),
            tags$p("Citra Sentinel-2 · Kabupaten Banyuwangi")
          ),
          tags$div(
            class = "chip-row",
            lapply(indeks, function(k) {
              tags$span(
                class = "chip",
                tags$span(class = "chip-dot",
                          style = paste0("background:", meta_indeks[[k]]$accent)),
                k
              )
            })
          )
        ),
        tags$div(class = "map-card", leafletOutput("peta", height = "100%")),
        tags$div(class = "help-mini",
                 "Gunakan kontrol layer di kanan atas untuk mengganti basemap, ",
                 "menampilkan komposit, indeks spektral, kelas indeks, dan batas kecamatan.")
      ),
      tabItem(
        tabName = "statistik",
        tags$div(
          class = "page-head",
          tags$div(
            tags$h2("Statistik Zonal per Kecamatan"),
            tags$p("Pilih indeks, lihat peringkat nilai rata-rata, lalu telusuri statistik rinci.")
          )
        ),
        fluidRow(
          valueBoxOutput("kpi_rata", width = 3),
          valueBoxOutput("kpi_tinggi", width = 3),
          valueBoxOutput("kpi_rendah", width = 3),
          valueBoxOutput("kpi_jumlah", width = 3)
        ),
        fluidRow(
          box(
            title = "Pilihan tampilan", width = 3,
            selectInput(
              "pilih_indeks", "Indeks spektral",
              choices = setNames(indeks, vapply(meta_indeks, `[[`, "", "label")),
              selected = "NDVI"
            ),
            sliderInput(
              "rentang_nilai", "Rentang nilai mean",
              min = -1, max = 1, value = c(-1, 1), step = 0.01
            ),
            tags$div(class = "help-mini",
                     "Grafik dan tabel mengikuti indeks serta rentang nilai yang dipilih.")
          ),
          box(
            title = "Peringkat rata-rata tiap kecamatan", width = 9,
            plotlyOutput("grafik_zonal", height = "390px")
          )
        ),
        fluidRow(
          box(title = "Tabel statistik rinci", width = 12,
              DTOutput("tabel_zonal"))
        )
      )
    ),
    tags$footer(
      class = "app-footer",
      "Spectral Analysis Banyuwangi · Data dan hasil pengolahan mengikuti kode sumber proyek."
    )
  )
)

# ----------------------------- 5. SERVER --------------------------------------
server <- function(input, output, session) {

  output$peta <- renderLeaflet({
    p <- leaflet(options = leafletOptions(preferCanvas = TRUE, minZoom = 8, maxZoom = 19)) |>
      addTiles(group = "OpenStreetMap") |>
      addProviderTiles(providers$Esri.WorldImagery, group = "Citra Satelit") |>
      addProviderTiles(providers$CartoDB.Positron, group = "Peta Terang") |>
      addTiles(
        urlTemplate = "data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAAC0lEQVR4nGNgAAIAAAUAAXpeqz8AAAAASUVORK5CYII=",
        group = "Tanpa Basemap", attribution = ""
      )

    # Komposit Banyuwangi: urutan kode 1–4 tetap dari kode sumber.
    p <- p |>
      addRasterImage(
        komposit_web,
        colors = colorFactor(warna_comp, levels = 1:4, domain = 1:4,
                             na.color = "transparent"),
        method = "ngb", opacity = 0.82, group = "Tutupan Lahan",
        maxBytes = 16 * 1024^2
      ) |>
      addLegend(
        colors = warna_comp,
        labels = c("Vegetasi", "Bangunan", "Air", "Awan (proxy)"),
        title = "Tutupan Lahan", group = "Tutupan Lahan",
        position = "bottomright"
      )

    for (k in indeks) {
      pal <- colorNumeric(warna_indeks[[k]], domain = c(-1, 1),
                          na.color = "transparent")
      pal_k <- colorFactor(warna_class[[k]], levels = 1:4, domain = 1:4,
                           na.color = "transparent")
      p <- p |>
        addRasterImage(
          raster_web[[k]], colors = pal, method = "bilinear",
          opacity = 0.82, group = k, maxBytes = 16 * 1024^2
        ) |>
        addLegend(
          pal = pal, values = c(-1, 1), title = k,
          position = "bottomright", group = k
        ) |>
        addRasterImage(
          kelas_web[[k]], colors = pal_k, method = "ngb",
          opacity = 0.82, group = paste(k, "Class"),
          maxBytes = 16 * 1024^2
        ) |>
        addLegend(
          colors = warna_class[[k]], labels = label_class[[k]],
          title = paste(k, "Class"), position = "bottomright",
          group = paste(k, "Class")
        )
    }

    p <- p |>
      addMapPane("batasPane", zIndex = 450) |>
      addMapPane("namaPane", zIndex = 650) |>
      addPolygons(
        data = batas, color = "#222222", weight = 1, fill = FALSE,
        label = ~WADMKC, popup = ~popup,
        popupOptions = popupOptions(maxWidth = 650),
        options = pathOptions(pane = "batasPane"),
        group = "Batas Kecamatan"
      )

    titik <- batas |>
      sf::st_transform(32749) |>
      sf::st_point_on_surface() |>
      sf::st_transform(4326)
    xy <- sf::st_coordinates(titik)
    titik$lon <- xy[, 1]
    titik$lat <- xy[, 2]

    p <- p |>
      addLabelOnlyMarkers(
        data = titik, lng = ~lon, lat = ~lat, label = ~WADMKC,
        group = "Nama Kecamatan",
        options = markerOptions(pane = "namaPane", interactive = FALSE),
        labelOptions = labelOptions(
          noHide = TRUE, direction = "center", textOnly = TRUE,
          style = list(
            "color" = "#111111", "font-size" = "10px",
            "font-weight" = "bold",
            "text-shadow" = "-1px -1px 2px white, 1px 1px 2px white",
            "pointer-events" = "none"
          )
        )
      ) |>
      addLayersControl(
        baseGroups = c("OpenStreetMap", "Citra Satelit", "Peta Terang", "Tanpa Basemap"),
        overlayGroups = c(
          "Tutupan Lahan", "Nama Kecamatan", "Batas Kecamatan",
          indeks, paste(indeks, "Class")
        ),
        options = layersControlOptions(collapsed = FALSE)
      ) |>
      hideGroup(c(
        "Citra Satelit", "Peta Terang", "Tanpa Basemap",
        indeks, paste(indeks, "Class")
      )) |>
      addScaleBar(position = "bottomleft")

    bb <- sf::st_bbox(batas)
    p |> fitBounds(
      as.numeric(bb["xmin"]), as.numeric(bb["ymin"]),
      as.numeric(bb["xmax"]), as.numeric(bb["ymax"])
    )
  })

  data_zonal <- reactive({
    req(input$pilih_indeks, input$rentang_nilai)
    k <- input$pilih_indeks
    col <- paste0(k, "_Mean")
    d <- zonal
    v <- d[[col]]
    d[is.finite(v) & v >= input$rentang_nilai[1] &
        v <= input$rentang_nilai[2], , drop = FALSE]
  })

  observeEvent(input$pilih_indeks, {
    k <- input$pilih_indeks
    v <- zonal[[paste0(k, "_Mean")]]
    v <- v[is.finite(v)]
    if (length(v)) {
      lo <- floor(min(v) * 100) / 100
      hi <- ceiling(max(v) * 100) / 100
      if (lo == hi) hi <- lo + 0.01
      updateSliderInput(session, "rentang_nilai",
                        min = lo, max = hi, value = c(lo, hi), step = 0.01)
    }
  }, ignoreInit = TRUE)

  output$kpi_rata <- renderValueBox({
    d <- data_zonal(); k <- input$pilih_indeks
    v <- d[[paste0(k, "_Mean")]]
    v <- v[is.finite(v)]
    valueBox(if (length(v)) sprintf("%.3f", mean(v)) else "—",
             paste("Rata-rata", k), icon = icon("chart-line"), color = "blue")
  })

  output$kpi_tinggi <- renderValueBox({
    d <- data_zonal(); k <- input$pilih_indeks
    col <- paste0(k, "_Mean")
    d <- d[is.finite(d[[col]]), , drop = FALSE]
    if (!nrow(d)) return(valueBox("—", "Nilai tertinggi", icon = icon("arrow-up"), color = "green"))
    i <- which.max(d[[col]])
    valueBox(sprintf("%.3f", d[[col]][i]), paste("Tertinggi ·", d$Kecamatan[i]),
             icon = icon("arrow-up"), color = "green")
  })

  output$kpi_rendah <- renderValueBox({
    d <- data_zonal(); k <- input$pilih_indeks
    col <- paste0(k, "_Mean")
    d <- d[is.finite(d[[col]]), , drop = FALSE]
    if (!nrow(d)) return(valueBox("—", "Nilai terendah", icon = icon("arrow-down"), color = "orange"))
    i <- which.min(d[[col]])
    valueBox(sprintf("%.3f", d[[col]][i]), paste("Terendah ·", d$Kecamatan[i]),
             icon = icon("arrow-down"), color = "orange")
  })

  output$kpi_jumlah <- renderValueBox({
    d <- data_zonal()
    valueBox(nrow(d), "Kecamatan terpilih", icon = icon("map"), color = "purple")
  })

  output$grafik_zonal <- renderPlotly({
    d <- data_zonal(); k <- input$pilih_indeks
    col <- paste0(k, "_Mean")
    d <- d[is.finite(d[[col]]), , drop = FALSE]
    if (!nrow(d)) {
      return(plotly_empty(type = "bar") |>
        layout(title = "Tidak ada data pada rentang nilai ini"))
    }
    d <- d[order(d[[col]]), , drop = FALSE]
    d$nilai <- d[[col]]
    d$Kecamatan <- factor(d$Kecamatan, levels = d$Kecamatan)
    plot_ly(
      d, x = ~nilai, y = ~Kecamatan, type = "bar", orientation = "h",
      marker = list(color = meta_indeks[[k]]$accent),
      text = sprintf("%.3f", d$nilai), textposition = "outside",
      hovertemplate = "<b>%{y}</b><br>Mean: %{x:.3f}<extra></extra>"
    ) |>
      layout(
        title = meta_indeks[[k]]$label,
        xaxis = list(title = "Nilai rata-rata", zeroline = TRUE),
        yaxis = list(title = "", categoryorder = "array",
                     categoryarray = levels(d$Kecamatan)),
        margin = list(l = 110, r = 35, t = 45, b = 45),
        plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff",
        font = list(family = "Inter, Segoe UI, sans-serif")
      ) |>
      config(displayModeBar = FALSE)
  })

  tabel_data <- reactive({
    d <- data_zonal(); k <- input$pilih_indeks
    cols <- paste0(k, "_", sufiks)
    out <- data.frame(
      Kecamatan = d$Kecamatan,
      `Rata-rata` = d[[cols[1]]],
      Minimum = d[[cols[2]]],
      Maksimum = d[[cols[3]]],
      Median = d[[cols[4]]],
      `Simpangan Baku` = d[[cols[5]]],
      check.names = FALSE
    )
    out
  })

  output$tabel_zonal <- renderDT({
    d <- tabel_data()
    datatable(
      d, rownames = FALSE, selection = "single",
      extensions = "Buttons",
      options = list(
        pageLength = 15, lengthMenu = c(10, 15, 25, 50),
        dom = "Bfrtip", scrollX = TRUE,
        buttons = list(
          list(extend = "csv", text = "Unduh CSV"),
          list(extend = "excel", text = "Unduh Excel")
        )
      )
    ) |>
      formatRound(
        columns = c("Rata-rata", "Minimum", "Maksimum", "Median", "Simpangan Baku"),
        digits = 3
      )
  })

  observeEvent(input$tabel_zonal_rows_selected, {
    i <- input$tabel_zonal_rows_selected
    if (length(i)) {
      d <- tabel_data()
      kec <- d$Kecamatan[i[1]]
      sel <- batas[batas$WADMKC == kec, , drop = FALSE]
      leafletProxy("peta") |>
        clearGroup("Sorotan") |>
        addPolygons(
          data = sel, group = "Sorotan",
          color = "#ffb703", weight = 4,
          fillColor = "#ffb703", fillOpacity = 0.18
        )
    }
  })
}

shinyApp(ui = ui, server = server)
