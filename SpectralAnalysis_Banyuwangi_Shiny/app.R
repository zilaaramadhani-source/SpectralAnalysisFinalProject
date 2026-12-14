
# ============================================================
# SPECTRAL ANALYSIS BANYUWANGI
# R SHINY + LEAFLET
# ============================================================

# 1. DIREKTORI PROJECT
project_dir <- "C:/GEOMATICS ENGINEERING/SEM 5/PEMSPA/PAK NEO/TUBES UAS/SpectralAnalysis_Banyuwangi_Shiny"

# Tetapkan working directory
setwd(project_dir)

# 2. LOAD HELPER
helper_file <- file.path(project_dir, "R", "app_helpers.R")

if (!file.exists(helper_file)) {
  stop("File R/app_helpers.R tidak ditemukan!")
}

source(helper_file, local = TRUE)

# 3. CEK PACKAGE
required_packages <- c(
  "shiny", "shinydashboard", "leaflet", "sf",
  "terra", "raster", "dplyr", "DT", "ggplot2",
  "scales", "viridisLite", "htmltools"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace,
          logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    "Package belum terpasang: ",
    paste(missing_packages, collapse = ", "),
    ". Install menggunakan install.packages()."
  )
}

# ============================================================
# 4. USER INTERFACE
# ============================================================

ui <- shinydashboard::dashboardPage(
  skin = "blue",
  
  shinydashboard::dashboardHeader(
    title = "Spectral Analysis Banyuwangi"
  ),
  
  shinydashboard::dashboardSidebar(
    
    shinydashboard::sidebarMenu(
      
      shinydashboard::menuItem(
        "Dashboard",
        tabName = "dashboard",
        icon = shiny::icon("dashboard")
      ),
      
      shinydashboard::menuItem(
        "Peta Interaktif",
        tabName = "map",
        icon = shiny::icon("map")
      ),
      
      shinydashboard::menuItem(
        "Statistik Kecamatan",
        tabName = "statistics",
        icon = shiny::icon("table")
      )
    ),
    
    shiny::hr(),
    
    shiny::selectInput(
      "index",
      "Indeks spektral",
      choices = c("NDVI", "NDBI", "NDWI", "NDCI"),
      selected = "NDVI"
    ),
    
    shiny::selectInput(
      "map_type",
      "Tampilan raster",
      choices = c(
        "Nilai indeks" = "index",
        "Klasifikasi" = "class",
        "Komposit" = "composite"
      ),
      selected = "index"
    ),
    
    shiny::selectInput(
      "basemap",
      "Basemap",
      choices = c(
        "OpenStreetMap",
        "Esri.WorldImagery",
        "CartoDB.Positron"
      ),
      selected = "OpenStreetMap"
    ),
    
    shiny::sliderInput(
      "opacity",
      "Transparansi raster",
      min = 0,
      max = 1,
      value = 0.8,
      step = 0.05
    ),
    
    shiny::helpText(
      "Pilih satu layer raster pada satu waktu agar warna tidak bertumpuk."
    )
  ),
  
  shinydashboard::dashboardBody(
    
    shinydashboard::tabItems(
      
      # --------------------------------------------------------
      # TAB 1: DASHBOARD
      # --------------------------------------------------------
      
      shinydashboard::tabItem(
        tabName = "dashboard",
        
        shiny::fluidRow(
          
          shinydashboard::valueBoxOutput(
            "n_kecamatan",
            width = 4
          ),
          
          shinydashboard::valueBoxOutput(
            "mean_index",
            width = 4
          ),
          
          shinydashboard::valueBoxOutput(
            "range_index",
            width = 4
          )
        ),
        
        shiny::fluidRow(
          
          shinydashboard::box(
            width = 12,
            title = "Ringkasan Proyek",
            status = "primary",
            solidHeader = TRUE,
            
            shiny::p(
              "WebGIS analisis indeks spektral Sentinel-2 Kabupaten Banyuwangi."
            ),
            
            shiny::p(
              "Analisis mencakup NDVI, NDBI, NDWI, serta NDCI proxy sesuai formula pada skrip sumber."
            )
          )
        )
      ),
      
      # --------------------------------------------------------
      # TAB 2: PETA INTERAKTIF
      # --------------------------------------------------------
      
      shinydashboard::tabItem(
        tabName = "map",
        
        shinydashboard::box(
          width = 12,
          title = "Peta Indeks Spektral Interaktif",
          status = "primary",
          solidHeader = TRUE,
          
          leaflet::leafletOutput(
            "map",
            height = "72vh"
          )
        )
      ),
      
      # --------------------------------------------------------
      # TAB 3: STATISTIK KECAMATAN
      # --------------------------------------------------------
      
      shinydashboard::tabItem(
        tabName = "statistics",
        
        shiny::fluidRow(
          
          shinydashboard::box(
            width = 12,
            title = "Rata-rata Indeks per Kecamatan",
            status = "primary",
            solidHeader = TRUE,
            
            shiny::plotOutput(
              "ranking_plot",
              height = "520px"
            )
          )
        ),
        
        shiny::fluidRow(
          
          shinydashboard::box(
            width = 12,
            title = "Tabel Statistik Zonal",
            status = "primary",
            solidHeader = TRUE,
            
            DT::DTOutput("stats_table")
          )
        )
      )
    )
  )
)

# ============================================================
# 5. SERVER
# ============================================================

server <- function(input, output, session) {
  
  # Load data project
  data <- load_project_data()
  
  # ----------------------------------------------------------
  # VALUE BOX: JUMLAH KECAMATAN
  # ----------------------------------------------------------
  
  output$n_kecamatan <- shinydashboard::renderValueBox({
    
    shinydashboard::valueBox(
      value = if (is.null(data$boundary)) {
        "—"
      } else {
        nrow(data$boundary)
      },
      
      subtitle = "Kecamatan pada data batas",
      icon = shiny::icon("map"),
      color = "aqua"
    )
  })
  
  # ----------------------------------------------------------
  # DATA NILAI INDEKS
  # ----------------------------------------------------------
  
  selected_values <- shiny::reactive({
    
    shiny::req(data$stats)
    
    col <- paste0(input$index, "_Mean")
    
    shiny::validate(
      shiny::need(
        col %in% names(data$stats),
        paste("Kolom", col, "tidak ditemukan di CSV statistik.")
      )
    )
    
    x <- data$stats[[col]]
    
    x <- x[is.finite(x)]
    
    x
  })
  
  # ----------------------------------------------------------
  # VALUE BOX: RATA-RATA INDEKS
  # ----------------------------------------------------------
  
  output$mean_index <- shinydashboard::renderValueBox({
    
    x <- selected_values()
    
    shinydashboard::valueBox(
      value = if (length(x) > 0) {
        sprintf("%.3f", mean(x))
      } else {
        "—"
      },
      
      subtitle = paste("Rata-rata", input$index),
      icon = shiny::icon("chart-line"),
      color = "green"
    )
  })
  
  # ----------------------------------------------------------
  # VALUE BOX: RENTANG INDEKS
  # ----------------------------------------------------------
  
  output$range_index <- shinydashboard::renderValueBox({
    
    x <- selected_values()
    
    shinydashboard::valueBox(
      value = if (length(x) > 0) {
        paste(
          sprintf("%.3f", min(x)),
          "s.d.",
          sprintf("%.3f", max(x))
        )
      } else {
        "—"
      },
      
      subtitle = "Rentang mean antarkecamatan",
      icon = shiny::icon("signal"),
      color = "purple"
    )
  })
  
  # ----------------------------------------------------------
  # PETA LEAFLET
  # ----------------------------------------------------------
  
  output$map <- leaflet::renderLeaflet({
    
    shiny::req(data$boundary)
    
    # Pilihan basemap
    base <- switch(
      input$basemap,
      
      "Esri.WorldImagery" =
        leaflet::providers$Esri.WorldImagery,
      
      "CartoDB.Positron" =
        leaflet::providers$CartoDB.Positron,
      
      leaflet::providers$OpenStreetMap
    )
    
    # Peta dasar dan batas kecamatan
    m <- leaflet::leaflet(
      options = leaflet::leafletOptions(
        preferCanvas = TRUE
      )
    ) |>
      
      leaflet::addProviderTiles(base) |>
      
      leaflet::addScaleBar(
        position = "bottomleft"
      ) |>
      
      leaflet::addPolygons(
        data = data$boundary,
        color = "#222222",
        weight = 1,
        fill = FALSE,
        label = ~WADMKC,
        
        popup = ~paste0(
          "<b>Kecamatan ",
          htmltools::htmlEscape(WADMKC),
          "</b>"
        )
      )
    
    # Tentukan lokasi raster
    raster_path <- get_selected_raster(
      input$index,
      input$map_type
    )
    
    # Raster komposit
    if (input$map_type == "composite") {
      
      raster_path <- file.path(
        project_dir,
        "data",
        "klasifikasi",
        "Composite_Banyuwangi_Final.tif"
      )
    }
    
    # Tampilkan raster jika tersedia
    if (!is.null(raster_path) && file.exists(raster_path)) {
      
      r <- terra::rast(raster_path)
      
      # Batas jumlah sel untuk visualisasi web
      max_cells <- 350000
      
      fact <- max(
        1L,
        as.integer(
          ceiling(
            sqrt(terra::ncell(r) / max_cells)
          )
        )
      )
      
      # Resampling untuk memperkecil ukuran raster
      if (fact > 1L) {
        
        r <- terra::aggregate(
          r,
          fact = fact,
          
          fun = if (
            input$map_type %in% c("class", "composite")
          ) {
            "modal"
          } else {
            "mean"
          },
          
          na.rm = TRUE
        )
      }
      
      # Konversi raster
      rr <- raster::raster(r)
      
      # Warna raster klasifikasi
      if (input$map_type %in% c("class", "composite")) {
        
        pal <- leaflet::colorFactor(
          palette = c(
            "#D73027",
            "#FEE08B",
            "#A6D96A",
            "#1A9850"
          ),
          
          levels = 1:4,
          na.color = "transparent"
        )
        
      } else {
        
        # Warna raster indeks
        pal <- leaflet::colorNumeric(
          palette = viridisLite::viridis(100),
          domain = c(-1, 1),
          na.color = "transparent"
        )
      }
      
      # Tambahkan raster ke peta
      m <- m |>
        
        leaflet::addRasterImage(
          rr,
          colors = pal,
          opacity = input$opacity,
          project = TRUE,
          maxBytes = 16 * 1024 * 1024
        )
      
    } else {
      
      # Pesan jika raster tidak tersedia
      m <- m |>
        
        leaflet::addControl(
          "Raster belum ditemukan. Letakkan GeoTIFF pada folder data sesuai README.",
          position = "topright"
        )
    }
    
    # Zoom otomatis ke batas Banyuwangi
    bb <- sf::st_bbox(data$boundary)
    
    m |>
      
      leaflet::fitBounds(
        bb["xmin"],
        bb["ymin"],
        bb["xmax"],
        bb["ymax"]
      )
  })
  
  # ----------------------------------------------------------
  # GRAFIK RANKING KECAMATAN
  # ----------------------------------------------------------
  
  output$ranking_plot <- shiny::renderPlot({
    
    shiny::req(data$stats)
    
    col <- paste0(input$index, "_Mean")
    
    shiny::validate(
      shiny::need(
        col %in% names(data$stats),
        paste("Kolom", col, "tidak tersedia.")
      )
    )
    
    d <- data$stats |>
      
      dplyr::filter(
        is.finite(.data[[col]])
      ) |>
      
      dplyr::mutate(
        Kecamatan = factor(
          Kecamatan,
          levels = Kecamatan[
            order(.data[[col]])
          ]
        )
      )
    
    ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = Kecamatan,
        y = .data[[col]]
      )
    ) +
      
      ggplot2::geom_col(
        fill = "#398B68",
        width = 0.75
      ) +
      
      ggplot2::coord_flip() +
      
      ggplot2::labs(
        x = NULL,
        y = paste(input$index, "Mean"),
        title = paste(
          "Rata-rata",
          input$index,
          "per Kecamatan"
        )
      ) +
      
      ggplot2::theme_minimal(
        base_size = 12
      )
  })
  
  # ----------------------------------------------------------
  # TABEL STATISTIK ZONAL
  # ----------------------------------------------------------
  
  output$stats_table <- DT::renderDT({
    
    shiny::req(data$stats)
    
    DT::datatable(
      data$stats,
      rownames = FALSE,
      filter = "top",
      
      options = list(
        pageLength = 15,
        scrollX = TRUE
      )
    )
  })
}

# ============================================================
# 6. JALANKAN APLIKASI
# ============================================================

shiny::shinyApp(
  ui = ui,
  server = server
)
