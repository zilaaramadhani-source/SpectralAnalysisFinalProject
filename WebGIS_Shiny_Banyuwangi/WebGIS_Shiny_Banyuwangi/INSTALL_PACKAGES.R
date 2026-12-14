paket <- c("shiny", "shinydashboard", "leaflet", "sf", "terra", "dplyr", "DT", "plotly", "htmltools", "htmlwidgets")
belum_ada <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(belum_ada)) install.packages(belum_ada, repos = "https://cloud.r-project.org")
message("Paket untuk aplikasi Shiny sudah tersedia.")
