# Spectral Analysis — Banyuwangi (R Shiny + Leaflet)

Aplikasi ini merupakan kerangka WebGIS R Shiny yang menggunakan hasil pengolahan pada skrip R sumber. Metode pengolahan indeks dan klasifikasi tidak diubah pada tahap awal ini; aplikasi membaca keluaran raster, batas kecamatan, dan tabel zonal statistics yang sudah dihasilkan.

## 1. Struktur data yang diperlukan

Salin keluaran dari proyek lama ke folder berikut:

| Keluaran lama | Lokasi baru |
|---|---|
| `Peta_Klasifikasi/Batas_Kecamatan_Banyuwangi.gpkg` | `data/vector/` |
| `Zonal_Statistic/Zonal_Statistics_Banyuwangi_New.csv` | `data/tabel/` |
| `Preprocessing/NDVI_Banyuwangi_New.tif` | `data/raster/` |
| `Preprocessing/NDBI_Banyuwangi_New.tif` | `data/raster/` |
| `Preprocessing/NDWI_Banyuwangi_New.tif` | `data/raster/` |
| `Preprocessing/NDCI_Banyuwangi_New.tif` | `data/raster/` |
| `Peta_Klasifikasi/NDVI_Class_New.tif` | `data/klasifikasi/` |
| `Peta_Klasifikasi/NDBI_Class_New.tif` | `data/klasifikasi/` |
| `Peta_Klasifikasi/NDWI_Class_New.tif` | `data/klasifikasi/` |
| `Peta_Klasifikasi/NDCI_Class_New.tif` | `data/klasifikasi/` |
| `Peta_Klasifikasi/Composite_Banyuwangi_Final.tif` | `data/klasifikasi/` |

## 2. Instalasi package

Jalankan di Console RStudio:

```r
install.packages(c(
  "shiny", "shinydashboard", "leaflet", "sf", "terra",
  "raster", "dplyr", "DT", "ggplot2", "scales", "viridisLite"
))
```

## 3. Menjalankan aplikasi

Buka folder project sebagai RStudio Project, lalu jalankan:

```r
shiny::runApp()
```

Aplikasi berjalan pada server Shiny lokal. Biarkan sesi R berjalan selama aplikasi digunakan.

## 4. Publikasi

- GitHub: simpan `app.R`, folder `R/`, README, dan data yang memang boleh dibagikan.
- Aplikasi publik: deploy ke layanan yang mendukung Shiny, misalnya shinyapps.io atau server Shiny yang dikelola sendiri.
- GitHub Pages tidak dapat menjalankan aplikasi Shiny interaktif karena Pages hanya menyajikan situs statis.

## 5. Catatan metodologi yang perlu diverifikasi

Skrip sumber menggunakan formula NDCI proxy `(red - SWIR) / (red + SWIR)` dan menyebutnya proxy awan. Aplikasi mempertahankan label tersebut sebagai NDCI proxy, bukan mengklaimnya sebagai NDCI baku tanpa verifikasi metodologis.

Skrip sumber juga membuat komposit dengan prioritas penimpaan: awan, kemudian air, bangunan, dan vegetasi. Ambang klasifikasi tetap mengikuti skrip sumber. Verifikasi kembali ambang dan interpretasinya sebelum digunakan dalam laporan akhir.

## 6. Batas tahap awal

Versi awal ini memindahkan antarmuka WebGIS ke Shiny dan membaca keluaran analisis yang sudah ada. Pipeline pengolahan Sentinel-2 dari SAFE belum otomatis dijalankan dari aplikasi. Pemisahan pipeline menjadi skrip R mandiri dilakukan setelah struktur data dan aplikasi dasar berhasil diuji.
