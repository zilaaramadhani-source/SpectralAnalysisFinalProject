# Spectral Analysis Banyuwangi — Shiny

## Penting
Aplikasi ini menggunakan **output dari kode pengolahan Banyuwangi asli**. Formula indeks,
ambang klasifikasi, aturan komposit, dan statistik zonal tidak dihitung ulang atau diubah
oleh aplikasi Shiny.

## Struktur folder yang diharapkan
Simpan `app.R` di folder utama proyek, sejajar dengan folder berikut:

```text
Proyek_Banyuwangi/
├── app.R
├── Raw_Data/
├── Preprocessing/
│   ├── NDVI_Banyuwangi_New.tif
│   ├── NDBI_Banyuwangi_New.tif
│   ├── NDWI_Banyuwangi_New.tif
│   └── NDCI_Banyuwangi_New.tif
├── Peta_Klasifikasi/
│   ├── Batas_Kecamatan_Banyuwangi.gpkg
│   ├── Composite_Banyuwangi_Final.tif
│   ├── NDVI_Class_New.tif
│   ├── NDBI_Class_New.tif
│   ├── NDWI_Class_New.tif
│   └── NDCI_Class_New.tif
└── Zonal_Statistic/
    └── Zonal_Statistics_Banyuwangi_New.csv
```

## Cara menjalankan
1. Pastikan seluruh output di atas sudah dibuat oleh script pengolahan Banyuwangi asli.
2. Buka folder utama proyek sebagai working directory RStudio.
3. Buka `app.R`.
4. Jalankan `shiny::runApp()` atau klik **Run App** di RStudio.
5. Paket yang belum tersedia akan diminta untuk diinstal otomatis.

## Catatan teknis
- `MAKS_SEL_WEB <- 500000` hanya mengurangi jumlah sel pada salinan raster untuk tampilan web.
  Raster analisis asli di folder proyek tidak ditimpa.
- Basemap memerlukan koneksi internet.
- Jika aplikasi melaporkan file tidak ditemukan, periksa nama file dan struktur folder.
- Kode ini belum diuji pada komputer yang memiliki data SAFE dan seluruh output proyek. Uji pertama
  dilakukan setelah path dan file proyek tersedia.
