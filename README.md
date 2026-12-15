# SPECTRAL ANALYSIS — BANYUWANGI

### Multispectral Remote Sensing Analysis Using Sentinel-2 Imagery

<p align="center">
  <strong>REMOTE SENSING | SPECTRAL ANALYSIS | GEOSPATIAL VISUALIZATION</strong>
</p>

<p align="center">
  <img src="https://img.shields.io/badge/Satellite-Sentinel--2-2E8B57?style=flat-square" />
  <img src="https://img.shields.io/badge/Language-R-276DC3?style=flat-square" />
  <img src="https://img.shields.io/badge/WebGIS-R%20Shiny%20%2B%20Leaflet-4B8BBE?style=flat-square" />
  <img src="https://img.shields.io/badge/Study%20Area-Banyuwangi-orange?style=flat-square" />
</p>

---

<p align="center">
  <a href="https://azilafaradinaramadhani.shinyapps.io/webgis_shiny_banyuwangi/" target="_blank">
    <img src="https://img.shields.io/badge/OPEN-WEBGIS%20APPLICATION-2E8B57?style=for-the-badge&logo=shiny&logoColor=white" />
  </a>
</p>

<p align="center">
  <em>Explore the interactive Spectral Analysis WebGIS of Banyuwangi.</em>
</p>

---

---

## 01 | PROJECT OVERVIEW

**Spectral Analysis — Banyuwangi** is a remote sensing and geospatial analysis project that utilizes Sentinel-2 multispectral satellite imagery to explore land surface and environmental characteristics in Banyuwangi, East Java, Indonesia.

The project focuses on spectral index analysis to identify and examine vegetation conditions, built-up areas, water bodies, and chlorophyll-related characteristics through satellite image processing.

Four spectral indices are implemented in this project:

| Index | Full Name | Main Application |
|:---:|---|---|
| **NDVI** | Normalized Difference Vegetation Index | Vegetation characteristics |
| **NDBI** | Normalized Difference Built-up Index | Built-up area characteristics |
| **NDWI** | Normalized Difference Water Index | Water body identification |
| **NDCI** | Normalized Difference Cloud Index | Cloud-related characteristics |

All image processing and spectral calculations are performed using **R Programming**, while the resulting geospatial information is presented through an interactive WebGIS application developed with **R Shiny and Leaflet**.

---

## 02 | STUDY AREA

### Banyuwangi, East Java, Indonesia

The study area is located in **Banyuwangi Regency, East Java, Indonesia**.

Banyuwangi presents diverse geographical and environmental characteristics, making it an interesting area for multispectral satellite imagery analysis.

The application of Sentinel-2 imagery provides spectral information for examining vegetation, built-up surfaces, water bodies, and other environmental characteristics across the study area.

<p align="center">
  <img src="Figure/Screenshot 2026-12-15 095011.png" width="85%" alt="Study area location map of Banyuwangi, East Java" />
</p>

<p align="center">
  <em>Figure 1. Geographical location and spatial extent of the study area.</em>
</p>

**Study Area Information**

| Parameter | Description |
|---|---|
| Study Area | Banyuwangi Regency |
| Province | East Java |
| Country | Indonesia |
| Satellite Data | Sentinel-2 Level-2A |
| Analysis Approach | Multispectral Spectral Index Analysis |

---

## 03 | PROJECT OBJECTIVES

This project aims to explore the potential of multispectral satellite imagery for environmental and land surface analysis through spectral indices and geospatial visualization.

The specific objectives are:

1. **Satellite Image Processing** — Prepare and process Sentinel-2 multispectral imagery for further analysis.
2. **Spectral Index Calculation** — Generate NDVI, NDBI, NDWI, and NDCI using selected Sentinel-2 spectral bands.
3. **Environmental Characterization** — Examine vegetation, built-up, water, and chlorophyll-related characteristics.
4. **Spatial Analysis** — Conduct land cover classification and zonal statistical analysis.
5. **WebGIS Development** — Develop an interactive geospatial visualization platform using R Shiny and Leaflet.

---

## 04 | DATA SOURCES

The primary dataset used in this project is Sentinel-2 Level-2A satellite imagery, which provides atmospherically corrected surface reflectance information.

### Primary Dataset

<p align="center">
  <img src="/assets/image/hero-banyuwangi.jpg" width="85%" alt="Sentinel-2 multispectral satellite imagery" />
</p>

<p align="center">
  <em>Figure 2. Sentinel-2 multispectral satellite imagery used as the primary data source.</em>
</p>

### Supporting Data

| Dataset | Description | Purpose |
|---|---|---|
| Sentinel-2 Level-2A | Multispectral satellite imagery | Spectral index calculation |
| Administrative Boundaries | Regional boundary data | Study area delineation |
| Supporting Spatial Data | Additional geospatial datasets | Spatial analysis and visualization |

### Software and Technologies

| Technology | Application |
|---|---|
| R Programming | Satellite image processing and analysis |
| RStudio | Development environment |
| R Shiny | Interactive WebGIS application |
| Leaflet | Interactive map visualization |

---

## 05 | SPECTRAL INDEX ANALYSIS

Four spectral indices are used to examine different land surface and environmental characteristics.

### 5.1 Normalized Difference Vegetation Index (NDVI)

NDVI is used to examine vegetation characteristics by comparing near-infrared (NIR) and red reflectance.

$$
\mathrm{NDVI}=\frac{B08-B04}{B08+B04}
$$

<p align="center">
  <img src="Figure/NDVI.png" width="85%" alt="NDVI spectral index map of Banyuwangi" />
</p>

<p align="center">
  <em>Figure 4. NDVI spatial distribution across the study area.</em>
</p>

### 5.2 Normalized Difference Built-up Index (NDBI)

NDBI is used to identify built-up surface characteristics through the relationship between short-wave infrared (SWIR) and near-infrared (NIR) reflectance.

$$
\mathrm{NDBI}=\frac{B11-B08}{B11+B08}
$$

<p align="center">
  <img src="Figure/NDBI.png" width="85%" alt="NDBI spectral index map of Banyuwangi" />
</p>

<p align="center">
  <em>Figure 5. NDBI spatial distribution across the study area.</em>
</p>

### 5.3 Normalized Difference Water Index (NDWI)

NDWI is applied to identify and examine water-related surface characteristics.

$$
\mathrm{NDWI}=\frac{B03-B08}{B03+B08}
$$

<p align="center">
  <img src="Figure/NDWI.png" width="85%" alt="NDWI spectral index map of Banyuwangi" />
</p>

<p align="center">
  <em>Figure 6. NDWI spatial distribution across the study area.</em>
</p>

### 5.4 Normalized Difference Chlorophyll Index (NDCI)

NDCI is used to investigate chlorophyll-related characteristics, particularly in aquatic environments.

$$
\mathrm{NDCIproxy}=\frac{B04-B11}{B04+B11}
$$

<p align="center">
  <img src="Figure/NDCI.png" width="85%" alt="NDCI spectral index map of Banyuwangi" />
</p>

<p align="center">
  <em>Figure 7. NDCI spatial distribution across the study area.</em>
</p>

---

### Sentinel-2 Spectral Band Reference

| Band | Spectral Region | Spatial Resolution |
|---|---|---|
| B03 | Green | 10 m |
| B04 | Red | 10 m |
| B05 | Red Edge 1 | 20 m |
| B08 | Near Infrared | 10 m |
| B11 | Short-Wave Infrared 1 | 20 m |

*Note: The NDWI formula presented uses the McFeeters approach. NDCI uses the B05/B04 band combination. Band selection and raster resolution should be consistent with the actual processing implementation.*

---
## 06 | ZONAL STATISTICS ANALYSIS

Zonal statistics is performed to summarize the spectral index values within each administrative district in Banyuwangi Regency. This analysis provides statistical information on the spatial characteristics of each district based on the calculated spectral indices.

The statistical parameters include:

- **Mean:** Average spectral index value within each district.
- **Minimum:** Lowest spectral index value within each district.
- **Maximum:** Highest spectral index value within each district.
- **Median:** Middle value of the spectral index distribution.
- **Standard Deviation:** Measures the variation of spectral index values within each district.

<p align="center">
  <img src="Figure/Screenshot 2026-12-15 090646.png" width="85%" alt="Zonal statistics map of Banyuwangi" />
</p>

<p align="center">
  <em>Figure 8. Zonal statistics spatial distribution across the study area.</em>
</p>



---
## 07 | AUTHOR

<p align="Left">
  <strong>Azila Ramadhani</strong><br>
  <strong>Renzo Buala Harefa</strong>
  <br><br>
  Geomatics Engineering
</p>
---

**Project Information**

| Category | Information |
|---|---|
| Course | PEMSPA |
| Project | Final Project |
| Study Area | Banyuwangi, East Java, Indonesia |
| Main Technology | R Programming, R Shiny, Leaflet |
| Satellite Data | Sentinel-2 Level-2A |

---

<p align="center">
  <strong>GEOSPATIAL DATA PROCESSING • REMOTE SENSING • SPATIAL ANALYSIS</strong>
</p>

<p align="center">
  <em>Developed as part of the PEMSPA Final Project.</em>
</p>
Project source code: R programming language.
