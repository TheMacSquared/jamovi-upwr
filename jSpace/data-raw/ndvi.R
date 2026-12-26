# Generates inst/extdata/ndvi_wroclaw.tif and data/ndvi_tabela.csv — a REAL
# NDVI raster of Wroclaw from one cloud-free Sentinel-2A L2A scene
# (2026-08-14, tile 33UXS), read window by window from the public
# Cloud-Optimized GeoTIFFs on AWS (no account needed; the BOA offset is
# already applied there). Reflectances of the 10 m red (B04) and NIR (B08)
# bands are averaged to 150 m cells BEFORE the NDVI is computed, which gives
# 200 x 160 cells: enough detail for the city and light enough for the sheet.
# Coordinates stay in the scene's metric system, UTM 33N (EPSG:32633).
# Terms: Copernicus Sentinel data are free and open; the notice "Contains
# modified Copernicus Sentinel data 2026" is in jamovi/0000.yaml.
# Run from data-raw/; needs the network and the terra package.

library(terra)

scena <- "S2A_33UXS_20260814_1_L2A"
baza <- paste0("/vsicurl/https://sentinel-cogs.s3.us-west-2.amazonaws.com/",
               "sentinel-s2-l2a-cogs/33/U/XS/2026/8/", scena, "/")
okno <- ext(627000, 657000, 5651400, 5675400)

pasmo <- function(plik) {
    r <- crop(rast(paste0(baza, plik, ".tif")), okno)
    aggregate(r, fact = 15, fun = mean, na.rm = TRUE) / 10000
}
czerwony <- pasmo("B04")
nir <- pasmo("B08")
ndvi <- round((nir - czerwony) / (nir + czerwony), 3)
names(ndvi) <- "ndvi"

writeRaster(ndvi, file.path("..", "inst", "extdata", "ndvi_wroclaw.tif"),
            overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"),
            datatype = "FLT4S")

tab <- as.data.frame(c(round(czerwony, 4), round(nir, 4), ndvi), xy = TRUE)
names(tab) <- c("x", "y", "czerwony", "nir", "ndvi")
write.csv(tab, file.path("..", "data", "ndvi_tabela.csv"),
          row.names = FALSE, quote = FALSE)
cat(sprintf("%s: %d x %d, ndvi_tabela.csv: %d wierszy\n", scena,
            nrow(ndvi), ncol(ndvi), nrow(tab)))
