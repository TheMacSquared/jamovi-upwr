# Generates data/stacje_imgw.csv — real measurements: annual mean temperature
# and annual precipitation total in 2023 at the IMGW-PIB climate and synoptic
# stations. Monthly archives give the measurements, the public API gives the
# coordinates and elevation of the stations; stations missing from the API
# (no coordinates) and stations without all 12 months are left out.
# Terms: https://danepubliczne.imgw.pl (Regulamin, par. 5): the source must be
# named and the processing disclosed; both statements are in jamovi/0000.yaml.
# Run from data-raw/; needs the network and the jsonlite package.

rok <- 2023
baza <- "https://danepubliczne.imgw.pl"
arch <- file.path(baza, "data/dane_pomiarowo_obserwacyjne",
                  "dane_meteorologiczne/miesieczne")

pobierz <- function(typ, litera) {
    zip <- tempfile(fileext = ".zip")
    download.file(sprintf("%s/%s/%d/%d_m_%s.zip", arch, typ, rok, rok, litera),
                  zip, mode = "wb", quiet = TRUE)
    plik <- unzip(zip, files = sprintf("%s_m_d_%d.csv", litera, rok),
                  exdir = tempdir())
    d <- read.csv(plik, header = FALSE, fileEncoding = "CP1250",
                  colClasses = "character")
    # columns: V1 code, V4 month, V13/V14 mean temperature and its status,
    # V17/V18 precipitation total and its status; status 8 = no measurement,
    # status 9 = the phenomenon did not occur (precipitation 0)
    temp <- as.numeric(d$V13)
    temp[d$V14 %in% "8"] <- NA
    opad <- as.numeric(d$V17)
    opad[d$V18 %in% "9"] <- 0
    opad[d$V18 %in% "8"] <- NA
    data.frame(kod = d$V1, mies = as.integer(d$V4), temp = temp, opad = opad,
               typ = c(k = "klimatyczna", s = "synoptyczna")[[litera]])
}

m <- rbind(pobierz("klimat", "k"), pobierz("synop", "s"))
rocznie <- do.call(rbind, lapply(split(m, m$kod), function(g) {
    if (!setequal(g$mies, 1:12) || nrow(g) != 12)
        return(NULL)
    data.frame(kod = g$kod[1], typ = g$typ[1],
               temperatura = round(mean(g$temp), 2),
               opad = round(sum(g$opad), 1))
}))

api <- jsonlite::fromJSON(file.path(baza, "api/data/meteo"))
d <- merge(rocznie, api[, c("kod_stacji", "nazwa_stacji", "lon", "lat",
                            "wysokosc_npm")],
           by.x = "kod", by.y = "kod_stacji")
d <- data.frame(stacja = d$nazwa_stacji, typ = d$typ,
                lon = round(as.numeric(d$lon), 4),
                lat = round(as.numeric(d$lat), 4),
                wysokosc = as.numeric(d$wysokosc_npm),
                temperatura = d$temperatura, opad = d$opad)
d <- d[!is.na(d$temperatura) & !is.na(d$lon) & !is.na(d$lat) &
       !is.na(d$wysokosc), ]
d <- d[order(d$stacja), ]

write.csv(d, file.path("..", "data", "stacje_imgw.csv"), row.names = FALSE,
          na = "", fileEncoding = "UTF-8")
cat(sprintf("miesięczne: %d stacji; stacje_imgw.csv: %d stacji (bez opadu: %d)\n",
            nrow(rocznie), nrow(d), sum(is.na(d$opad))))
