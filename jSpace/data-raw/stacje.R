# Generates data/stacje_pomiarowe.csv — real measurements: mean temperature of
# the year, January and July 2023 at European stations of GHCN-Monthly v4
# (NOAA NCEI, homogenised series "qcf"). Countries come from a planar spatial
# join with the borders shipped in the module. Only stations with 12 months
# that passed the quality control are kept, at most 25 per country, drawn with
# a fixed seed, so that dense national networks do not dominate the map.
# Run from data-raw/; needs the network (about 45 MB) and the sf package.

rok <- 2023
maksKraj <- 25
url <- paste0("https://www.ncei.noaa.gov/pub/data/ghcn/v4/",
              "ghcnm.tavg.latest.qcf.tar.gz")
tgz <- Sys.getenv("GHCN_TGZ", file.path(tempdir(), "ghcnm.tar.gz"))
if (!file.exists(tgz)) {
    options(timeout = 600)
    download.file(url, tgz, mode = "wb", quiet = TRUE)
}
kat <- file.path(tempdir(), "ghcnm")
untar(tgz, exdir = kat)
pliki <- list.files(kat, recursive = TRUE, full.names = TRUE)

inv <- read.fwf(grep("\\.inv$", pliki, value = TRUE),
                widths = c(11, -1, 8, -1, 9, -1, 6, -1, 30),
                col.names = c("id", "lat", "lon", "wysokosc", "nazwa"),
                strip.white = TRUE, comment.char = "")
inv <- inv[inv$lon > -25 & inv$lon < 45 & inv$lat > 34 & inv$lat < 72 &
           inv$wysokosc > -900, ]

linie <- readLines(grep("\\.dat$", pliki, value = TRUE))
linie <- linie[substr(linie, 12, 15) == rok & substr(linie, 1, 11) %in% inv$id]
pocz <- 20 + 8 * (0:11)
wart <- t(vapply(linie, function(l) {
    v <- as.numeric(substring(l, pocz, pocz + 4)) / 100
    v[v < -90 | substring(l, pocz + 6, pocz + 6) != " "] <- NA
    v
}, numeric(12), USE.NAMES = FALSE))
d <- data.frame(id = substr(linie, 1, 11), temperatura = rowMeans(wart),
                temp_styczen = wart[, 1], temp_lipiec = wart[, 7])
d <- merge(d[!is.na(d$temperatura), ], inv, by = "id")

suppressMessages(sf::sf_use_s2(FALSE))
kraje <- readRDS(file.path("..", "inst", "extdata", "kraje_ne110.rds"))
pkt <- sf::st_as_sf(d, coords = c("lon", "lat"), crs = sf::st_crs(kraje))
hit <- vapply(suppressMessages(sf::st_intersects(pkt, kraje)),
              function(h) if (length(h)) h[1] else NA_integer_, integer(1))
d$kraj <- as.character(kraje$panstwo[hit])
d <- d[!is.na(d$kraj), ]
d <- d[!duplicated(d[c("lon", "lat")]), ]

set.seed(2026)
d <- do.call(rbind, lapply(split(d, d$kraj), function(g)
    g[sort(sample(nrow(g), min(nrow(g), maksKraj))), ]))
# Polish country names, as in the interface
pl <- c(Albania = "Albania", Austria = "Austria", Belarus = "Białoruś",
        Belgium = "Belgia", `Bosnia and Herz.` = "Bośnia i Hercegowina",
        `Bosnia and Herzegovina` = "Bośnia i Hercegowina",
        Bulgaria = "Bułgaria", Croatia = "Chorwacja", Cyprus = "Cypr",
        Czechia = "Czechy", Denmark = "Dania", Estonia = "Estonia",
        Finland = "Finlandia", France = "Francja", Georgia = "Gruzja",
        Germany = "Niemcy", Greece = "Grecja", Hungary = "Węgry",
        Iceland = "Islandia", Ireland = "Irlandia", Italy = "Włochy",
        Latvia = "Łotwa", Lithuania = "Litwa", Luxembourg = "Luksemburg",
        Moldova = "Mołdawia", Montenegro = "Czarnogóra",
        Netherlands = "Holandia", Norway = "Norwegia", Poland = "Polska",
        Portugal = "Portugalia", Romania = "Rumunia", Russia = "Rosja",
        Serbia = "Serbia", Slovakia = "Słowacja", Slovenia = "Słowenia",
        Spain = "Hiszpania", Sweden = "Szwecja", Switzerland = "Szwajcaria",
        Turkey = "Turcja", Ukraine = "Ukraina",
        `United Kingdom` = "Wielka Brytania",
        `North Macedonia` = "Macedonia Północna", Kosovo = "Kosowo")
europa <- d$kraj %in% names(pl)
cat("poza listą:", unique(d$kraj[!europa]), "\n")
d <- d[europa, ]
d$kraj <- unname(pl[d$kraj])

d <- data.frame(stacja = gsub("_", " ", d$nazwa), kraj = d$kraj,
                lon = round(d$lon, 3), lat = round(d$lat, 3),
                wysokosc = round(d$wysokosc),
                temperatura = round(d$temperatura, 2),
                temp_styczen = d$temp_styczen, temp_lipiec = d$temp_lipiec)
write.csv(d, file.path("..", "data", "stacje_pomiarowe.csv"),
          row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("%s: %d stacji, %d państw\n", basename(dirname(pliki[1])),
            nrow(d), length(unique(d$kraj))))
