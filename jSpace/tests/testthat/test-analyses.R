# Integration tests calling the compiled analyses directly (jmc-generated
# wrappers return analysis$results). They run only when the compiled jSpace
# package is installed. Datasets come from the module's data/ directory.

skip_if_not_installed("jSpace")

daneSciezka <- function(plik) {
  # data/ CSVs are packaged at the top level of the installed module dir
  # when built by jmc; during plain R CMD check they sit in the source tree
  kandydaci <- c(
    system.file("data", plik, package = "jSpace"),
    file.path("..", "..", "data", plik))
  for (k in kandydaci)
    if (nzchar(k) && file.exists(k))
      return(k)
  skip(paste("brak pliku danych:", plik))
}

test_that("satgroups: descriptives and tests on the satellite data", {
  d <- read.csv(daneSciezka("satelity.csv"))
  d$konstelacja <- factor(d$konstelacja)
  res <- jSpace::satgroups(data = d, dep = "wysokosc_km",
                           group = "konstelacja", testKruskal = TRUE)

  desc <- res$desc$asDF
  expect_equal(nrow(desc), nlevels(d$konstelacja))
  expect_equal(sum(desc$n), nrow(d))

  gps <- desc[desc$grp == "GPS", ]
  expect_equal(gps$mean, mean(d$wysokosc_km[d$konstelacja == "GPS"]),
               tolerance = 1e-9)

  testy <- res$tests$asDF
  expect_equal(nrow(testy), 2)
  expect_equal(testy$df1[1], nlevels(d$konstelacja) - 1)
  expect_true(all(testy$p < 0.001))
  expect_true(all(testy$es > 0 & testy$es <= 1))
})

test_that("tleorbit: ISS propagation gives a sane LEO orbit", {
  res <- jSpace::tleorbit(satelita = "iss", czasProp = 3, krok = 2)

  el <- res$elementy$asDF
  okres <- el$wartosc[el$parametr == "Okres orbitalny"]
  expect_true(okres > 88 && okres < 96)

  st <- res$staty$asDF
  wys <- st[st$wielkosc == "Wysokość [km]", ]
  expect_true(wys$min > 350 && wys$max < 500)
  pred <- st[st$wielkosc == "Prędkość [km/s]", ]
  expect_true(pred$mean > 7 && pred$mean < 8)
})

test_that("tleorbit: GEO satellite runs through the SDP4 branch", {
  res <- jSpace::tleorbit(satelita = "goes16", czasProp = 6, krok = 10)
  st <- res$staty$asDF
  wys <- st[st$wielkosc == "Wysokość [km]", ]
  expect_true(abs(wys$mean - 35786) < 50)
})

test_that("tleorbit: custom TLE input works and bad input is caught", {
  sats <- jSpace::wczytajPrzykladyTLE()
  iss <- sats[["ISS (ZARYA)"]]
  res <- jSpace::tleorbit(zrodlo = "wlasne", tle1 = iss[2], tle2 = iss[3],
                          czasProp = 1, krok = 5)
  expect_true(nrow(res$elementy$asDF) == 5)

  # malformed lines: a message for the user instead of an empty table
  expect_error(jSpace::tleorbit(zrodlo = "wlasne", tle1 = "za krotkie",
                                tle2 = "tez", czasProp = 1, krok = 5),
               "Nie można wczytać danych TLE")

  # lines not entered yet: an empty table, no error
  res <- jSpace::tleorbit(zrodlo = "wlasne", tle1 = "", tle2 = "",
                          czasProp = 1, krok = 5)
  expect_equal(nrow(res$elementy$asDF), 0)
})

test_that("geomap: spatial join, regional stats and correlation", {
  d <- read.csv(daneSciezka("stacje_pomiarowe.csv"))
  res <- jSpace::geomap(data = d, lon = "lon", lat = "lat",
                        wartosc = "temperatura", grupa = NULL,
                        korelacja = TRUE)

  reg <- res$regiony$asDF
  expect_equal(sum(reg$n), nrow(d))
  expect_true("Poland" %in% reg$panstwo)
  # the country in the file comes from the same borders
  expect_equal(reg$n[reg$panstwo == "Poland"], sum(d$kraj == "Polska"))

  kor <- res$kor$asDF
  expect_equal(kor$r, cor(d$lat, d$temperatura), tolerance = 1e-9)
  expect_true(kor$r < -0.8)   # temperature falls with latitude
  expect_true(kor$p < 1e-6)
  expect_equal(kor$df, sum(!is.na(d$temperatura)) - 2)
})

test_that("rasterstats: matches terra::global on the bundled raster", {
  res <- jSpace::rasterstats(xKol = NULL, yKol = NULL, wartoscKol = NULL,
                             prog = 0.4)
  st <- res$staty$asDF

  r <- terra::rast(system.file("extdata", "ndvi_wroclaw.tif",
                               package = "jSpace"))
  w <- terra::values(r)[, 1]
  expect_equal(st$n, length(w))
  expect_equal(st$mean, mean(w), tolerance = 1e-9)
  expect_equal(st$sd, sd(w), tolerance = 1e-9)
  expect_equal(st$median, median(w), tolerance = 1e-9)

  pr <- res$progTab$asDF
  expect_equal(pr$n, sum(w > 0.4))
  expect_equal(pr$procent, sum(w > 0.4) / length(w), tolerance = 1e-9)
})

test_that("rasterstats: x/y/value spreadsheet columns give the same stats", {
  d <- read.csv(daneSciezka("ndvi_tabela.csv"))
  res <- jSpace::rasterstats(data = d, zrodlo = "kolumny",
                             xKol = "x", yKol = "y", wartoscKol = "ndvi")
  st <- res$staty$asDF
  expect_equal(st$n, nrow(d))
  expect_equal(st$mean, mean(d$ndvi), tolerance = 1e-6)
})

test_that("satclassify: kNN on the Landsat samples is accurate and stable", {
  d <- read.csv(daneSciezka("landsat_probki.csv"))
  d$klasa <- factor(d$klasa)
  res <- jSpace::satclassify(
      data = d, klasa = "klasa",
      predyktory = c("zielony", "czerwony", "nir1", "nir2"),
      metoda = "knn", k = 5, ziarno = 1)

  pod <- res$podzial$asDF
  expect_equal(sum(pod$n), nrow(d))

  mac <- res$macierz$asDF
  nTest <- sum(mac[, -1])
  expect_equal(nTest, pod$n[pod$zbior == "Testowy"])
  trafne <- sum(diag(as.matrix(mac[, -1])))
  expect_true(trafne / nTest > 0.8)

  # deterministic given the same seed
  res2 <- jSpace::satclassify(
      data = d, klasa = "klasa",
      predyktory = c("zielony", "czerwony", "nir1", "nir2"),
      metoda = "knn", k = 5, ziarno = 1)
  expect_equal(res2$macierz$asDF, mac)
})

test_that("satclassify: decision tree fills the rules output", {
  d <- read.csv(daneSciezka("landsat_probki.csv"))
  d$klasa <- factor(d$klasa)
  res <- jSpace::satclassify(data = d, klasa = "klasa",
                             predyktory = c("ndvi", "zielony"),
                             metoda = "drzewo")
  expect_match(res$reguly$content, "node")
  mac <- res$macierz$asDF
  trafne <- sum(diag(as.matrix(mac[, -1])))
  expect_true(trafne / sum(mac[, -1]) > 0.5)
})

test_that("geomap: a point on a border is counted once and does not shift others (audit 2026-11-05)", {
  d <- data.frame(lon = c(-100, 17, 20, 21, 25), lat = c(49, 51, 52, 52.5, 22), w = c(1, 2, 3, 4, 5))
  res <- jSpace::geomap(data = d, lon = "lon", lat = "lat", wartosc = "w", grupa = NULL,
                        pokazRegiony = TRUE)
  r <- res$regiony$asDF
  expect_equal(sum(r$n), nrow(d))
  pl <- r[grepl("Pol", r$panstwo), ]
  expect_equal(pl$n, 3)
  expect_equal(pl$mean, 3)
})

test_that("rasterstats: only coordinates in degrees make a geographic raster (audit 2026-11-05)", {
  stan <- function(x, y) {
    d <- expand.grid(x = x, y = y)
    d$w <- seq_len(nrow(d))
    res <- jSpace::rasterstats(data = d, zrodlo = "kolumny",
                               xKol = "x", yKol = "y", wartoscKol = "w")
    expect_equal(res$staty$asDF$n, nrow(d))
    res$mapa$state
  }
  expect_true(stan(17 + 0:4 / 10, 51 + 0:3 / 10)$geograficzny)
  # metres, as in the PL-1992 grid
  expect_false(stan(360000 + 0:4 * 30, 350000 + 0:3 * 30)$geograficzny)
})

test_that("satclassify: k above the training set size is reported (audit 2026-11-05)", {
  # 20 rows, 14 of them for training
  d <- data.frame(klasa = factor(rep(c("a", "b"), 10)), x = 1:20, y = 20:1)
  notki <- function(k)
    jSpace::satclassify(data = d, klasa = "klasa", predyktory = c("x", "y"),
                        k = k)$macierz$notes
  expect_null(notki(14)$k)
  expect_match(notki(15)$k$note, "k = 14")
})

test_that("geomap: a value with no data in any point is explained on the map (audit 2026-11-05)", {
  d <- data.frame(lon = c(17, 20, 21), lat = c(51, 52, 52.5), w = NA_real_)
  res <- jSpace::geomap(data = d, lon = "lon", lat = "lat", wartosc = "w",
                        grupa = NULL, kartogram = TRUE)
  expect_equal(sum(res$regiony$asDF$n), 3)
  motyw <- list(color = c("#333333", "#7a1f2b"), fill = c("#ffffff", "#cccccc"),
                gradient = c("#ffffff", "#7a1f2b"))
  rysuj <- function(nazwa)
    res$.__enclos_env__$private$.parent$.__enclos_env__$private[[nazwa]]
  expect_error(rysuj(".kartogramPlot")(res$mapaKart, ggplot2::theme(), motyw),
               "nie ma wartości w żadnym")
  expect_s3_class(rysuj(".mapaPlot")(res$mapa, ggplot2::theme(), motyw), "ggplot")
})

test_that("autokorelacja: Moran's I equals the matrix formula", {
  d <- read.csv(daneSciezka("stacje_imgw.csv"))
  res <- jSpace::autokorelacja(data = d, x = "lon", y = "lat",
                               wartosc = "temperatura", trend = "wysokosc",
                               k = 6, permutacje = 199)
  t <- res$moran$asDF
  expect_equal(nrow(t), 2)

  rad <- pi / 180
  D <- outer(seq_len(nrow(d)), seq_len(nrow(d)), function(i, j)
    acos(pmin(1, sin(d$lat[i] * rad) * sin(d$lat[j] * rad) +
                 cos(d$lat[i] * rad) * cos(d$lat[j] * rad) *
                 cos((d$lon[i] - d$lon[j]) * rad))))
  diag(D) <- Inf
  W <- t(apply(D, 1, function(r) as.numeric(rank(r) <= 6) / 6))
  moran <- function(v) {
    z <- v - mean(v)
    sum(z * (W %*% z)) / sum(z^2)
  }
  expect_equal(t$I[1], moran(d$temperatura), tolerance = 1e-9)
  expect_equal(t$I[2], moran(resid(lm(temperatura ~ wysokosc, d))),
               tolerance = 1e-9)
  expect_equal(t$EI, rep(-1 / (nrow(d) - 1), 2), tolerance = 1e-9)

  # the same seed gives the same p value
  res2 <- jSpace::autokorelacja(data = d, x = "lon", y = "lat",
                                wartosc = "temperatura", trend = "wysokosc",
                                k = 6, permutacje = 199)
  expect_equal(res2$moran$asDF, t)
})

test_that("autokorelacja: radius neighbours on a grid and points without neighbours", {
  d <- expand.grid(x = 1:6 * 100 + 1000, y = 1:6 * 100 + 1000)
  d$w <- (d$x + d$y) / 100
  # rook neighbours: a radius equal to the spacing
  r <- jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "w",
                             sasiedztwo = "promien", promien = 100)$moran
  D <- as.matrix(dist(d[1:2]))
  W <- (D > 0 & D < 101) * 1
  W <- W / rowSums(W)
  z <- d$w - mean(d$w)
  expect_equal(r$asDF$I, sum(z * (W %*% z)) / sum(z^2), tolerance = 1e-9)

  d <- rbind(d, data.frame(x = 9000, y = 9000, w = 1))
  r <- jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "w",
                             sasiedztwo = "promien", promien = 100)$moran
  expect_match(r$notes$bez$note, "1")
  expect_error(jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "w",
                                     sasiedztwo = "promien", promien = 1),
               "nie ma sąsiada")
  d$w <- 1
  expect_error(jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "w"),
               "tę samą wartość")
})

test_that("autokorelacja: variogram classes match a direct calculation", {
  set.seed(3)
  d <- data.frame(x = runif(60, 500, 900), y = runif(60, 500, 900), w = rnorm(60))
  res <- jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "w",
                               klasy = 5, maksOdl = 200, metody = TRUE)
  wg <- res$wykresW$state$wg
  D <- as.matrix(dist(d[1:2]))
  G <- outer(d$w, d$w, function(a, b) (a - b)^2 / 2)
  dolny <- lower.tri(D) & D <= 200
  kl <- ceiling(D[dolny] / 40)
  expect_equal(wg$n, as.vector(table(kl)))
  expect_equal(wg$gamma, as.vector(tapply(G[dolny], kl, mean)), tolerance = 1e-9)
  expect_match(res$metody$content, "permutacyjnym")
})

test_that("autokorelacja: the whole NDVI raster runs and both plots draw", {
  d <- read.csv(daneSciezka("ndvi_tabela.csv"))
  res <- jSpace::autokorelacja(data = d, x = "x", y = "y", wartosc = "ndvi",
                               permutacje = 99)
  t <- res$moran$asDF
  expect_equal(t$n, nrow(d))
  expect_true(t$I > 0.5 && t$p == 0.01)
  motyw <- list(color = c("#333333", "#7a1f2b"), fill = c("#ffffff", "#cccccc"))
  rysuj <- res$.__enclos_env__$private$.parent$.__enclos_env__$private
  for (p in list(rysuj$.moranPlot(res$wykresM, ggplot2::theme_minimal(), motyw),
                 rysuj$.wariogramPlot(res$wykresW, ggplot2::theme_minimal(), motyw))) {
    expect_s3_class(p, "ggplot")
    expect_silent(ggplot2::ggplot_build(p))
  }
})

test_that("satclassify: accuracy next to the most frequent class and cross-validation", {
  d <- read.csv(daneSciezka("landsat_probki.csv"))
  d$klasa <- factor(d$klasa)
  licz <- function(...) jSpace::satclassify(
    data = d, klasa = "klasa",
    predyktory = c("zielony", "czerwony", "nir1", "nir2"), ...)
  bez <- licz()
  t <- bez$trafnosc$asDF
  expect_equal(nrow(t), 2)
  m <- as.matrix(bez$macierz$asDF[, -1])
  expect_equal(t$trafnosc[1], sum(diag(m)) / sum(m), tolerance = 1e-9)
  ci <- prop.test(sum(diag(m)), sum(m), correct = FALSE)$conf.int
  expect_equal(c(t$dolna[1], t$gorna[1]), as.vector(ci), tolerance = 1e-6)
  expect_true(t$trafnosc[2] < 0.4)

  for (metoda in c("knn", "drzewo")) {
    cv <- licz(metoda = metoda, walidacja = TRUE, czesci = 5)$trafnosc$asDF
    expect_equal(cv$n[2], nrow(d))
    expect_true(cv$trafnosc[2] > 0.7 && cv$trafnosc[2] < 0.95)
  }
  # cross-validation does not change the results of the main split
  expect_equal(licz(walidacja = TRUE)$macierz$asDF, bez$macierz$asDF)
})
