# Spatial statistics helpers for the 'autokorelacja' analysis: exact neighbour
# search, Moran's I and the empirical variogram. Base R only, so that the module
# needs no further packages.

# Coordinates in which straight-line distances are computed: longitude and
# latitude become points on a sphere [km], planar coordinates stay as they are.
wspDoOdleglosci <- function(x, y, geo) {
    if (!geo)
        return(cbind(x, y))
    fi <- y * pi / 180
    la <- x * pi / 180
    6371 * cbind(cos(fi) * cos(la), cos(fi) * sin(la), sin(fi))
}

# straight line through the sphere <-> distance along its surface [km]
cieciwaNaLuk <- function(d) 2 * 6371 * asin(pmin(d / (2 * 6371), 1))
lukNaCieciwe <- function(d) 2 * 6371 * sin(pmin(d / (2 * 6371), pi / 2))

# All pairs (i from `q`, j any other point) not further apart than r. Points
# are put into cells of size r, so only the adjacent cells are searched.
# `limit` stops the search before the pairs fill up the memory (NULL returned).
paryWPromieniu <- function(xyz, r, q = seq_len(nrow(xyz)), limit = 2e7) {
    n <- nrow(xyz)
    kom <- floor(sweep(xyz, 2, apply(xyz, 2, min)) / r)
    rozm <- apply(kom, 2, max) + 3
    mnoz <- cumprod(c(1, rozm))[seq_len(ncol(xyz))]
    klucz <- as.vector((kom + 1) %*% mnoz)
    kol <- order(klucz)
    bieg <- rle(klucz[kol])
    start <- cumsum(c(1, bieg$lengths))[seq_along(bieg$lengths)]
    przes <- as.matrix(expand.grid(rep(list(-1:1), ncol(xyz)))) %*% mnoz

    trafy <- lapply(przes, function(p) match(klucz[q] + p, bieg$values))
    ile <- sum(vapply(trafy, function(m)
        sum(as.numeric(bieg$lengths[m]), na.rm = TRUE), numeric(1)))
    if (ile > limit)
        return(NULL)

    czesci <- lapply(trafy, function(m) {
        jest <- which(!is.na(m))
        if (length(jest) == 0)
            return(NULL)
        dl <- bieg$lengths[m[jest]]
        i <- rep(q[jest], dl)
        j <- kol[sequence(dl, from = start[m[jest]])]
        d2 <- 0
        for (w in seq_len(ncol(xyz)))
            d2 <- d2 + (xyz[i, w] - xyz[j, w])^2
        # the tolerance keeps neighbours lying exactly at the distance r
        ok <- i != j & d2 <= (r * (1 + 1e-9))^2
        list(i = i[ok], j = j[ok], d = sqrt(d2[ok]))
    })
    list(i = unlist(lapply(czesci, `[[`, "i")),
         j = unlist(lapply(czesci, `[[`, "j")),
         d = unlist(lapply(czesci, `[[`, "d")))
}

# k nearest neighbours of every point: matrix n x k of indices. The radius is
# doubled for the points that have fewer than k neighbours within it; ties are
# resolved by the order of rows.
kSasiadow <- function(xyz, k) {
    n <- nrow(xyz)
    stopifnot(k < n)
    probka <- unique(round(seq(1, n, length.out = min(n, 100))))
    dk <- vapply(probka, function(i)
        sort(sqrt(colSums((t(xyz) - xyz[i, ])^2)), partial = k + 1)[k + 1],
        numeric(1))
    r <- stats::median(dk) * 1.2
    if (r <= 0)
        r <- max(dk, max(abs(xyz)) * 1e-9, 1e-9)

    wynik <- matrix(NA_integer_, n, k)
    zostaly <- seq_len(n)
    while (length(zostaly) > 0) {
        gotowe <- integer(0)
        # portions of points: dense clusters would give too many pairs at once
        for (por in split(zostaly, ceiling(seq_along(zostaly) / 4000))) {
            p <- paryWPromieniu(xyz, r, por, limit = Inf)
            if (length(p$i) == 0)
                next
            o <- order(p$i, signif(p$d, 10), p$j)
            i <- p$i[o]
            j <- p$j[o]
            nr <- sequence(rle(i)$lengths)
            pelne <- unique(i[nr == k])
            bierz <- nr <= k & i %in% pelne
            wynik[cbind(i[bierz], nr[bierz])] <- j[bierz]
            gotowe <- c(gotowe, pelne)
        }
        zostaly <- setdiff(zostaly, gotowe)
        r <- 2 * r
    }
    wynik
}

# Neighbour lists as pairs i -> j. Row-standardised weights: every neighbour
# of i has the weight 1 / (number of neighbours of i).
sasiedziKnn <- function(xyz, k) {
    m <- kSasiadow(xyz, k)
    list(i = rep(seq_len(nrow(m)), k), j = as.vector(m))
}

# Mean of the neighbours' values; NA for points without neighbours
srednieSasiadow <- function(z, s, n = length(z)) {
    ile <- tabulate(s$i, n)
    suma <- numeric(n)
    r <- rowsum(z[s$j], s$i)
    suma[as.integer(rownames(r))] <- r[, 1]
    ifelse(ile > 0, suma / ile, NA_real_)
}

# Moran's I with row-standardised weights and a permutation test. Points
# without neighbours take part in the mean and the variance only.
moranTest <- function(x, s, B) {
    n <- length(x)
    z <- x - mean(x)
    ile <- tabulate(s$i, n)
    n0 <- sum(ile > 0)
    m2 <- sum(z^2)
    # sum_i z_i * mean of z over the neighbours, as one sum over the pairs
    waga <- 1 / ile[s$i]
    statI <- function(v) (n / n0) * sum(v[s$i] * v[s$j] * waga) / m2
    I <- statI(z)
    perm <- vapply(seq_len(B), function(b) statI(z[sample.int(n)]), numeric(1))
    EI <- -1 / (n - 1)
    # two-sided; the tolerance counts permutations equal to the observed value
    p <- (1 + sum(abs(perm - EI) >= abs(I - EI) - 1e-12)) / (B + 1)
    list(I = I, EI = EI, sd = stats::sd(perm), z = (I - EI) / stats::sd(perm),
         p = p)
}

# Empirical variogram: half of the mean squared difference between the values
# in pairs of points, in distance classes of equal width up to maksOdl.
wariogram <- function(d, x, para, klasy, maksOdl) {
    ok <- d > 0 & d <= maksOdl
    kl <- ceiling(d[ok] / maksOdl * klasy)
    kw <- (x[para[ok, 1]] - x[para[ok, 2]])^2 / 2
    n <- tabulate(kl, klasy)
    w <- data.frame(klasa = seq_len(klasy), n = n)
    w$odl <- vapply(seq_len(klasy), function(k)
        if (n[k] > 0) mean(d[ok][kl == k]) else NA_real_, numeric(1))
    w$gamma <- vapply(seq_len(klasy), function(k)
        if (n[k] > 0) mean(kw[kl == k]) else NA_real_, numeric(1))
    w[n > 0, ]
}
