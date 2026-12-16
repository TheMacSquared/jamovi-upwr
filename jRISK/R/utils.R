# Pure computational core of jRISK. Everything here is UI-independent and
# covered by tests/testthat; the .b.R files only translate options to these
# calls and render the results.

# ---- lifetime models -------------------------------------------------------
# dist: 'exponential' (rate), 'gamma' (shape, rate), 'weibull' (shape, scale)

riskLtDensity <- function(t, dist, par) {
  switch(dist,
    exponential = dexp(t, par$rate),
    gamma       = dgamma(t, par$shape, par$rate),
    weibull     = dweibull(t, par$shape, par$scale))
}

riskLtCdf <- function(t, dist, par) {
  switch(dist,
    exponential = pexp(t, par$rate),
    gamma       = pgamma(t, par$shape, par$rate),
    weibull     = pweibull(t, par$shape, par$scale))
}

# reliability R(t) computed as the upper tail directly for stability
riskLtReliability <- function(t, dist, par) {
  switch(dist,
    exponential = pexp(t, par$rate, lower.tail = FALSE),
    gamma       = pgamma(t, par$shape, par$rate, lower.tail = FALSE),
    weibull     = pweibull(t, par$shape, par$scale, lower.tail = FALSE))
}

# hazard h(t) = f(t)/R(t); closed forms where they exist, log scale for gamma
riskLtHazard <- function(t, dist, par) {
  switch(dist,
    exponential = rep(par$rate, length(t)),
    weibull     = (par$shape / par$scale) * (t / par$scale)^(par$shape - 1),
    gamma       = exp(dgamma(t, par$shape, par$rate, log = TRUE) -
                      pgamma(t, par$shape, par$rate, lower.tail = FALSE,
                             log.p = TRUE)))
}

riskLtMTTF <- function(dist, par) {
  switch(dist,
    exponential = 1 / par$rate,
    gamma       = par$shape / par$rate,
    weibull     = par$scale * gamma(1 + 1 / par$shape))
}

riskLtMedian <- function(dist, par) {
  switch(dist,
    exponential = qexp(0.5, par$rate),
    gamma       = qgamma(0.5, par$shape, par$rate),
    weibull     = qweibull(0.5, par$shape, par$scale))
}

riskLtQuantile <- function(p, dist, par) {
  switch(dist,
    exponential = qexp(p, par$rate),
    gamma       = qgamma(p, par$shape, par$rate),
    weibull     = qweibull(p, par$shape, par$scale))
}

# 'constant' / 'increasing' / 'decreasing', by the shape parameter
riskLtHazardCharacter <- function(dist, par) {
  shape <- switch(dist,
    exponential = 1,
    gamma       = par$shape,
    weibull     = par$shape)
  if (shape == 1) 'constant'
  else if (shape > 1) 'increasing'
  else 'decreasing'
}

# ---- censored maximum likelihood (right censoring) -------------------------
# t: observed times, status: 1 = failure observed, 0 = right-censored.
# Parameters are optimized on the log scale so positivity needs no constraint;
# CIs come from the log-scale Hessian and are exponentiated back.

riskLtLogLik <- function(logpar, t, status, dist) {
  if (dist == "exponential") {
    rate <- exp(logpar[1])
    sum(status * dexp(t, rate, log = TRUE) +
        (1 - status) * pexp(t, rate, lower.tail = FALSE, log.p = TRUE))
  } else if (dist == "gamma") {
    shape <- exp(logpar[1]); rate <- exp(logpar[2])
    sum(status * dgamma(t, shape, rate, log = TRUE) +
        (1 - status) * pgamma(t, shape, rate, lower.tail = FALSE, log.p = TRUE))
  } else {
    shape <- exp(logpar[1]); scale <- exp(logpar[2])
    sum(status * dweibull(t, shape, scale, log = TRUE) +
        (1 - status) * pweibull(t, shape, scale, lower.tail = FALSE, log.p = TRUE))
  }
}

riskLtFit <- function(t, status, dist) {
  n <- length(t)
  events <- sum(status)
  fail <- function(msg)
    list(ok = FALSE, message = msg, dist = dist)
  if (events == 0)
    return(fail("noEvents"))

  if (dist == "exponential") {
    # closed-form MLE with censoring; var(log rate) = 1/events
    rate <- events / sum(t)
    logpar <- log(rate)
    seLog <- 1 / sqrt(events)
    singular <- FALSE
    k <- 1
  } else {
    tev <- t[status == 1]
    m <- mean(tev)
    v <- if (length(tev) > 1) var(tev) else NA
    start <- if (dist == "gamma") {
      if (is.na(v) || v <= 0) c(0, log(1 / max(m, 1e-6)))
      else log(c(max(m^2 / v, 0.1), max(m / v, 1e-6)))
    } else {
      log(c(1.2, max(m, 1e-6)))
    }
    opt <- try(suppressWarnings(
      optim(start, riskLtLogLik, t = t, status = status, dist = dist,
            control = list(fnscale = -1, maxit = 500),
            method = "BFGS", hessian = TRUE)), silent = TRUE)
    if (inherits(opt, "try-error") || opt$convergence != 0)
      return(fail("noConvergence"))
    logpar <- opt$par
    vc <- try(solve(-opt$hessian), silent = TRUE)
    if (inherits(vc, "try-error") || any(!is.finite(diag(vc))) || any(diag(vc) < 0)) {
      seLog <- rep(NA_real_, length(logpar))
      singular <- TRUE
    } else {
      seLog <- sqrt(diag(vc))
      singular <- FALSE
    }
    k <- length(logpar)
  }

  est <- exp(logpar)
  lower <- exp(logpar - 1.96 * seLog)
  upper <- exp(logpar + 1.96 * seLog)
  parNames <- switch(dist,
    exponential = "rate",
    gamma = c("shape", "rate"),
    weibull = c("shape", "scale"))
  names(est) <- names(lower) <- names(upper) <- parNames

  ll <- riskLtLogLik(logpar, t, status, dist)
  list(ok = TRUE, dist = dist, par = as.list(est),
       lower = as.list(lower), upper = as.list(upper),
       singular = singular, events = events, censored = n - events,
       logLik = ll, AIC = -2 * ll + 2 * k, BIC = -2 * ll + k * log(n))
}

# Kaplan-Meier curve via the survival package (right censoring)
riskKaplanMeier <- function(t, status) {
  sf <- survival::survfit(survival::Surv(t, status) ~ 1)
  med <- unname(quantile(sf, probs = 0.5)$quantile)
  list(time = sf$time, surv = sf$surv, nEvents = sum(sf$n.event),
       median = med)
}

# ---- fault tree (two-level AND/OR) -----------------------------------------
# Basic events with occurrence probabilities `probs` grouped into branches
# (`branch` a vector of branch ids); `innerGate`/`topGate` are "and"/"or".
# All events are assumed independent and distinct.

riskFtaBranchProb <- function(p, gate)
  if (gate == "and") prod(p) else 1 - prod(1 - p)

riskFtaTopProb <- function(probs, branch, innerGate, topGate) {
  bp <- vapply(split(probs, branch), riskFtaBranchProb, 0, gate = innerGate)
  riskFtaBranchProb(bp, topGate)
}

# occurrence function of the top event over basic-event indicators;
# minimal CUT sets of the tree are the minimal PATH sets of this function
riskFtaOccurrence <- function(branch, innerGate, topGate) {
  idx <- split(seq_along(branch), branch)
  function(x) {
    b <- vapply(idx, function(i)
      if (innerGate == "and") as.integer(all(x[i] == 1))
      else as.integer(any(x[i] == 1)), 0L)
    if (topGate == "and") as.integer(all(b == 1)) else as.integer(any(b == 1))
  }
}

# importance: drop in P(top) when event i is made impossible (p_i = 0)
riskFtaImportance <- function(probs, branch, innerGate, topGate) {
  top <- riskFtaTopProb(probs, branch, innerGate, topGate)
  vapply(seq_along(probs), function(i) {
    p0 <- probs
    p0[i] <- 0
    top - riskFtaTopProb(p0, branch, innerGate, topGate)
  }, 0)
}

# P(top) with shared basic events: `ev` maps every leaf to a distinct event
# (index into `pEv`), so a repeated label is the same event in several
# branches; exact by enumeration over the 2^m states of the distinct events
riskFtaTopProbShared <- function(pEv, ev, branch, innerGate, topGate) {
  st <- riskFtaSharedStates(pEv, ev, branch, innerGate, topGate)
  sum(st$pr[st$hit])
}

# the 2^m states once, vectorised: which states trigger the top event and
# their probabilities (apply() with closures, m + 1 times, took 18 s at m = 16)
riskFtaSharedStates <- function(pEv, ev, branch, innerGate, topGate) {
  m <- length(pEv)
  S <- riskAllStates(m)
  X <- S[, ev, drop = FALSE] == 1                       # leaves
  b <- vapply(split(seq_along(branch), branch), function(i) {
    k <- rowSums(X[, i, drop = FALSE])
    if (innerGate == "and") k == length(i) else k > 0
  }, logical(nrow(S)))
  if (is.null(dim(b))) b <- matrix(b, nrow = nrow(S))
  hit <- if (topGate == "and") rowSums(b) == ncol(b) else rowSums(b) > 0
  pr <- rep(1, nrow(S))
  for (j in seq_len(m)) pr <- pr * ifelse(S[, j] == 1, pEv[j], 1 - pEv[j])
  list(S = S, hit = hit, pr = pr)
}

# importance for shared events: drop in P(top) when distinct event i is
# made impossible; from the same states -- with p_i = 0 only states with
# x_i = 0 remain, each with probability pr / (1 - p_i)
riskFtaImportanceShared <- function(pEv, ev, branch, innerGate, topGate) {
  st <- riskFtaSharedStates(pEv, ev, branch, innerGate, topGate)
  top <- sum(st$pr[st$hit])
  vapply(seq_along(pEv), function(i) {
    off <- st$hit & st$S[, i] == 0
    without <- if (pEv[i] < 1) sum(st$pr[off]) / (1 - pEv[i]) else {
      p0 <- pEv; p0[i] <- 0
      riskFtaTopProbShared(p0, ev, branch, innerGate, topGate)
    }
    top - without
  }, 0)
}

# ---- system reliability ----------------------------------------------------
# A system is a structure function phi: {0,1}^n -> {0,1}, monotone for
# coherent systems. n <= 8 keeps full state enumeration exact and cheap.

riskPhiSeries <- function(n)
  function(x) as.integer(all(x == 1))

riskPhiParallel <- function(n)
  function(x) as.integer(any(x == 1))

riskPhiKofN <- function(n, k)
  function(x) as.integer(sum(x) >= k)

# m blocks in series, each block npb components in parallel;
# component index = (block - 1) * npb + position
riskPhiSeriesParallel <- function(m, npb)
  function(x) {
    blocks <- matrix(x, nrow = npb, ncol = m)
    as.integer(all(colSums(blocks) >= 1))
  }

# m branches in parallel, each branch npb components in series
riskPhiParallelSeries <- function(m, npb)
  function(x) {
    branches <- matrix(x, nrow = npb, ncol = m)
    as.integer(any(colSums(branches) == npb))
  }

# two-level structure with arbitrary group sizes (components assigned to
# groups consecutively): inner gate within each group, outer gate across
# groups; "series" = all must work, "parallel" = at least one must work,
# "koutofn" (inner only) = at least k components of the group must work
riskPhiTwoLevel <- function(groupSizes, inner, outer, k = NULL) {
  ends <- cumsum(groupSizes)
  starts <- c(1, head(ends, -1) + 1)
  function(x) {
    g <- vapply(seq_along(groupSizes), function(j) {
      xs <- x[starts[j]:ends[j]]
      if (inner == "series") as.integer(all(xs == 1))
      else if (inner == "koutofn") as.integer(sum(xs) >= k)
      else as.integer(any(xs == 1))
    }, 0L)
    if (outer == "series") as.integer(all(g == 1)) else as.integer(any(g == 1))
  }
}

# P(at least k of the independent components work) for unequal r
# (Poisson-binomial distribution by dynamic programming)
riskKofNReliability <- function(r, k) {
  dp <- 1
  for (ri in r)
    dp <- c(dp * (1 - ri), 0) + c(0, dp * ri)
  sum(dp[(k + 1):length(dp)])
}

# closed-form reliability of the two-level structure (independent components);
# unlike the enumeration this scales to any component count
riskTwoLevelReliability <- function(r, groupSizes, inner, outer, k = NULL) {
  ends <- cumsum(groupSizes)
  starts <- c(1, head(ends, -1) + 1)
  gRel <- vapply(seq_along(groupSizes), function(j) {
    rs <- r[starts[j]:ends[j]]
    if (inner == "series") prod(rs)
    else if (inner == "koutofn") riskKofNReliability(rs, k)
    else 1 - prod(1 - rs)
  }, 0)
  if (outer == "series") prod(gRel) else 1 - prod(1 - gRel)
}

# common cause as one extra element in series with the whole system:
# the system works only if the shared cause (probability q) does not occur;
# the extra element is the last component, x[n + 1]
riskPhiWithCommonCause <- function(phi, n)
  function(x) as.integer(x[n + 1] == 1 && phi(x[seq_len(n)]) == 1)

# 5-component bridge: e1: S-A, e2: A-T, e4: S-B, e5: B-T, e3: A-B (crossover);
# minimal paths {1,2}, {4,5}, {1,3,5}, {4,3,2}
riskPhiBridge <- function()
  function(x) {
    as.integer((x[1] & x[2]) | (x[4] & x[5]) |
               (x[1] & x[3] & x[5]) | (x[4] & x[3] & x[2]))
  }

riskAllStates <- function(n)
  as.matrix(expand.grid(rep(list(0:1), n)))[, n:1, drop = FALSE]

# exact system reliability by enumeration over all 2^n states
riskSystemReliability <- function(phi, r) {
  n <- length(r)
  states <- riskAllStates(n)
  total <- 0
  for (i in seq_len(nrow(states))) {
    x <- states[i, ]
    if (phi(x) == 1)
      total <- total + prod(ifelse(x == 1, r, 1 - r))
  }
  total
}

# state table: every state vector with phi and its probability
riskStateTable <- function(phi, r) {
  n <- length(r)
  states <- riskAllStates(n)
  data.frame(
    state = apply(states, 1, paste, collapse = ""),
    phi = apply(states, 1, function(x) phi(x)),
    prob = apply(states, 1, function(x) prod(ifelse(x == 1, r, 1 - r))))
}

# minimal path sets: minimal component sets whose joint working makes phi = 1
riskMinimalPaths <- function(phi, n) {
  sets <- list()
  for (i in seq_len(2^n - 1)) {
    members <- which(bitwAnd(i, 2^(0:(n - 1))) > 0)
    x <- integer(n); x[members] <- 1
    if (phi(x) != 1) next
    minimal <- TRUE
    for (j in members) {
      y <- x; y[j] <- 0
      if (phi(y) == 1) { minimal <- FALSE; break }
    }
    if (minimal) sets[[length(sets) + 1]] <- members
  }
  sets
}

# minimal cut sets: minimal component sets whose joint failure makes phi = 0
riskMinimalCuts <- function(phi, n) {
  sets <- list()
  for (i in seq_len(2^n - 1)) {
    members <- which(bitwAnd(i, 2^(0:(n - 1))) > 0)
    x <- rep(1L, n); x[members] <- 0
    if (phi(x) != 0) next
    minimal <- TRUE
    for (j in members) {
      y <- x; y[j] <- 1
      if (phi(y) == 0) { minimal <- FALSE; break }
    }
    if (minimal) sets[[length(sets) + 1]] <- members
  }
  sets
}

# reliability block diagram layout: boxes (component rectangles with labels)
# and edges (connector segments) in abstract coordinates for ggplot
riskDiagramLayout <- function(structure, n, m = NULL, npb = NULL, r = NULL) {
  boxW <- 0.9
  boxH <- 0.55
  boxes <- NULL
  edges <- NULL

  addBox <- function(x, y, i)
    rbind(boxes, data.frame(
      x = x, y = y,
      label = if (is.null(r)) as.character(i)
              else paste(i, "\n", format(r[i], digits = 3), sep = ""),
      name = as.character(i),
      rel = if (is.null(r)) NA_real_ else r[i]))
  addEdge <- function(x, y, xend, yend)
    rbind(edges, data.frame(x = x, y = y, xend = xend, yend = yend))

  if (structure %in% c("series")) {
    for (i in seq_len(n)) {
      boxes <- addBox(1.5 * i, 0, i)
      if (i > 1)
        edges <- addEdge(1.5 * (i - 1) + boxW / 2, 0, 1.5 * i - boxW / 2, 0)
    }
    edges <- addEdge(1.5 - boxW / 2 - 0.6, 0, 1.5 - boxW / 2, 0)
    edges <- addEdge(1.5 * n + boxW / 2, 0, 1.5 * n + boxW / 2 + 0.6, 0)

  } else if (structure %in% c("parallel", "koutofn")) {
    ys <- rev(seq_len(n)) - (n + 1) / 2
    xL <- 0.4
    xR <- 2.6
    for (i in seq_len(n)) {
      boxes <- addBox(1.5, ys[i], i)
      edges <- addEdge(xL, ys[i], 1.5 - boxW / 2, ys[i])
      edges <- addEdge(1.5 + boxW / 2, ys[i], xR, ys[i])
    }
    edges <- addEdge(xL, min(ys), xL, max(ys))
    edges <- addEdge(xR, min(ys), xR, max(ys))
    edges <- addEdge(xL - 0.6, 0, xL, 0)
    edges <- addEdge(xR, 0, xR + 0.6, 0)

  } else if (structure == "seriesParallel") {
    # m blocks in series, npb parallel components per block
    idx <- 0
    for (b in seq_len(m)) {
      xC <- 2.6 * b
      xL <- xC - 1.1
      xR <- xC + 1.1
      ys <- rev(seq_len(npb)) - (npb + 1) / 2
      for (j in seq_len(npb)) {
        idx <- idx + 1
        boxes <- addBox(xC, ys[j], idx)
        edges <- addEdge(xL, ys[j], xC - boxW / 2, ys[j])
        edges <- addEdge(xC + boxW / 2, ys[j], xR, ys[j])
      }
      edges <- addEdge(xL, min(ys), xL, max(ys))
      edges <- addEdge(xR, min(ys), xR, max(ys))
      if (b > 1)
        edges <- addEdge(2.6 * (b - 1) + 1.1, 0, xL, 0)
    }
    edges <- addEdge(2.6 - 1.1 - 0.6, 0, 2.6 - 1.1, 0)
    edges <- addEdge(2.6 * m + 1.1, 0, 2.6 * m + 1.1 + 0.6, 0)

  } else if (structure == "parallelSeries") {
    # m parallel branches, npb series components per branch
    ys <- rev(seq_len(m)) - (m + 1) / 2
    xL <- 0.4
    xR <- 1.5 * npb + 1.1
    idx <- 0
    for (b in seq_len(m)) {
      for (j in seq_len(npb)) {
        idx <- idx + 1
        xC <- 1.5 * j + 0.5
        boxes <- addBox(xC, ys[b], idx)
        if (j > 1)
          edges <- addEdge(1.5 * (j - 1) + 0.5 + boxW / 2, ys[b], xC - boxW / 2, ys[b])
      }
      edges <- addEdge(xL, ys[b], 2 - boxW / 2, ys[b])
      edges <- addEdge(1.5 * npb + 0.5 + boxW / 2, ys[b], xR, ys[b])
    }
    edges <- addEdge(xL, min(ys), xL, max(ys))
    edges <- addEdge(xR, min(ys), xR, max(ys))
    edges <- addEdge(xL - 0.6, 0, xL, 0)
    edges <- addEdge(xR, 0, xR + 0.6, 0)

  } else if (structure == "bridge") {
    # nodes: S(0,0), A(2,1), B(2,-1), T(4,0); e3 is the A-B crossover
    boxes <- addBox(1, 1, 1)     # e1: S-A
    boxes <- addBox(3, 1, 2)     # e2: A-T
    boxes <- addBox(2, 0, 3)     # e3: A-B
    boxes <- addBox(1, -1, 4)    # e4: S-B
    boxes <- addBox(3, -1, 5)    # e5: B-T
    edges <- addEdge(0, 0, 0.4, 1)                       # S up
    edges <- addEdge(0.4, 1, 1 - boxW / 2, 1)
    edges <- addEdge(1 + boxW / 2, 1, 3 - boxW / 2, 1)   # A rail
    edges <- addEdge(3 + boxW / 2, 1, 3.6, 1)
    edges <- addEdge(3.6, 1, 4, 0)                       # to T
    edges <- addEdge(0, 0, 0.4, -1)                      # S down
    edges <- addEdge(0.4, -1, 1 - boxW / 2, -1)
    edges <- addEdge(1 + boxW / 2, -1, 3 - boxW / 2, -1) # B rail
    edges <- addEdge(3 + boxW / 2, -1, 3.6, -1)
    edges <- addEdge(3.6, -1, 4, 0)
    edges <- addEdge(2, 1, 2, boxH / 2)                  # A to e3
    edges <- addEdge(2, -boxH / 2, 2, -1)                # e3 to B
    edges <- addEdge(-0.6, 0, 0, 0)
    edges <- addEdge(4, 0, 4.6, 0)
  }

  list(boxes = boxes, edges = edges, boxW = boxW, boxH = boxH)
}

# block-diagram layout for the two-level structure with arbitrary group
# sizes and optional custom component labels (data mode of relsystem)
riskDiagramLayoutTwoLevel <- function(groupSizes, inner, outer,
                                      r = NULL, labels = NULL) {
  n <- sum(groupSizes)
  if (is.null(labels))
    labels <- as.character(seq_len(n))
  boxW <- 0.9
  boxH <- 0.55
  mkLabel <- function(i)
    if (is.null(r)) labels[i]
    else paste(labels[i], "\n", format(r[i], digits = 3), sep = "")
  boxes <- NULL
  edges <- NULL
  addBox <- function(x, y, i)
    rbind(boxes, data.frame(x = x, y = y, label = mkLabel(i), name = labels[i],
                            rel = if (is.null(r)) NA_real_ else r[i]))
  addEdge <- function(x, y, xend, yend)
    rbind(edges, data.frame(x = x, y = y, xend = xend, yend = yend))

  # degenerate cases collapse to a flat series / parallel of all components
  if (inner == "series" && outer == "series") {
    for (i in seq_len(n)) {
      boxes <- addBox(1.5 * i, 0, i)
      if (i > 1)
        edges <- addEdge(1.5 * (i - 1) + boxW / 2, 0, 1.5 * i - boxW / 2, 0)
    }
    edges <- addEdge(1.5 - boxW / 2 - 0.6, 0, 1.5 - boxW / 2, 0)
    edges <- addEdge(1.5 * n + boxW / 2, 0, 1.5 * n + boxW / 2 + 0.6, 0)
  } else if (inner == "parallel" && outer == "parallel") {
    ys <- rev(seq_len(n)) - (n + 1) / 2
    xL <- 0.4; xR <- 2.6
    for (i in seq_len(n)) {
      boxes <- addBox(1.5, ys[i], i)
      edges <- addEdge(xL, ys[i], 1.5 - boxW / 2, ys[i])
      edges <- addEdge(1.5 + boxW / 2, ys[i], xR, ys[i])
    }
    edges <- addEdge(xL, min(ys), xL, max(ys))
    edges <- addEdge(xR, min(ys), xR, max(ys))
    edges <- addEdge(xL - 0.6, 0, xL, 0)
    edges <- addEdge(xR, 0, xR + 0.6, 0)
  } else if (outer == "series") {
    # parallel groups chained in series, group j drawn as a stacked block
    idx <- 0
    xPos <- 0
    for (j in seq_along(groupSizes)) {
      sz <- groupSizes[j]
      xC <- xPos + 1.3
      xL <- xC - 1.1; xR <- xC + 1.1
      ys <- rev(seq_len(sz)) - (sz + 1) / 2
      for (k in seq_len(sz)) {
        idx <- idx + 1
        boxes <- addBox(xC, ys[k], idx)
        edges <- addEdge(xL, ys[k], xC - boxW / 2, ys[k])
        edges <- addEdge(xC + boxW / 2, ys[k], xR, ys[k])
      }
      edges <- addEdge(xL, min(ys), xL, max(ys))
      edges <- addEdge(xR, min(ys), xR, max(ys))
      if (j > 1)
        edges <- addEdge(xPos - 0.2, 0, xL, 0)
      xPos <- xR + 0.2
    }
    edges <- addEdge(0.2 - 0.6, 0, 0.2, 0)
    edges <- addEdge(xPos - 0.2, 0, xPos + 0.4, 0)
  } else {
    # series branches stacked in parallel, branch j has its own length
    ys <- rev(seq_along(groupSizes)) - (length(groupSizes) + 1) / 2
    maxLen <- max(groupSizes)
    xL <- 0.4
    xR <- 1.5 * maxLen + 1.1
    idx <- 0
    for (j in seq_along(groupSizes)) {
      sz <- groupSizes[j]
      for (k in seq_len(sz)) {
        idx <- idx + 1
        xC <- 1.5 * k + 0.5
        boxes <- addBox(xC, ys[j], idx)
        if (k > 1)
          edges <- addEdge(1.5 * (k - 1) + 0.5 + boxW / 2, ys[j], xC - boxW / 2, ys[j])
      }
      edges <- addEdge(xL, ys[j], 2 - boxW / 2, ys[j])
      edges <- addEdge(1.5 * sz + 0.5 + boxW / 2, ys[j], xR, ys[j])
    }
    edges <- addEdge(xL, min(ys), xL, max(ys))
    edges <- addEdge(xR, min(ys), xR, max(ys))
    edges <- addEdge(xL - 0.6, 0, xL, 0)
    edges <- addEdge(xR, 0, xR + 0.6, 0)
  }

  list(boxes = boxes, edges = edges, boxW = boxW, boxH = boxH)
}

# Birnbaum importance: B_j = dR/dr_j = R(component j perfect) - R(j failed);
# relFun maps a reliability vector to the system reliability, so the same
# helper serves enumeration-based and closed-form structures
riskBirnbaum <- function(relFun, r) {
  vapply(seq_along(r), function(j) {
    r1 <- r; r1[j] <- 1
    r0 <- r; r0[j] <- 0
    relFun(r1) - relFun(r0)
  }, 0)
}

# upper one-sided Clopper-Pearson bound for p after k successes in n trials;
# for k = 0 it reduces to 1 - alpha^(1/n) (zero-failure demonstration)
riskUpperBound <- function(k, n, conf = 0.95) {
  if (k >= n) return(1)
  stats::qbeta(conf, k + 1, n - k)
}

# per-row case weights for the frequency analyses: an explicit count
# variable first, then jamovi data weights (Data > Weights), else 1 per row
riskCaseWeights <- function(data, countVar) {
  if (!is.null(countVar))
    return(list(w = jmvcore::toNumeric(data[[countVar]]),
                source = "counts", name = countVar))
  w <- attr(data, "jmv-weights", exact = TRUE)
  if (!is.null(w))
    return(list(w = as.numeric(w), source = "weights",
                name = attr(data, "jmv-weights-name", exact = TRUE)))
  list(w = rep(1, nrow(data)), source = "rows", name = NULL)
}

# append one series element (e.g. the common cause) at the system exit of a
# block-diagram layout; every layout leaves the system at y = 0 on the right
riskDiagramAppendSeries <- function(layout, name, rel = NA_real_) {
  label <- if (is.na(rel)) name else paste(name, "\n", format(rel, digits = 3), sep = "")
  w <- layout$boxW
  xExit <- max(layout$edges$xend, layout$edges$x)
  xC <- xExit + w / 2 + 0.3
  layout$boxes <- rbind(layout$boxes,
                        data.frame(x = xC, y = 0, label = label, name = name, rel = rel))
  layout$edges <- rbind(layout$edges,
    data.frame(x = xExit, y = 0, xend = xC - w / 2, yend = 0),
    data.frame(x = xC + w / 2, y = 0, xend = xC + w / 2 + 0.6, yend = 0))
  layout
}

# coherence: phi monotone in every argument and every component relevant
riskCoherence <- function(phi, n) {
  states <- riskAllStates(n)
  monotone <- TRUE
  relevant <- rep(FALSE, n)
  for (i in seq_len(nrow(states))) {
    x <- states[i, ]
    fx <- phi(x)
    for (j in seq_len(n)) {
      if (x[j] == 0) {
        y <- x; y[j] <- 1
        fy <- phi(y)
        if (fy < fx) monotone <- FALSE
        if (fy != fx) relevant[j] <- TRUE
      }
    }
  }
  list(monotone = monotone, relevant = relevant,
       coherent = monotone && all(relevant))
}

# natural frequencies of a 2x2 table (cells: AB, AnotB, notAB, notAnotB):
# the smallest base 10^k (1000 ... maxBase) giving whole numbers in every
# cell; otherwise base 1000 with cells rounded half up and margins summed
# from the rounded cells, so the table stays additive
riskNaturalFreq <- function(cells, n, maxBase = 1e5) {
  whole <- function(x) all(abs(x - round(x)) < 1e-9)
  base <- 1000
  while (base <= maxBase) {
    if (whole(cells * base / n))
      return(list(base = base, cells = round(cells * base / n), rounded = FALSE))
    base <- base * 10
  }
  list(base = 1000, cells = floor(cells * 1000 / n + 0.5), rounded = TRUE)
}

# risk comparison of B between A and its complement
riskCompare <- function(nAB, nAnB, nnAB, nnAnB) {
  pBgA <- if (nAB + nAnB > 0) nAB / (nAB + nAnB) else NA
  pBgnA <- if (nnAB + nnAnB > 0) nnAB / (nnAB + nnAnB) else NA
  list(pBgA = pBgA, pBgnA = pBgnA, rd = pBgA - pBgnA,
       rr = if (!is.na(pBgnA) && pBgnA > 0) pBgA / pBgnA else NA)
}

# --- block-diagram drawing helpers --------------------------------------------

# mix colour a into colour b; t = share of a
riskMixColour <- function(a, b, t) {
  x <- grDevices::col2rgb(a)
  y <- grDevices::col2rgb(b)
  z <- t * x + (1 - t) * y
  grDevices::rgb(z[1, ], z[2, ], z[3, ], maxColorValue = 255)
}

# relative luminance (WCAG), used to tell a dark background from a light one
riskLuminance <- function(col) {
  v <- grDevices::col2rgb(col)[, 1] / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(c(0.2126, 0.7152, 0.0722) * v)
}

# drawing extents of a layout and the box half-sizes used to draw it: boxes
# grow with the longest label (at most 0.55, which keeps every layout's rails
# and neighbours clear) and with wrapped label lines (parallel rows are 1 apart)
riskDiagramGeometry <- function(layout) {
  b <- layout$boxes
  e <- layout$edges
  lines <- strsplit(as.character(b$name), "\n", fixed = TRUE)
  maxChars <- max(vapply(lines, function(l) max(nchar(l)), 0))
  nLines <- max(lengths(lines))
  w <- min(0.55, max(layout$boxW / 2, 0.11 + 0.042 * maxChars))
  h <- min(0.42, 0.30 + 0.07 * (nLines - 1))
  list(w = w, h = h, maxChars = maxChars, nLines = nLines,
       xr = diff(range(c(e$x, e$xend, b$x - w, b$x + w))),
       yr = diff(range(c(e$y, e$yend, b$y - h, b$y + h))))
}

# image size (px at 72 ppi): about 75 px per layout unit, so text keeps a
# readable size; wide diagrams get a wider image (620-900 px), and the
# height follows the drawing (coord_fixed would leave empty bands otherwise)
riskDiagramSize <- function(layout) {
  g <- riskDiagramGeometry(layout)
  width <- round(min(max(g$xr * 75 + 40, 620), 900))
  k <- min((width - 40) / g$xr, 80)
  height <- round(min(max(g$yr * k + 40, 150), 480))
  list(width = width, height = height)
}

# rounded rectangles as polygon outlines, one id per box (geom_rect has no
# corner radius)
riskRoundRects <- function(x, y, w, h, rad = 0.06, n = 6) {
  do.call(rbind, lapply(seq_along(x), function(i) {
    cx <- x[i] + c(w - rad, -w + rad, -w + rad, w - rad)
    cy <- y[i] + c(h - rad, h - rad, -h + rad, -h + rad)
    a0 <- c(0, pi / 2, pi, 3 * pi / 2)
    pts <- do.call(rbind, lapply(1:4, function(q) {
      t <- seq(a0[q], a0[q] + pi / 2, length.out = n)
      data.frame(px = cx[q] + rad * cos(t), py = cy[q] + rad * sin(t))
    }))
    pts$id <- i
    pts
  }))
}

# ---- fault-tree drawing (lecture convention, analiza-ryzyka 09) -------------
# Events with a gate: rounded rectangle, a short stem, the gate symbol below
# (AND: flat base + semicircle; OR: shield), "AND"/"OR" written inside and the
# event probability to the right of the gate. Basic events: circle with a
# short symbol inside, the label below, the probability under the label.
# Children hang on an orthogonal bus. Units are image pixels, y grows down.

riskFtaFmtP <- function(x) {
  d <- ifelse(x > 0 & x < 0.01, pmax(3, pmin(12, ceiling(-log10(x)) + 2)), 3)
  s <- vapply(seq_along(x), function(i) formatC(x[i], format = "f", digits = d[i]), "")
  sub("\\.$", "", sub("0+$", "", s))
}

# symbol inside a basic-event circle: the label itself when it is short,
# otherwise E1, E2, ... numbered over distinct events (a shared event keeps
# one symbol wherever it appears)
riskFtaSymbols <- function(labels) {
  u <- unique(labels)
  sym <- if (all(nchar(u) <= 3)) u else paste("E", seq_along(u), sep = "")
  sym[match(labels, u)]
}

riskFtaGeometry <- function()
  list(sx = 118, sy = 132, bw = 132, bh = 44, gw = 44, gh = 34, r = 23,
       padL = 16, padR = 24, padT = 10, lab = 12, sym = 15, wrap = 15)

# ---- fault tree of any depth -------------------------------------------------
# A tree is a data frame of nodes in depth-first order (a parent always comes
# before its children, children keep their input order): id, parent (NA for
# the top event), kind ("gate" / "leaf"), label, gate ("AND", "OR" or "k/n"),
# k (inputs that must occur), ev (index of the distinct basic event behind a
# leaf; a shared event appears as several leaves with one ev), p, depth.

# gate keyword -> list(gate label, k); NULL if not understood
riskFtaParseGate <- function(g, n) {
  s <- toupper(gsub("[[:space:]]", "", g))
  if (s %in% c("AND", "I", "ORAZ", "∩")) return(list(gate = "AND", k = n))
  if (s %in% c("OR", "LUB", "∪")) return(list(gate = "OR", k = 1L))
  m <- regmatches(s, regexec("^([0-9]+)(/|Z|OF)([0-9]+)$", s))[[1]]
  if (length(m) == 4)
    return(list(gate = paste(m[2], "/", m[4], sep = ""), k = as.integer(m[2]),
                n = as.integer(m[4])))
  NULL
}

# tree from a node table: one row per node, `parent` empty for the top event,
# `gate` filled for events developed by a gate, `p` for basic events. Returns
# list(tree, pEv, evLabels) or list(error = message).
riskFtaFromNodes <- function(name, parent, gate, p, shared = FALSE) {
  clean <- function(x) { x <- trimws(as.character(x)); x[!is.na(x) & x == ""] <- NA; x }
  name <- clean(name); parent <- clean(parent); gate <- clean(gate)
  p <- suppressWarnings(as.numeric(p))
  keep <- !is.na(name)
  name <- name[keep]; parent <- parent[keep]; gate <- gate[keep]; p <- p[keep]
  err <- function(...) list(error = paste(..., sep = ""))
  if (length(name) == 0)
    return(err("Brak wierszy z nazwą węzła."))
  isGate <- !is.na(gate)
  gNames <- name[isGate]
  if (!any(isGate))
    return(err("Żaden wiersz nie ma bramki: zdarzenie szczytowe i zdarzenia pośrednie ",
               "potrzebują bramki (AND, OR albo k/n)."))
  if (anyDuplicated(gNames))
    return(err("Zdarzenie z bramką opisane w kilku wierszach: ",
               paste(unique(gNames[duplicated(gNames)]), collapse = ", "), "."))
  clash <- intersect(name[!isGate], gNames)
  if (length(clash))
    return(err("Ta sama nazwa jest zdarzeniem z bramką i zdarzeniem bazowym: ",
               paste(clash, collapse = ", "), "."))
  roots <- which(is.na(parent))
  if (length(roots) == 0)
    return(err("Brak zdarzenia szczytowego: jeden wiersz (z bramką) musi mieć pusty rodzic."))
  if (length(roots) > 1)
    return(err("Pusty rodzic ma kilka wierszy (", paste(name[roots], collapse = ", "),
               "); zdarzenie szczytowe może być tylko jedno."))
  if (!isGate[roots])
    return(err("Zdarzenie szczytowe (", name[roots], ") musi mieć bramkę."))
  badPar <- setdiff(parent[!is.na(parent)], gNames)
  if (length(badPar))
    return(err("Rodzic bez własnego wiersza z bramką: ", paste(badPar, collapse = ", "), "."))
  pair <- paste(name, parent, sep = "\r")
  if (anyDuplicated(pair[!is.na(parent)]))
    return(err("To samo zdarzenie wpisane dwa razy pod tym samym rodzicem: ",
               paste(unique(name[duplicated(pair)]), collapse = ", "), "."))
  # every chain of parents must reach the top event
  for (g in gNames) {
    cur <- g
    for (step in seq_len(length(gNames) + 1)) {
      up <- parent[isGate & name == cur]
      if (is.na(up)) break
      cur <- up
    }
    if (!is.na(parent[isGate & name == cur]))
      return(err("Cykl w drzewie: zdarzenie ", g, " jest pośrednio swoim własnym rodzicem."))
  }
  leaf <- which(!isGate)
  if (any(is.na(p[leaf])))
    return(err("Brak prawdopodobieństwa zdarzenia bazowego: ",
               paste(unique(name[leaf][is.na(p[leaf])]), collapse = ", "), "."))
  if (any(p[leaf] < 0 | p[leaf] > 1))
    return(err("Prawdopodobieństwa zdarzeń muszą być w przedziale [0, 1]."))
  lNames <- name[leaf]
  if (anyDuplicated(lNames)) {
    dup <- unique(lNames[duplicated(lNames)])
    if (!shared)
      return(err("Powtórzona etykieta zdarzenia (", paste(dup, collapse = ", "),
                 ") — możliwa wspólna przyczyna lub podwójne liczenie; ",
                 "naiwny rachunek przy założeniu niezależności byłby błędny. ",
                 "Jeśli to to samo zdarzenie, zaznacz „Powtórzona etykieta = to samo zdarzenie”."))
    bad <- dup[vapply(dup, function(d) diff(range(p[leaf][lNames == d])) > 1e-12, TRUE)]
    if (length(bad))
      return(err("Powtórzone zdarzenie ma różne prawdopodobieństwa w różnych wierszach: ",
                 paste(bad, collapse = ", "), "."))
  }
  evLabels <- unique(lNames)
  pEv <- p[leaf][!duplicated(lNames)]

  rows <- list()
  build <- function(i, par, depth) {
    id <- length(rows) + 1
    if (isGate[i]) {
      ch <- which(!is.na(parent) & parent == name[i])
      if (length(ch) == 0)
        stop(paste("Zdarzenie ", name[i], " ma bramkę, ale żadnego wiersza z nim jako rodzicem.", sep = ""))
      gt <- riskFtaParseGate(gate[i], length(ch))
      if (is.null(gt))
        stop(paste("Nieznana bramka „", gate[i], "” przy ", name[i],
                   " (dozwolone: AND, OR albo k/n, np. 2/3).", sep = ""))
      if (!is.null(gt$n) && (gt$n != length(ch) || gt$k < 1 || gt$k > gt$n))
        stop(paste("Bramka ", gt$gate, " przy ", name[i], ": liczba wejść to ", length(ch),
                   ", a k/n wymaga n = liczba wejść i 1 ≤ k ≤ n.", sep = ""))
      rows[[id]] <<- data.frame(id = id, parent = par, kind = "gate", label = name[i],
                                gate = gt$gate, k = gt$k, ev = NA_integer_, p = NA_real_,
                                depth = depth)
      for (c in ch) build(c, id, depth + 1)
    } else {
      ev <- match(name[i], evLabels)
      rows[[id]] <<- data.frame(id = id, parent = par, kind = "leaf", label = name[i],
                                gate = NA_character_, k = NA_integer_, ev = ev,
                                p = pEv[ev], depth = depth)
    }
  }
  res <- tryCatch({ build(roots, NA_integer_, 0); NULL },
                  error = function(e) conditionMessage(e))
  if (!is.null(res))
    return(err(res))
  list(tree = do.call(rbind, rows), pEv = pEv, evLabels = evLabels)
}

# the two-level model (events grouped into branches) as a tree; a branch with
# a single event hangs that event directly under the top gate
riskFtaFromBranches <- function(labels, probs, branch, innerGate, topGate,
                                topLabel = "Zdarzenie szczytowe") {
  branches <- unique(branch)
  evLabels <- unique(labels)
  nb <- length(branches)
  rows <- list(data.frame(id = 1L, parent = NA_integer_, kind = "gate", label = topLabel,
                          gate = topGate, k = if (topGate == "AND") nb else 1L,
                          ev = NA_integer_, p = NA_real_, depth = 0))
  leafRow <- function(j, par, depth)
    data.frame(id = length(rows) + 1L, parent = par, kind = "leaf", label = labels[j],
               gate = NA_character_, k = NA_integer_, ev = match(labels[j], evLabels),
               p = probs[j], depth = depth)
  for (b in branches) {
    i <- which(branch == b)
    if (length(i) == 1) {
      rows[[length(rows) + 1]] <- leafRow(i, 1L, 1)
    } else {
      gid <- length(rows) + 1L
      rows[[gid]] <- data.frame(id = gid, parent = 1L, kind = "gate", label = b,
                                gate = innerGate, k = if (innerGate == "AND") length(i) else 1L,
                                ev = NA_integer_, p = NA_real_, depth = 1)
      for (j in i) rows[[length(rows) + 1]] <- leafRow(j, gid, 2)
    }
  }
  list(tree = do.call(rbind, rows), pEv = probs[!duplicated(labels)], evLabels = evLabels)
}

# probability of every node; exact by recursion when every basic event appears
# once (independent inputs), otherwise by enumerating the 2^m event states
riskFtaNodeProbs <- function(tree, pEv) {
  n <- nrow(tree)
  out <- numeric(n)
  leaves <- tree$kind == "leaf"
  if (!anyDuplicated(tree$ev[leaves])) {
    for (i in rev(seq_len(n))) {
      out[i] <- if (leaves[i]) pEv[tree$ev[i]]
                else riskKofNReliability(out[which(tree$parent == i)], tree$k[i])
    }
    return(out)
  }
  st <- riskFtaTreeStates(tree, pEv)
  colSums(st$V * st$pr)
}

# node indicators over all 2^m states of the distinct events (states x nodes)
# and the state probabilities
riskFtaTreeStates <- function(tree, pEv) {
  m <- length(pEv)
  S <- riskAllStates(m)
  V <- matrix(FALSE, nrow(S), nrow(tree))
  for (i in rev(seq_len(nrow(tree)))) {
    V[, i] <- if (tree$kind[i] == "leaf") S[, tree$ev[i]] == 1
              else rowSums(V[, which(tree$parent == i), drop = FALSE]) >= tree$k[i]
  }
  pr <- rep(1, nrow(S))
  for (j in seq_len(m)) pr <- pr * ifelse(S[, j] == 1, pEv[j], 1 - pEv[j])
  list(V = V, pr = pr)
}

# top-event indicator over the distinct basic events (for minimal cut sets)
riskFtaTreeOccurrence <- function(tree) {
  ord <- rev(seq_len(nrow(tree)))
  function(x) {
    v <- logical(nrow(tree))
    for (i in ord)
      v[i] <- if (tree$kind[i] == "leaf") x[tree$ev[i]] == 1
              else sum(v[which(tree$parent == i)]) >= tree$k[i]
    as.integer(v[1])
  }
}

# Birnbaum importance (9.9): P(TOP) with event i certain minus P(TOP) with
# event i impossible; critical importance is p_i * I_B / P(TOP) (9.10)
riskFtaTreeBirnbaum <- function(tree, pEv)
  vapply(seq_along(pEv), function(i) {
    p1 <- pEv; p1[i] <- 1
    p0 <- pEv; p0[i] <- 0
    riskFtaNodeProbs(tree, p1)[1] - riskFtaNodeProbs(tree, p0)[1]
  }, 0)

# rare-event approximation and its lower bound (9.7): sum of P(K_j), minus
# the pairwise intersections; independent events, so P(K_j ∩ K_k) is the
# product over the union of both cut sets
riskFtaCutBounds <- function(cuts, pEv) {
  pk <- vapply(cuts, function(s) prod(pEv[s]), 0)
  pairs <- 0
  m <- length(cuts)
  if (m > 1)
    for (j in 1:(m - 1)) for (k in (j + 1):m)
      pairs <- pairs + prod(pEv[union(cuts[[j]], cuts[[k]])])
  list(upper = sum(pk), lower = sum(pk) - pairs)
}

# importance: drop in P(top) when distinct event i is made impossible
riskFtaTreeImportance <- function(tree, pEv) {
  top <- riskFtaNodeProbs(tree, pEv)[1]
  vapply(seq_along(pEv), function(i) {
    p0 <- pEv
    p0[i] <- 0
    top - riskFtaNodeProbs(tree, p0)[1]
  }, 0)
}

# tree as nodes + edges for drawing; `tree$p` must hold every node's
# probability (leaves: the event, gates: the event the gate develops)
riskFtaTreeLayout <- function(tree) {
  G <- riskFtaGeometry()
  N <- tree
  n <- nrow(N)
  leaves <- N$kind == "leaf"
  N$sym <- NA_character_
  N$sym[leaves] <- riskFtaSymbols(N$label[leaves])
  # leaves take consecutive columns in depth-first order, a gate stands over
  # the middle of its children
  N$col <- NA_real_
  N$col[leaves] <- seq_len(sum(leaves)) - 0.5
  for (i in rev(which(!leaves))) {
    cc <- N$col[N$parent %in% i]
    N$col[i] <- (min(cc) + max(cc)) / 2
  }
  slots <- sum(leaves)
  N$x <- G$padL + N$col * G$sx
  N$y <- G$padT + N$depth * G$sy

  # orthogonal edges: gate bottom -> bus -> child top
  E <- do.call(rbind, lapply(which(!leaves), function(g) {
    ch <- N[N$parent %in% g, ]
    yb <- N$y[g] + G$bh + 8 + G$gh
    bus <- N$y[g] + G$sy - 16
    rbind(data.frame(x = N$x[g], y = yb - 6, xend = N$x[g], yend = bus),
          data.frame(x = min(ch$x, N$x[g]), y = bus, xend = max(ch$x, N$x[g]), yend = bus),
          data.frame(x = ch$x, y = bus, xend = ch$x, yend = ch$y + 2))
  }))
  lv <- leaves & N$sym != N$label    # labels written under circles
  leafLines <- if (any(lv))
    max(lengths(strsplit(riskFtaWrap(N$label[lv], G$wrap), "\n"))) else 0
  leafH <- 2 * G$r + 22 + leafLines * 15 + 10
  h <- max(N$y + ifelse(leaves, leafH, G$bh + 8 + G$gh)) + 6
  w <- G$padL + slots * G$sx + G$padR
  list(nodes = N, edges = E, width = round(w), height = round(h), G = G)
}

# word wrap without jmvcore, so the layout can be tested on its own
riskFtaWrap <- function(x, width)
  vapply(x, function(s) paste(strwrap(s, width = width), collapse = "\n"), "", USE.NAMES = FALSE)

riskFtaGatePolygon <- function(kind, cx, yt, G, id, n = 24) {
  w <- G$gw / 2
  yb <- yt + G$gh
  if (kind == "AND") {
    t <- seq(pi, 0, length.out = n)
    px <- c(cx - w, cx - w, cx + w * cos(t), cx + w, cx + w)
    py <- c(yb, yt + w, yt + w - w * sin(t), yt + w, yb)
  } else {
    q <- function(p0, p1, p2, t)
      (1 - t)^2 %o% p0 + (2 * (1 - t) * t) %o% p1 + t^2 %o% p2
    t <- seq(0, 1, length.out = n)
    a <- q(c(cx - w, yb), c(cx - w, yt + G$gh * 0.3), c(cx, yt), t)
    b <- q(c(cx, yt), c(cx + w, yt + G$gh * 0.3), c(cx + w, yb), t)
    c3 <- q(c(cx + w, yb), c(cx, yb - G$gh * 0.3), c(cx - w, yb), t)
    px <- c(a[, 1], b[, 1], c3[, 1])
    py <- c(a[, 2], b[, 2], c3[, 2])
  }
  data.frame(px = px, py = -py, id = id)
}

riskFtaPlot <- function(L, theme, family = "") {
  G <- L$G
  N <- L$nodes
  ink <- theme$color[1]
  bg <- theme$fill[1]
  soft <- riskMixColour(ink, bg, 0.85)       # outlines
  subtle <- riskMixColour(ink, bg, 0.55)     # edges, probabilities
  sunken <- riskMixColour(ink, bg, 0.07)     # gate fill
  pt <- ggplot2::.pt

  gates <- N[N$kind == "gate", ]
  leaves <- N[N$kind == "leaf", ]
  rects <- riskRoundRects(gates$x, -(gates$y + G$bh / 2), G$bw / 2, G$bh / 2, rad = 5)
  gatePolys <- do.call(rbind, lapply(seq_len(nrow(gates)), function(i)
    riskFtaGatePolygon(gates$gate[i], gates$x[i], gates$y[i] + G$bh + 8, G, i)))
  stems <- data.frame(x = gates$x, y = -(gates$y + G$bh), yend = -(gates$y + G$bh + 10))
  gateLab <- riskFtaWrap(gates$label, 17)
  gates$nl <- lengths(strsplit(gateLab, "\n"))
  gates$lab <- gateLab
  gates$gy <- gates$y + G$bh + 8
  gates$ty <- gates$gy + G$gh * ifelse(gates$gate == "AND", 0.66, 0.62)
  gates$plab <- riskFtaFmtP(gates$p)
  leaves$cy <- leaves$y + G$r + 2
  # a label short enough to be its own symbol is not repeated under the circle
  leaves$lab <- ifelse(leaves$sym == leaves$label, "", riskFtaWrap(leaves$label, G$wrap))
  leaves$nl <- ifelse(leaves$lab == "", 0L, lengths(strsplit(leaves$lab, "\n")))
  leaves$plab <- riskFtaFmtP(leaves$p)
  circ <- do.call(rbind, lapply(seq_len(nrow(leaves)), function(i) {
    t <- seq(0, 2 * pi, length.out = 49)
    data.frame(px = leaves$x[i] + G$r * cos(t), py = -(leaves$cy[i] + G$r * sin(t)), id = i)
  }))

  ggplot() +
    geom_segment(data = L$edges, aes(x = x, y = -y, xend = xend, yend = -yend),
                 colour = subtle, linewidth = 1.6 / 2.13, lineend = "square") +
    geom_segment(data = stems, aes(x = x, y = y, xend = x, yend = yend),
                 colour = subtle, linewidth = 1.6 / 2.13) +
    geom_polygon(data = rects, aes(x = px, y = py, group = id),
                 fill = bg, colour = soft, linewidth = 1.6 / 2.13) +
    geom_polygon(data = gatePolys, aes(x = px, y = py, group = id),
                 fill = sunken, colour = soft, linewidth = 1.6 / 2.13) +
    geom_polygon(data = circ, aes(x = px, y = py, group = id),
                 fill = bg, colour = soft, linewidth = 1.6 / 2.13) +
    geom_text(data = gates, aes(x = x, y = -(y + G$bh / 2), label = lab),
              size = G$lab / pt, lineheight = 0.95, colour = ink, family = family,
              fontface = ifelse(gates$depth == 0, "bold", "plain")) +
    geom_text(data = gates, aes(x = x, y = -ty, label = gate),
              size = 9.5 / pt, fontface = "bold", colour = ink, family = family) +
    geom_text(data = gates, aes(x = x + G$gw / 2 + 8, y = -(gy + G$gh / 2), label = plab),
              size = 12.5 / pt, fontface = "bold", hjust = 0, colour = ink, family = "mono") +
    geom_text(data = leaves, aes(x = x, y = -cy, label = sym),
              size = G$sym / pt, fontface = "bold", colour = ink, family = family) +
    geom_text(data = leaves, aes(x = x, y = -(y + 2 * G$r + 12), label = lab),
              size = G$lab / pt, lineheight = 0.95, vjust = 1, colour = ink, family = family) +
    geom_text(data = leaves, aes(x = x, y = -(y + 2 * G$r + 16 + nl * G$lab * 1.15), label = plab),
              size = 12 / pt, vjust = 1, colour = subtle, family = "mono") +
    scale_x_continuous(limits = c(0, L$width), expand = c(0, 0)) +
    scale_y_continuous(limits = c(-L$height, 0), expand = c(0, 0)) +
    coord_fixed(clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}
