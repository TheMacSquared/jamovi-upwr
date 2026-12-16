# Tests of the 0.4 engine additions in R/utils.R: k-out-of-n groups,
# common cause, shared FTA events, one-sided upper bound, case weights.
if (!exists("riskSystemReliability"))
  source(file.path(testthat::test_path(), "..", "..", "R", "utils.R"))

test_that("k-out-of-n reliability matches enumeration for unequal r", {
  r <- c(0.9, 0.8, 0.7, 0.95)
  for (k in 1:4)
    expect_equal(riskKofNReliability(r, k),
                 riskSystemReliability(riskPhiKofN(4, k), r), tolerance = 1e-12)
  # 2-of-3 at r = 0.9 (exercise 9.5)
  expect_equal(riskKofNReliability(rep(0.9, 3), 2), 0.972, tolerance = 1e-12)
})

test_that("two-level structure with k-out-of-n groups", {
  r <- c(0.9, 0.9, 0.9, 0.95)
  sizes <- c(3, 1)
  closed <- riskTwoLevelReliability(r, sizes, "koutofn", "series", k = 1)
  # 1-of-3 = parallel; in a single-element group k = 1 means "the element works"
  expect_equal(closed, (1 - 0.1^3) * 0.95, tolerance = 1e-12)
  expect_equal(riskTwoLevelReliability(c(0.9, 0.9, 0.9), 3, "koutofn", "series", k = 2),
               0.972, tolerance = 1e-12)
  phi <- riskPhiTwoLevel(c(3, 2), "koutofn", "series", k = 2)
  rr <- c(0.9, 0.85, 0.8, 0.95, 0.9)
  expect_equal(riskSystemReliability(phi, rr),
               riskTwoLevelReliability(rr, c(3, 2), "koutofn", "series", k = 2),
               tolerance = 1e-12)
})

test_that("common cause element multiplies the system by 1 - q", {
  # exercise 9.4 / 9.c: two parallel units of 0.9 with shared supply q = 0.01
  phi <- riskPhiWithCommonCause(riskPhiParallel(2), 2)
  expect_equal(riskSystemReliability(phi, c(0.9, 0.9, 0.99)), 0.9801, tolerance = 1e-12)
  # with three units: 0.98901
  phi3 <- riskPhiWithCommonCause(riskPhiParallel(3), 3)
  expect_equal(riskSystemReliability(phi3, c(0.9, 0.9, 0.9, 0.99)), 0.98901, tolerance = 1e-12)
  # the extended structure stays coherent; the common cause is a cut of order 1
  expect_true(riskCoherence(phi, 3)$coherent)
  expect_true(any(vapply(riskMinimalCuts(phi, 3), identical, TRUE, 3L)))
})

test_that("coherence flags irrelevant components", {
  expect_true(riskCoherence(riskPhiTwoLevel(c(1, 2), "parallel", "series"), 3)$coherent)
  irr <- riskCoherence(function(x) as.integer(x[1] == 1), 2)
  expect_false(irr$coherent)
  expect_equal(irr$relevant, c(TRUE, FALSE))
})

test_that("shared FTA events are computed exactly", {
  # exercise 10.2: one leaf C (q = 0.05) in two branches -> 0.05 for AND and OR
  for (top in c("and", "or"))
    expect_equal(riskFtaTopProbShared(0.05, c(1, 1), c(1, 2), "and", top),
                 0.05, tolerance = 1e-12)
  # exercise 10.a: I AND (C OR (B1 AND B2)) through cuts {I, C}, {I, B1, B2}
  pEv <- c(I = 0.005, C = 0.01, B1 = 0.05, B2 = 0.08)
  ev <- c(1, 2, 1, 3, 4)
  br <- c(1, 1, 2, 2, 2)
  expect_equal(riskFtaTopProbShared(pEv, ev, br, "and", "or"),
               0.005 * (1 - 0.99 * (1 - 0.05 * 0.08)), tolerance = 1e-12)
  expect_equal(round(riskFtaTopProbShared(pEv, ev, br, "and", "or"), 7), 0.0000698)
  # without repetitions the exact routine equals the closed form
  p <- c(0.01, 0.05, 0.05)
  expect_equal(riskFtaTopProbShared(p, 1:3, c(1, 2, 2), "and", "or"),
               riskFtaTopProb(p, c(1, 2, 2), "and", "or"), tolerance = 1e-12)
  imp <- riskFtaImportanceShared(pEv, ev, br, "and", "or")
  expect_equal(imp[1], riskFtaTopProbShared(pEv, ev, br, "and", "or"), tolerance = 1e-12)
})

test_that("one-sided upper bound reduces to 1 - alpha^(1/n) at zero", {
  # exercise 4.5
  expect_equal(riskUpperBound(0, 100), 1 - 0.05^(1 / 100), tolerance = 1e-12)
  expect_equal(round(riskUpperBound(0, 100), 4), 0.0295)
  expect_equal(riskUpperBound(3, 50), stats::binom.test(3, 50, alternative = "less")$conf.int[2],
               tolerance = 1e-10)
  expect_equal(riskUpperBound(5, 5), 1)
})

test_that("case weights: count variable, then jamovi weights, then rows", {
  d <- data.frame(a = 1:3, n = c(2, 0, 5))
  expect_equal(riskCaseWeights(d, "n")$w, c(2, 0, 5))
  attr(d, "jmv-weights") <- c(1, 1, 3)
  expect_equal(riskCaseWeights(d, NULL)$w, c(1, 1, 3))
  expect_equal(riskCaseWeights(d, NULL)$source, "weights")
  expect_equal(riskCaseWeights(data.frame(a = 1:2), NULL)$w, c(1, 1))
})

test_that("diagram gets the common cause box at the system exit", {
  lay <- riskDiagramLayoutTwoLevel(c(1, 2), "parallel", "series", r = c(0.95, 0.9, 0.9))
  lay2 <- riskDiagramAppendSeries(lay, "CCF")
  expect_equal(nrow(lay2$boxes), nrow(lay$boxes) + 1)
  expect_gt(lay2$boxes$x[nrow(lay2$boxes)], max(lay$boxes$x))
})

test_that("natural frequencies: smallest exact base, otherwise additive rounding", {
  nf <- riskNaturalFreq(c(240, 1760, 90, 17910), 20000)
  expect_equal(nf$base, 10000)
  expect_equal(nf$cells, c(120, 880, 45, 8955))
  expect_false(nf$rounded)
  expect_equal(riskNaturalFreq(c(11, 119, 19, 51), 200)$base, 1000)
  nf <- riskNaturalFreq(c(5, 10, 7, 15), 37)
  expect_true(nf$rounded)
  expect_equal(nf$base, 1000)
  expect_equal(nf$cells, floor(c(5, 10, 7, 15) * 1000 / 37 + 0.5))
  # half up, not to even
  expect_equal(riskNaturalFreq(c(1, 1, 1, 197), 400, maxBase = 1000)$cells, c(3, 3, 3, 493))
})

test_that("risk comparison: RD and RR of B between A and its complement", {
  rc <- riskCompare(11, 119, 19, 51)
  expect_equal(rc$rd, 11 / 130 - 19 / 70, tolerance = 1e-12)
  expect_equal(rc$rr, (11 / 130) / (19 / 70), tolerance = 1e-12)
  expect_true(is.na(riskCompare(1, 9, 0, 10)$rr))
  expect_true(is.na(riskCompare(0, 0, 1, 9)$rd))
})

test_that("diagram boxes keep the name and reliability apart and get a fitted size", {
  lay <- riskDiagramLayoutTwoLevel(c(2, 1), "parallel", "series", r = c(0.95, 0.9, 0.8),
                                   labels = c("Pompa A", "Pompa B", "Zawór"))
  expect_equal(lay$boxes$name, c("Pompa A", "Pompa B", "Zawór"))
  expect_equal(lay$boxes$rel, c(0.95, 0.9, 0.8))
  lay2 <- riskDiagramAppendSeries(lay, "CCF", 0.98)
  expect_equal(lay2$boxes$name[4], "CCF")
  expect_equal(lay2$boxes$rel[4], 0.98)
  expect_true(all(is.na(riskDiagramLayout("series", 3)$boxes$rel)))
  # boxes stay clear of neighbours and the image follows the drawing
  expect_lte(riskDiagramGeometry(lay2)$w, 0.55)
  s1 <- riskDiagramSize(riskDiagramLayout("series", 3))
  s5 <- riskDiagramSize(riskDiagramLayout("parallel", 5))
  expect_lt(s1$height, s5$height)
  expect_gte(s1$width, 620)
  expect_lte(riskDiagramSize(riskDiagramLayout("series", 12))$width, 900)
})

test_that("fault-tree layout: symbols, single-event branches and size", {
  lab <- c("Sieć", "Agregat", "Pompa 1", "Pompa 2", "Sterownik")
  br <- c("Zasilanie", "Zasilanie", "Pompy", "Pompy", "Sterownik")
  p <- c(0.02, 0.1, 0.05, 0.05, 0.001)
  tr <- riskFtaFromBranches(lab, p, br, "AND", "OR")
  tree <- tr$tree
  tree$p <- riskFtaNodeProbs(tree, tr$pEv)
  expect_equal(tree$p[1], riskFtaTopProb(p, br, "and", "or"))
  L <- riskFtaTreeLayout(tree)
  N <- L$nodes
  expect_equal(sum(N$kind == "leaf"), 5)
  # two branch gates + the top gate; the one-event branch hangs on the top gate
  expect_equal(sum(N$kind == "gate"), 3)
  expect_equal(N$parent[N$label == "Sterownik"], 1)
  expect_equal(N$sym[N$kind == "leaf"], paste("E", 1:5, sep = ""))
  expect_gt(L$width, 5 * 100)
  # short labels are their own symbols, a shared label keeps one symbol
  expect_equal(riskFtaSymbols(c("I", "C", "I", "B1")), c("I", "C", "I", "B1"))
  expect_equal(riskFtaSymbols(c("Zapłon", "Czujka", "Zapłon")), c("E1", "E2", "E1"))
  expect_equal(riskFtaFmtP(c(0.08, 0.126, 0.00063, 0)), c("0.08", "0.126", "0.00063", "0"))
})

test_that("fault tree from a node table: any depth, k/n gates, shared events", {
  # TOP = Z AND (D OR (S AND O)), Z = I1 OR I2
  w <- c("Pożar", "Zapłon", "I1", "I2", "Zabezp", "D", "Gaszenie", "S", "O")
  r <- c("", "Pożar", "Zapłon", "Zapłon", "Pożar", "Zabezp", "Zabezp", "Gaszenie", "Gaszenie")
  g <- c("AND", "or", "", "", "LUB", "", "i", "", "")
  p <- c(NA, NA, 0.003, 0.002, NA, 0.05, NA, 0.08, 0.3)
  tt <- riskFtaFromNodes(w, r, g, p)
  expect_null(tt$error)
  tree <- tt$tree
  expect_equal(max(tree$depth), 3)
  expect_equal(tree$gate[tree$kind == "gate"], c("AND", "OR", "OR", "AND"))
  pr <- riskFtaNodeProbs(tree, tt$pEv)
  z <- 1 - 0.997 * 0.998
  expect_equal(pr[1], z * (1 - 0.95 * (1 - 0.08 * 0.3)), tolerance = 1e-12)
  cuts <- riskMinimalPaths(riskFtaTreeOccurrence(tree), length(tt$pEv))
  expect_equal(length(cuts), 4)       # {I1,D} {I1,S,O} {I2,D} {I2,S,O}
  imp <- riskFtaTreeImportance(tree, tt$pEv)
  expect_equal(tt$evLabels[which.max(imp)], "D")
  # layout: leaves in depth-first order, a gate over its children
  L <- riskFtaTreeLayout(transform(tree, p = pr))
  N <- L$nodes
  expect_equal(N$x[N$label == "Gaszenie"], mean(N$x[N$label %in% c("S", "O")]))

  # 2/3 voting gate equals the k-of-n formula
  tt <- riskFtaFromNodes(c("T", "A", "B", "C"), c(NA, "T", "T", "T"),
                         c("2/3", NA, NA, NA), c(NA, 0.1, 0.2, 0.3))
  expect_equal(riskFtaNodeProbs(tt$tree, tt$pEv)[1], riskKofNReliability(c(0.1, 0.2, 0.3), 2))

  # shared event: exact enumeration, (I AND C) OR (I AND B1 AND B2)
  w <- c("T", "IC", "I", "C", "IB", "I", "B1", "B2")
  r <- c("", "T", "IC", "IC", "T", "IB", "IB", "IB")
  g <- c("OR", "AND", "", "", "AND", "", "", "")
  p <- c(NA, NA, 0.005, 0.01, NA, 0.005, 0.05, 0.08)
  expect_match(riskFtaFromNodes(w, r, g, p)$error, "Powtórzona etykieta")
  tt <- riskFtaFromNodes(w, r, g, p, shared = TRUE)
  expect_equal(riskFtaNodeProbs(tt$tree, tt$pEv)[1], 0.005 * (1 - 0.99 * (1 - 0.05 * 0.08)),
               tolerance = 1e-12)

  # errors a student can make
  expect_match(riskFtaFromNodes(c("T", "A"), c("T", "T"), c("OR", ""), c(NA, 0.1))$error,
               "Brak zdarzenia szczytowego")
  expect_match(riskFtaFromNodes(c("T", "A"), c("", "X"), c("OR", ""), c(NA, 0.1))$error,
               "Rodzic bez")
  expect_match(riskFtaFromNodes(c("T", "A"), c("", "T"), c("XOR", ""), c(NA, 0.1))$error,
               "Nieznana bramka")
  expect_match(riskFtaFromNodes(c("T", "M", "A"), c("", "T", "T"), c("OR", "AND", ""),
                                c(NA, NA, 0.1))$error, "żadnego wiersza")
  expect_match(riskFtaFromNodes(c("T", "M", "N", "A"), c("", "N", "M", "T"),
                                c("OR", "AND", "AND", ""), c(NA, NA, NA, 0.1))$error, "Cykl")
  expect_match(riskFtaFromNodes(c("T", "A"), c("", "T"), c("OR", ""), c(NA, NA))$error,
               "Brak prawdopodobieństwa")
})

test_that("fault-tree importance and rare-event bounds follow the lecture (9.7, 9.9, 9.10)", {
  # Bananpol: TOP = I AND (D OR S), p = 0.005, 0.05, 0.08
  tt <- riskFtaFromNodes(c("TOP", "I", "M", "D", "S"), c("", "TOP", "TOP", "M", "M"),
                         c("AND", "", "OR", "", ""), c(NA, 0.005, NA, 0.05, 0.08))
  tree <- tt$tree
  top <- riskFtaNodeProbs(tree, tt$pEv)[1]
  expect_equal(top, 0.00063, tolerance = 1e-12)
  ib <- riskFtaTreeBirnbaum(tree, tt$pEv)
  expect_equal(round(ib, 5), c(0.126, 0.0046, 0.00475))
  icr <- tt$pEv * ib / top
  expect_equal(icr[1], 1)
  expect_equal(round(icr[2:3], 2), c(0.37, 0.60))
  cuts <- riskMinimalPaths(riskFtaTreeOccurrence(tree), 3)
  b <- riskFtaCutBounds(cuts, tt$pEv)
  expect_equal(b$upper, 0.00065, tolerance = 1e-12)
  expect_equal(b$lower, 0.00065 - 0.005 * 0.05 * 0.08, tolerance = 1e-12)
  expect_true(b$lower <= top && top <= b$upper)
})
