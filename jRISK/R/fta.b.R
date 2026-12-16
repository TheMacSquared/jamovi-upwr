ftaClass <- if (requireNamespace('jmvcore')) R6::R6Class(
  "ftaClass",
  inherit = ftaBase,
  private = list(

    .run = function() {

      if (self$options$inputMode == "nodes")
        return(private$.runNodes())

      probVar <- self$options$probVar
      if (is.null(probVar))
        return()

      topTable <- self$results$topTable

      probs <- jmvcore::toNumeric(self$data[[probVar]])
      labelVar <- self$options$labelVar
      labels <- if (is.null(labelVar)) paste("E", seq_along(probs), sep = "")
                else as.character(self$data[[labelVar]])
      branchVar <- self$options$branchVar
      branch <- if (is.null(branchVar)) labels
                else as.character(self$data[[branchVar]])

      keep <- !is.na(probs) & !is.na(labels) & !is.na(branch)
      probs <- probs[keep]
      labels <- labels[keep]
      branch <- branch[keep]

      if (length(probs) == 0) {
        topTable$setError("Brak kompletnych wierszy zdarzeń (prawdopodobieństwo, etykieta, gałąź).")
        return()
      }
      if (any(probs < 0 | probs > 1)) {
        topTable$setError("Prawdopodobieństwa zdarzeń muszą być w przedziale [0, 1].")
        return()
      }
      shared <- FALSE
      if (anyDuplicated(labels)) {
        dup <- unique(labels[duplicated(labels)])
        if (!self$options$sharedEvents) {
          topTable$setError(paste(
            "Powtórzona etykieta zdarzenia (", paste(dup, collapse = ", "),
            ") — możliwa wspólna przyczyna lub podwójne liczenie; ",
            "naiwny rachunek przy założeniu niezależności byłby błędny. ",
            "Jeśli to to samo zdarzenie, zaznacz „Powtórzona etykieta = to samo zdarzenie”.",
            sep = ""))
          return()
        }
        # a shared event must carry one probability wherever it appears
        uLab <- unique(labels)
        ev <- match(labels, uLab)
        pEv <- probs[!duplicated(labels)]
        if (any(abs(probs - pEv[ev]) > 1e-12)) {
          topTable$setError(paste(
            "Powtórzone zdarzenie ma różne prawdopodobieństwa w różnych wierszach: ",
            paste(uLab[tapply(probs, ev, function(p) diff(range(p)) > 1e-12)], collapse = ", "),
            ".", sep = ""))
          return()
        }
        if (length(pEv) > 16) {
          topTable$setError("Rachunek dokładny z powtórzonymi zdarzeniami obsługuje maksymalnie 16 różnych zdarzeń.")
          return()
        }
        shared <- TRUE
      }

      innerGate <- self$options$innerGate
      topGate <- self$options$topGate
      gateLabel <- c(and = "AND", or = "OR")

      # keep the branch order as it appears in the data
      branch <- factor(branch, levels = unique(branch))
      pTop <- if (shared) riskFtaTopProbShared(pEv, ev, as.integer(branch), innerGate, topGate)
              else riskFtaTopProb(probs, branch, innerGate, topGate)

      topTable$setRow(rowNo = 1, values = list(
        structure = paste("gałęzie: ", gateLabel[[innerGate]],
                          ", top: ", gateLabel[[topGate]], sep = ""),
        ptop = pTop))
      if (shared)
        topTable$setNote("assumptions", paste(
          "Założenia: różne zdarzenia bazowe są niezależne; powtórzone (",
          paste(dup, collapse = ", "),
          ") to jedno zdarzenie w kilku gałęziach, P(TOP) dokładnie przez wyliczenie stanów; ",
          "wszystkie odnoszą się do tego samego horyzontu.", sep = ""))
      else
        topTable$setNote("assumptions",
          "Założenia: zdarzenia bazowe są niezależne i różne; wszystkie odnoszą się do tego samego horyzontu.")

      branchTable <- self$results$branchTable
      byBranch <- split(seq_along(probs), branch)
      branchProbs <- numeric(0)
      for (b in names(byBranch)) {
        i <- byBranch[[b]]
        branchProbs[b] <- if (shared) riskFtaBranchProb(pEv[unique(ev[i])], innerGate)
                          else riskFtaBranchProb(probs[i], innerGate)
        branchTable$addRow(rowKey = b, values = list(
          branch = b,
          gate = gateLabel[[innerGate]],
          events = paste(labels[i], collapse = ", "),
          prob = branchProbs[[b]]))
      }

      # from here on work on distinct events: with shared events the leaves
      # map onto them through ev, otherwise every leaf is its own event
      if (!shared) {
        ev <- seq_along(probs)
        pEv <- probs
      }
      evLabels <- labels[!duplicated(ev)]
      occLeaves <- riskFtaOccurrence(as.integer(branch), innerGate, topGate)
      occ <- function(x) occLeaves(x[ev])

      if (self$options$showCuts) {
        cutsTable <- self$results$cutsTable
        nEv <- length(pEv)
        if (nEv > 12) {
          cutsTable$setNote("limit",
            "Minimalne przekroje wyznaczane są dla maksymalnie 12 zdarzeń bazowych.")
        } else {
          cuts <- riskMinimalPaths(occ, nEv)
          for (ci in seq_along(cuts)) {
            s <- cuts[[ci]]
            cutsTable$addRow(rowKey = ci, values = list(
              cut = paste("{", paste(evLabels[s], collapse = ", "), "}", sep = ""),
              prob = prod(pEv[s])))
          }
        }
      }

      if (self$options$showImportance) {
        importanceTable <- self$results$importanceTable
        imp <- if (shared) riskFtaImportanceShared(pEv, ev, as.integer(branch), innerGate, topGate)
               else riskFtaImportance(probs, branch, innerGate, topGate)
        ord <- order(imp, decreasing = TRUE)
        for (i in ord)
          importanceTable$addRow(rowKey = i, values = list(
            event = evLabels[i], prob = pEv[i], drop = imp[i]))
      }

      # the same tree as in the node-table mode, drawn in the lecture convention
      tr <- riskFtaFromBranches(labels, probs, as.character(branch),
                                gateLabel[[innerGate]], gateLabel[[topGate]],
                                private$.topLabel())$tree
      gates <- tr$kind == "gate"
      tr$p[gates] <- c(pTop, branchProbs[tr$label[gates][-1]])
      private$.setDiagram(tr)
    },

    .runNodes = function() {
      labelVar <- self$options$labelVar
      parentVar <- self$options$parentVar
      gateVar <- self$options$gateVar
      probVar <- self$options$probVar
      if (is.null(labelVar) || is.null(parentVar) || is.null(gateVar) || is.null(probVar))
        return()

      topTable <- self$results$topTable
      d <- self$data
      tt <- riskFtaFromNodes(d[[labelVar]], d[[parentVar]], d[[gateVar]],
                             jmvcore::toNumeric(d[[probVar]]), self$options$sharedEvents)
      if (!is.null(tt$error)) {
        topTable$setError(tt$error)
        return()
      }
      tree <- tt$tree
      pEv <- tt$pEv
      evLabels <- tt$evLabels
      leaves <- tree$kind == "leaf"
      shared <- anyDuplicated(tree$ev[leaves]) > 0
      if (shared && length(pEv) > 16) {
        topTable$setError("Rachunek dokładny z powtórzonymi zdarzeniami obsługuje maksymalnie 16 różnych zdarzeń.")
        return()
      }
      tree$p <- riskFtaNodeProbs(tree, pEv)
      gates <- which(!leaves)

      topTable$setRow(rowNo = 1, values = list(
        structure = paste(tree$label[1], " (zdarzeń z bramką: ", length(gates),
                          ", zdarzeń bazowych: ", length(pEv),
                          ", poziomów: ", max(tree$depth), ")", sep = ""),
        ptop = tree$p[1]))
      dupLab <- unique(tree$label[leaves][duplicated(tree$ev[leaves])])
      topTable$setNote("assumptions", if (shared) paste(
          "Założenia: różne zdarzenia bazowe są niezależne; powtórzone (",
          paste(dupLab, collapse = ", "),
          ") to jedno zdarzenie w kilku miejscach drzewa, prawdopodobieństwa dokładnie przez wyliczenie stanów; ",
          "wszystkie odnoszą się do tego samego horyzontu.", sep = "")
        else "Założenia: zdarzenia bazowe są niezależne i różne; wszystkie odnoszą się do tego samego horyzontu.")

      branchTable <- self$results$branchTable
      branchTable$setTitle("Zdarzenia z bramką")
      branchTable$getColumn("branch")$setTitle("Zdarzenie")
      branchTable$getColumn("events")$setTitle("Wejścia")
      branchTable$getColumn("prob")$setTitle("P(zdarzenie)")
      for (g in gates)
        branchTable$addRow(rowKey = g, values = list(
          branch = tree$label[g],
          gate = tree$gate[g],
          events = paste(tree$label[tree$parent %in% g], collapse = ", "),
          prob = tree$p[g]))

      if (self$options$showCuts) {
        cutsTable <- self$results$cutsTable
        if (length(pEv) > 12) {
          cutsTable$setNote("limit",
            "Minimalne przekroje wyznaczane są dla maksymalnie 12 zdarzeń bazowych.")
        } else {
          cuts <- riskMinimalPaths(riskFtaTreeOccurrence(tree), length(pEv))
          for (ci in seq_along(cuts)) {
            s <- cuts[[ci]]
            cutsTable$addRow(rowKey = ci, values = list(
              cut = paste("{", paste(evLabels[s], collapse = ", "), "}", sep = ""),
              prob = prod(pEv[s])))
          }
        }
      }

      if (self$options$showImportance) {
        importanceTable <- self$results$importanceTable
        imp <- riskFtaTreeImportance(tree, pEv)
        for (i in order(imp, decreasing = TRUE))
          importanceTable$addRow(rowKey = i, values = list(
            event = evLabels[i], prob = pEv[i], drop = imp[i]))
      }

      private$.setDiagram(tree)
    },

    .topLabel = function() {
      lab <- trimws(self$options$topLabel)
      if (identical(lab, "")) "Zdarzenie szczytowe" else lab
    },

    # the image follows the layout of the tree
    .setDiagram = function(tree) {
      layout <- riskFtaTreeLayout(tree)
      self$results$diagram$setSize(layout$width, layout$height)
      self$results$diagram$setState(layout)
    },

    .plotTree = function(image, ggtheme, theme, ...) {
      layout <- image$state
      if (is.null(layout))
        return(FALSE)
      family <- ggtheme$text$family
      if (is.null(family)) family <- ""
      print(riskFtaPlot(layout, theme, family))
      TRUE
    }))
