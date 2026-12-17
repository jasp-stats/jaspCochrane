context("Cochrane Classical Dichotomous Outcomes")

test_that("LMWH versus VKA separates recurrent thrombosis, bleeding and mortality", {
  analysis <- "CochraneDichotomousClassicalMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$topicsSelected <- "Vascular"
  opts$forestPlot <- opts$plotEffectSizes <- TRUE
  for (measure in c("OR", "RD")) {
    opts$analyzeAs <- if (measure == "OR") "logOr" else "Rd"
    extra <- NULL
    if (measure == "RD") {
      opts$addStudy <- TRUE
      opts$additionalStudies <- list(list(studyLabel = "Additional study", effectSizeSe = "",
        effectSize = "", n1 = "52", n2 = "53", x1 = "42", x2 = "43"))
      extra <- data.frame(yi = 42/52 - 43/53, se = sqrt(42*10/52^3 + 43*10/53^3))
    }
    for (case in cochraneCases("CD002001.", measure)) {
      result <- runCochrane(analysis, opts, case)
      expectCochraneFit(result, case, extra = extra)
      out <- cochraneOutput(result, "Mortality")
      prefix <- paste0("mortality-", measure, "-", unique(sub("_[123]$", "", case$rows$id)))
      jaspTools::expect_equal_plots(cochranePlot(result, out$effectSizePlot), paste0(prefix, "-effects"))
      jaspTools::expect_equal_plots(cochranePlot(result, cochraneChild(out$plots, "forest")), paste0(prefix, "-forest"))
    }
  }
})
