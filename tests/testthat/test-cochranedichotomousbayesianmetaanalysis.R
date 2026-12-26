context("Cochrane Bayesian Dichotomous Outcomes")

test_that("Tryptophan responders use Peto log odds and Bayesian model averaging", {
  analysis <- "CochraneDichotomousBayesianMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$selectionType <- "selectionKeywords"
  opts$keywordsSelected <- "5-Hydroxytryptophan"
  opts$analyzeAs <- "logPor"
  opts$model <- "averaging"
  opts$priorEffectSize <- "normal"
  opts$normalSd <- 0.707
  opts$priorStandardError <- "halfT"
  opts$priorPlot <- TRUE
  opts$effectSizePerStudy <- opts$modelProbability <- TRUE
  opts$setSeed <- TRUE
  case <- cochraneCases("CD003198.", "PETO")[[1L]]
  result <- runCochrane(analysis, opts, case)
  expectCochraneBayes(result, case, ordered = FALSE)
  jaspTools::expect_snapshot_table(result$results$selectedOverviewTable, "meta-analyses")
  out <- cochraneOutput(result, "Numbers of responders")
  jaspTools::expect_equal_plots(cochranePlot(result, cochraneChild(out$priorContainer, "ES")), "effect-size")
  jaspTools::expect_equal_plots(cochranePlot(result, cochraneChild(out$priorContainer, "SE")), "heterogeneity")
})
