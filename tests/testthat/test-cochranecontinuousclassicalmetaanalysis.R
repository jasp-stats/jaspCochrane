context("Cochrane Classical Continuous Outcomes")

# Ethanol search with an added study ----
options <- analysisOptions("CochraneContinuousClassicalMetaAnalysis")
options$savePath <- ""
options$addStudy <- TRUE
options$additionalStudies <- list(list(effectSizeSe = "0.10", effectSize = "0.15", lCI = "", n1 = "",
                                       n2 = "", name = "#", studyLabel = "New Study XXX", uCI = "",
                                       x1 = "", x2 = ""))
options$analyzeData <- "pooled"
options$binWidthType <- "sturges"
options$distPlotDensity <- FALSE
options$distPlotRug <- FALSE
options$forestPlot <- TRUE
options$forestPlotOrder <- "yearDescending"
options$funnelPlot <- FALSE
options$keywordsSearch <- ""
options$keywordsSelected <- list()
options$method <- "Restricted ML"
options$numberOfBins <- 30
options$plotEffectSizes <- FALSE
options$plotSampleSizes <- FALSE
options$reviews <- list(
  list(
    value = "[Ethanol for preventing preterm birth in threatened preterm labor] Ethanol versus placebo/control",
    metaAnalyses = list(list(checkMeta = TRUE, value = "Number of days delivery delayed"))
  ),
  list(
    value = "[Ethanol for preventing preterm birth in threatened preterm labor] Ethanol versus other tocolytic drug",
    metaAnalyses = list(list(checkMeta = TRUE, value = "Number of days delivery delayed"))
  )
)
options$selectionType <- "selectionTextSearch"
options$estimateTest <- "z"
options$textSearch <- "ethanol"
options$topicsSelected <- list()
set.seed(1)
dataset <- NULL
results <- runAnalysis("CochraneContinuousClassicalMetaAnalysis", dataset, options)


test_that("Coefficients table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_coeffTable"]]
  jaspTools::expect_snapshot_table(table, "coefficients")
})

test_that("Fixed and Random Effects table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_fixRandTable"]]
  jaspTools::expect_snapshot_table(table, "fixed-and-random-effects")
})

test_that("Forest Plot matches", {
  plotName <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_plots"]][["collection"]][["modelContainer_plots_forest"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "forest-plot-2")
})

test_that("Residual Heterogeneity Estimates table results match", {
  table <- results[["results"]][["modelContainer"]][["collection"]][["modelContainer_residualTable"]]
  jaspTools::expect_snapshot_table(table, "residual-heterogeneity-estimates")
})

test_that("Meta-Analyses table results match", {
  table <- results[["results"]][["selectedOverviewTable"]]
  jaspTools::expect_snapshot_table(table, "meta-analyses")
})

test_that("The two ethanol comparisons also retain their individual study data", {
  analysis <- "CochraneContinuousClassicalMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$selectionType <- "selectionTextSearch"
  opts$textSearch <- "ethanol"
  for (case in cochraneCases("CD011445.")) {
    result <- runCochrane(analysis, opts, case)
    expectCochraneFit(result, case)
  }
})

test_that("Airways studies fit separately for each endpoint and subgroup", {
  analysis <- "CochraneContinuousClassicalMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$topicsSelected <- "Airways"
  opts$plotEffectSizes <- opts$plotSampleSizes <- TRUE
  opts$distPlotDensity <- opts$distPlotRug <- TRUE
  for (review in c("CD003566.", "CD002992.")) {
    for (case in cochraneCases(review)) {
      result <- runCochrane(analysis, opts, case)
      expectCochraneFit(result, case)
    }
  }
})

test_that("Single-dose FEV1 diagnostics use one beta-blocker subgroup", {
  analysis <- "CochraneContinuousClassicalMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$topicsSelected <- "Airways"
  opts$coefficientCi <- opts$covarianceMatrix <- opts$casewiseDiagnostics <- TRUE
  opts$funnelPlot <- opts$funnelPlotRegressionTestAsymmetry <- TRUE
  opts$forestPlot <- opts$trimFillAnalysis <- TRUE
  opts$plotEffectSizes <- opts$plotSampleSizes <- TRUE
  opts$distPlotDensity <- opts$distPlotRug <- TRUE
  case <- cochraneCases("CD002992.pub0_1_1")[[1L]]
  expect_equal(case$rows$n, 19)
  result <- runCochrane(analysis, opts, case)
  expectCochraneFit(result, case, diagnostics = TRUE)
  out <- cochraneOutput(result, case$rows$endpoint)
  for (name in c("effectSizePlot", "sampleSizePlot"))
    jaspTools::expect_equal_plots(cochranePlot(result, out[[name]]), paste0("fev1-", name))
  for (name in c("forest", "funnel", "trimFill"))
    jaspTools::expect_equal_plots(cochranePlot(result, cochraneChild(out$plots, name)), paste0("fev1-", name))
})

test_that("Abatacept outcomes and follow-up times use separate DerSimonian-Laird fits", {
  analysis <- "CochraneContinuousClassicalMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$selectionType <- "selectionKeywords"
  opts$keywordsSelected <- "Abatacept"
  opts$method <- "DerSimonian-Laird"
  for (case in cochraneCases("CD007277.")) {
    result <- runCochrane(analysis, opts, case)
    expectCochraneFit(result, case, method = "DL")
  }
})
