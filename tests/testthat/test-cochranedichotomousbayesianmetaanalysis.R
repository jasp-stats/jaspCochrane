context("Cochrane Bayesian Dichotomous Outcomes")

# Most of the interface is common across the modules and already tested within Cochrane Classical Continuous Outcomes.
# This tests tries to checks for any disconnects between the imported GUI, modified options, and R-code.

# output from BMA (mostly skipped on non-windows) + adding an estimate ----
options <- analysisOptions("CochraneDichotomousBayesianMetaAnalysis")
options$savePath <- ""
options$bayesFactorComputation <- "integration"
options$addInfo <- FALSE
options$addLines <- FALSE
options$addPrior <- FALSE
options$addStudy <- FALSE
options$additionalStudies <- list()
options$analyzeAs <- "logPor"
options$analyzeData <- "individually"
options$bayesFactorType <- "BF10"
options$binWidthType <- "sturges"
options$chains <- 4
options$forestPlot <- TRUE
options$truncationLowerBound <- FALSE
options$truncationUpperBound <- FALSE
options$constrainedRandomDirection <- "positive"
options$distPlotDensity <- FALSE
options$distPlotRug <- FALSE
options$effectSizePerStudy <- FALSE
options$forestPlotEffect <- "observed"
options$forestPlotOrder <- "yearDescending"
options$cauchyLocation <- 0
options$cauchyScale <- 0.707
options$normalMean <- 0
options$normalSd <- 0.707
options$tDf <- 1
options$tLocation <- 0
options$tScale <- 0.707
options$halfTDf <- 1
options$halfTScale <- 0.707
options$inverseGammaScale <- 0.15
options$inverseGammaShape <- 1
options$bridgeSamplingSamples <- 5000
options$samples <- 2000
options$keywordsSearch <- ""
options$keywordsSelected <- "5-Hydroxytryptophan"
options$truncationLowerBoundValue <- 0
options$method <- "Restricted ML"
options$model <- "averaging"
options$numberOfBins <- 30
options$forestPlotRowOrder <- "ascending"
options$plotCumForest <- FALSE
options$plotEffectSizes <- FALSE
options$plotPosterior <- FALSE
options$priorPlot <- TRUE
options$plotSampleSizes <- FALSE
options$plotSeqPM <- FALSE
options$plotSequential <- FALSE
options$postTable <- FALSE
options$priorEffectSize <- "normal"
options$priorModelProbabilityFixedNull <- 0.25
options$priorModelProbabilityRandomNull <- 0.25
options$priorModelProbabilityFixedAlternative <- 0.25
options$priorModelProbabilityRandomAlternative <- 0.25
options$priorStandardError <- "halfT"
options$reviews <- list(list(metaAnalyses = list(list(checkMeta = TRUE, value = "Numbers of responders")),
                             value = "[Tryptophan and 5‐Hydroxytryptophan for depression] L-Tryptophan and 5-HTP versus placebo for the treatment of depression"))
options$selectionType <- "selectionKeywords"
options$shade <- FALSE
options$showLabels <- TRUE
options$textSearch <- ""
options$topicsSelected <- list()
options$truncationUpperBoundValue <- 0
set.seed(1)
dataset <- NULL
results <- runAnalysis("CochraneDichotomousBayesianMetaAnalysis", dataset, options)


test_that("Posterior Estimates per Model table results match", {
  skip_on_os(c("mac","linux","solaris"))
  table <- results[["results"]][["modelContainerNumbers of responders"]][["collection"]][["modelContainerNumbers of responders_bmaTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
                                 list("TRUE", 3.16240788506859, -0.821086787705721, 0.450510842366538,
                                      -1.72170555981543, "Fixed effects", "<unicode><unicode>", 0.0413181596026469,
                                      "TRUE", 1.71702046182603, -0.64229360446479, 0.566714911598498,
                                      -1.68676281338169, "Random effects", "<unicode><unicode>", 0.584859221037347,
                                      1, "FALSE", 0.754423011439686, 0.741309268545313, 0.90452587189456,
                                      0.020984467006987, "Random effects", "<unicode><unicode>", 3.23422471642881,
                                      2, "TRUE", 2.32191260100373, -0.734210908073228, 0.511125246226745,
                                      -1.68731337941256, "Averaged", "<unicode><unicode>", 0.323038224538838,
                                      3, "FALSE", 0.906996505471206, "", "", "", "Averaged", "<unicode><unicode>",
                                      ""))
})

test_that("Observed study effects plot matches", {
  skip_on_os(c("mac","linux","solaris"))
  plotName <- results[["results"]][["modelContainerNumbers of responders"]][["collection"]][["modelContainerNumbers of responders_forestContainer"]][["collection"]][["modelContainerNumbers of responders_forestContainer_forestPlotEffect"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "observed-study-effects")
})

test_that("Effect Size plot matches", {
  skip_on_os(c("mac","linux","solaris"))
  plotName <- results[["results"]][["modelContainerNumbers of responders"]][["collection"]][["modelContainerNumbers of responders_priorContainer"]][["collection"]][["modelContainerNumbers of responders_priorContainer_ES"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "effect-size")
})

test_that("Heterogeneity plot matches", {
  skip_on_os(c("mac","linux","solaris"))
  plotName <- results[["results"]][["modelContainerNumbers of responders"]][["collection"]][["modelContainerNumbers of responders_priorContainer"]][["collection"]][["modelContainerNumbers of responders_priorContainer_SE"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "heterogeneity")
})

test_that("Meta-Analyses table results match", {
  skip_on_os(c("mac","linux","solaris"))
  snapshotTableNode <- results[["results"]][["selectedOverviewTable"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "meta-analyses")
})
