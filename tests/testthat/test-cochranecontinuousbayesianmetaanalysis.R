context("Cochrane Bayesian Continuous Outcomes")

test_that("Vitamin D uses separate negatively constrained models for each infant outcome", {
  analysis <- "CochraneContinuousBayesianMetaAnalysis"
  opts <- analysisOptions(analysis)
  opts$selectionType <- "selectionKeywords"
  opts$keywordsSelected <- "25-Hydroxyvitamin D 2"
  opts$model <- "constrainedRandom"
  opts$constrainedRandomDirection <- "negative"
  opts$truncationUpperBound <- TRUE
  opts$priorEffectSize <- "cauchy"
  opts$cauchyScale <- 0.707
  opts$priorStandardError <- "inverseGamma"
  opts$priorPosterior <- TRUE
  opts$effectSizePerStudy <- opts$modelProbability <- TRUE
  opts$setSeed <- TRUE
  opts$samples <- 10000
  case <- cochraneCases("CD013046.")[[1L]]
  expect_equal(sum(case$rows$n), 14)
  result <- runCochrane(analysis, opts, case)
  expectCochraneBayes(result, case, ordered = TRUE)
})
