test_that("all model-probability rows use translated labels before and after results are available (PR185)", {
  ns <- asNamespace("jaspCochrane")
  scope <- new.env(parent = ns)
  scope$gettextf <- function(message, ...) {
    if (message %in% c("Fixed H%s", "Random H%s", "Ordered H%s"))
      paste0("LOC_", sprintf(message, ...))
    else gettextf(message, ...)
  }
  # Plain R table collector; this test does not construct native jaspResults.
  scope$createJaspTable <- function(...) {
    out <- new.env(parent = emptyenv())
    out$dependOn <- function(...) NULL
    out$addColumnInfo <- function(...) NULL
    out$addRows <- function(row) out$row <- row
    out
  }
  posterior <- c(fixed_H0 = 0.1, fixed_H1 = 0.2, random_H0 = 0.3, random_H1 = 0.4)
  prior <- c(0.25, 0.25, 0.25, 0.25)
  scope$.bmaResultsState <- function(...) list(models = list(prior = prior, posterior = posterior))
  fun <- get(".bmaPostModelTable", envir = ns)
  environment(fun) <- scope
  labels <- c("LOC_Fixed H\u2080", "LOC_Fixed H\u2081", "LOC_Random H\u2080", "LOC_Random H\u2081")
  for (model in c("averaging", "fixed", "random", "constrainedRandom")) {
    indices <- switch(model, fixed = 1:2, random = 3:4, 1:4)
    expected <- labels[indices]
    if (model == "constrainedRandom") expected[3] <- "LOC_Ordered H\u2081"
    for (ready in c(FALSE, TRUE)) {
      result <- new.env(parent = emptyenv())
      options <- list(model = model)
      before <- options
      fun(result, NULL, options, ready, character())
      row <- result$modelProbability$row
      expect_identical(row$model, expected)
      expect_identical(row$priorProb, if (ready) prior[indices] else rep(".", length(indices)))
      expect_identical(row$postProb, if (ready) unname(posterior[indices]) else rep(".", length(indices)))
      expect_identical(options, before)
    }
  }
})
