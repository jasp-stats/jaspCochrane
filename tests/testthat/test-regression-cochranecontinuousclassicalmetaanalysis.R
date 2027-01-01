test_that("profile plot translates complete lookup keys and preserves the fitted likelihood curve (PR185)", {
  ns <- asNamespace("jaspCochrane")
  makeFunction <- function(translate) {
    scope <- new.env(parent = ns)
    scope$gettext <- function(message, ...) {
      if (translate && message %in% c("Value", "Profile Plot for")) paste0("LOC_", message)
      else gettext(message, ...)
    }
    fun <- get(".metaAnalysisProfilePlotFill", envir = ns)
    environment(fun) <- scope
    fun
  }
  fit <- metafor::rma.uni(yi = c(0.2, 0.8, -0.3, 0.5, 1.1, 0.1, 0.6, -0.1),
                          vi = c(0.1, 0.12, 0.08, 0.15, 0.11, 0.09, 0.13, 0.1), method = "REML")
  before <- fit
  # This unchanged presentation helper uses a deprecated jaspGraphs theme API.
  # Keep the localization check independent of that specific dependency warning.
  capturePlot <- function(fun) withCallingHandlers(fun(fit), warning = function(warning) {
    if (grepl("`themeJasp()` was deprecated in jaspGraphs", conditionMessage(warning), fixed = TRUE))
      invokeRestart("muffleWarning")
  })
  english <- capturePlot(makeFunction(FALSE))
  localized <- capturePlot(makeFunction(TRUE))
  expect_identical(localized$labels$x, bquote(paste(tau^2, " ", "LOC_Value")))
  expect_identical(localized$labels$title, bquote(paste("LOC_Profile Plot for", " ", tau^2)))
  expect_identical(localized$data, english$data)
  expect_identical(lapply(localized$layers, function(layer) layer$data),
                   lapply(english$layers, function(layer) layer$data))
  expect_identical(localized$scales$get_scales("x")$limits, english$scales$get_scales("x")$limits)
  expect_identical(localized$scales$get_scales("y")$limits, english$scales$get_scales("y")$limits)
  expect_identical(fit, before)
})
