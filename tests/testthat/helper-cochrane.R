# These are the individual study estimates and standard errors from the
# pre-restructuring Cochrane database (1cb5867). Match each by outcome,
# subgroup and study, independently of the order in the current database.
cochraneCases <- function(review, measure = "SMD") {
  endpoints <- read.csv(testthat::test_path("endpoints.csv"), encoding = "UTF-8")
  studies <- read.csv(testthat::test_path("studies.csv"), encoding = "UTF-8")
  if (endsWith(review, "."))
    endpoints <- endpoints[startsWith(endpoints$id, review), ]
  else
    endpoints <- endpoints[endpoints$id == review, ]
  stopifnot(nrow(endpoints) > 0L)
  studies <- studies[studies$measure == measure, ]
  # The module groups by outcome title. Run repeated titles in separate
  # calls so time points, subgroups and overlapping populations never mix.
  batch <- ave(seq_len(nrow(endpoints)), endpoints$endpoint, FUN = seq_along)
  lapply(split(endpoints, batch), function(rows) {
    inputs <- merge(rows, studies, by = c("id", "group"))
    stopifnot(nrow(inputs) == sum(rows$n))
    list(rows = rows, inputs = inputs)
  })
}

studyName <- function(label) sub(" \\([^()]* vs\\. .*\\)$", "", sub(" *\\*$", "", label))

runCochrane <- function(analysis, options, case) {
  options$analyzeData <- "individually"
  options$reviews <- lapply(split(case$rows, case$rows$review), function(r) {
    meta <- lapply(seq_len(nrow(r)), function(i) {
      item <- list(value = r$endpoint[i], checkMeta = TRUE)
      if (nzchar(r$group[i]))
        item$outcome <- list(list(value = r$group[i], checkOutcome = TRUE))
      item
    })
    list(value = r$review[1], metaAnalyses = meta)
  })
  names(options$reviews) <- NULL
  set.seed(1)
  result <- jaspTools::runAnalysis(analysis, NULL, options)
  expect_equal(result$status, "complete")
  selected <- Filter(is.data.frame, result$state$other)
  expect_length(selected, 1L)
  actual <- selected[[1L]]
  expected <- case$inputs
  study <- studyName(actual$studyLabel)
  key <- paste(actual$metaAnalysisId, actual$titleGroup, study)
  ref <- paste(expected$id, expected$group, expected$study)
  expect_equal(sort(key), sort(ref))
  i <- match(key, ref)
  expect_equal(actual$effectSize, expected$yi[i], tolerance = 1e-10)
  expect_equal(actual$effectSizeSe, expected$se[i], tolerance = 1e-10)
  overview <- result$results$selectedOverviewTable$data
  titles <- vapply(overview, "[[", "", "titleMetaAnalysis")
  titles <- gsub("&amp;", "&", titles, fixed = TRUE)
  expect_equal(sort(titles), sort(case$rows$endpoint))
  expect_equal(vapply(overview, "[[", 0, "nStudies"), case$rows$n[match(titles, case$rows$endpoint)])
  result
}

cochraneOutput <- function(result, title) {
  name <- paste0("modelContainer", title)
  output <- result$results[[name]]$collection
  names(output) <- substring(names(output), nchar(name) + 2L)
  output
}

expectSingleStudy <- function(output) {
  expect_match(output$errorTable[["error"]]$errorMessage, "At least two effect size estimates")
  expect_null(output$coeffTable)
  expect_null(output$bmaTable)
}

expectCochraneFit <- function(result, case, method = "REML", extra = NULL, diagnostics = FALSE) {
  for (title in case$rows$endpoint) {
    out <- cochraneOutput(result, title)
    inputs <- case$inputs[case$inputs$endpoint == title, ]
    d <- inputs[c("yi", "se")]
    d <- rbind(d, extra)
    if (nrow(d) == 1L) {
      expectSingleStudy(out)
      next
    }
    fit <- metafor::rma.uni(yi = d$yi, sei = d$se, method = method, test = "z")
    row <- out$coeffTable$data[[1L]]
    expect_equal(c(row$est, row$se, row$zval, row$pval),
                 c(as.numeric(fit$b), fit$se, fit$zval, fit$pval), info = title)
    tests <- out$fixRandTable$data
    expect_equal(vapply(tests, "[[", 0, "qstat"), c(fit$QM, fit$QE), info = title)
    expect_equal(vapply(tests, "[[", 0, "pval"), c(fit$QMp, fit$QEp), info = title)
    expect_equal(vapply(tests, "[[", 0, "df"), c(1, fit$k - 1), info = title)
    heterogeneity <- out$residualTable$data
    expect_equal(vapply(heterogeneity, "[[", 0, "est"),
                 c(fit$tau2, sqrt(fit$tau2), fit$I2, fit$H2), info = title)
    if (diagnostics) {
      cases <- out$casewiseTable$data
      expect_length(cases, nrow(inputs))
      rawLabels <- vapply(cases, "[[", "", "name")
      labels <- studyName(rawLabels)
      index <- match(labels, inputs$study)
      expect_equal(sort(index), seq_len(nrow(inputs)))
      expect_equal(out$covMatTable$data[[1L]]$intercept, fit$se^2)
      expect_equal(c(row$lower, row$upper), c(fit$ci.lb, fit$ci.ub))
      expect_equal(vapply(cases, "[[", 0, "weight"), unname(stats::weights(fit)[index]))
      diagnosticsFit <- stats::influence(fit)
      expect_equal(endsWith(rawLabels, "*"), unname(diagnosticsFit$is.infl[index]))
      influence <- diagnosticsFit$inf
      columns <- c(sdRes = "rstudent", dfFits = "dffits", cook = "cook.d", cov = "cov.r",
                   tau2 = "tau2.del", QE = "QE.del", hat = "hat")
      for (column in names(columns))
        expect_equal(vapply(cases, "[[", 0, column), unname(influence[[columns[[column]]]][index]), info = column)
      egger <- metafor::regtest(fit)
      test <- out$regTestTable$data[[1L]]
      expect_equal(c(test$test, test$pval), c(egger$zval, egger$pval))
    }
  }
}

cochranePlot <- function(result, node) {
  expect_null(node[["error"]])
  plot <- result$state$figures[[node$data]]$obj
  expect_false(is.null(plot))
  plot
}

cochraneChild <- function(container, suffix) {
  nodes <- container$collection
  nodes[[which(endsWith(names(nodes), paste0("_", suffix)))]]
}

# Integrate the likelihood ratio against the specified effect prior. This
# checks the fixed-effect evidence independently of metaBMA's sampled output.
fixedEvidence <- function(d, ordered) {
  precision <- sum(1 / d$se^2)
  score <- sum(d$yi / d$se^2)
  density <- function(mu) {
    prior <- if (ordered) 2 * stats::dcauchy(mu, 0, 0.707) else stats::dnorm(mu, 0, 0.707)
    prior * exp(score * mu - precision * mu^2 / 2)
  }
  upper <- if (ordered) 0 else Inf
  area <- function(f) stats::integrate(f, -Inf, upper, rel.tol = 1e-9)$value
  bf <- area(density)
  list(bf = bf, mean = area(function(mu) mu * density(mu)) / bf)
}

expectCochraneBayes <- function(result, case, ordered) {
  fits <- Filter(function(x) is.list(x) && !is.null(x[["bma"]]), result$state$other)
  expect_length(fits, sum(case$rows$n > 1))
  for (title in case$rows$endpoint) {
    out <- cochraneOutput(result, title)
    d <- case$inputs[case$inputs$endpoint == title, ]
    if (nrow(d) == 1L) {
      expectSingleStudy(out)
      next
    }
    evidence <- fixedEvidence(d, ordered)
    rows <- out$bmaTable$data
    expect_length(rows, 5L)
    expect_equal(rows[[1]]$BF, evidence$bf, tolerance = 1e-5)
    matches <- Filter(function(x) x$fixed$estimates["d", "mean"] == rows[[1]]$ES, fits)
    expect_length(matches, 1L)
    fit <- matches[[1L]]
    fixed <- fit$fixed$estimates["d", ]
    # Compare the sampled mean to quadrature using its Monte Carlo error.
    expect_lt(abs(fixed["mean"] - evidence$mean), 6 * fixed["sd"] / sqrt(fixed["n_eff"]))
    probs <- out$modelProbability$data
    post <- vapply(probs, "[[", 0, "postProb")
    expect_equal(vapply(probs, "[[", 0, "priorProb"), rep(0.25, 4))
    expect_equal(post, unname(fit$models$posterior))
    expect_equal(sum(post), 1)
    expect_equal(post[2] / post[1], evidence$bf, tolerance = 1e-5)
    # Equal prior model weights make the posterior odds Bayes factors.
    implied <- if (ordered) {
      # Model order is null, fixed, ordered, random.
      c(post[2:3] / post[1], post[3] / post[2], post[4] / post[1:2])
    } else {
      # Model order is fixed H0, fixed H1, random H0, random H1.
      c(post[2] / post[1], post[4] / post[3], post[4] / post[2],
        sum(post[c(2, 4)]) / sum(post[c(1, 3)]), sum(post[3:4]) / sum(post[1:2]))
    }
    expect_equal(vapply(rows, "[[", 0, "BF"), unname(implied))
    means <- fit$bma$estimates
    expected <- if (ordered) {
      rbind(means["fixed", ], means["ordered", ], fit$ordered$estimates["tau", ],
            means["random", ], fit$random$estimates["tau", ])
    } else {
      rbind(means["fixed", ], means["random", ], fit$random$estimates["tau", ], means["averaged", ])
    }
    for (i in seq_len(nrow(expected))) {
      row <- rows[[i]]
      expect_equal(c(row$ES, row$SD, row$lb, row$ub),
                   unname(expected[i, c("mean", "sd", "2.5%", "97.5%")]))
    }
    studies <- out$effectSizePerStudy$data
    forest <- cochranePlot(result, cochraneChild(out$forestContainer, "forestPlotEffect"))
    labels <- vapply(studies, "[[", "", "study")
    ids <- match(studyName(labels), d$study)
    expect_equal(sort(ids), seq_len(nrow(d)))
    expect_equal(vapply(studies, "[[", 0, "observedES"), d$yi[ids])
    samples <- if (ordered) fit$ordered$summary else fit$random$summary
    effects <- samples[paste0("dstudy[", seq_len(nrow(d)), "]"), ]
    expect_equal(vapply(studies, "[[", 0, "estimatedES"), unname(effects[, "mean"]))
    expect_equal(vapply(studies, "[[", 0, "estimatedLower"), unname(effects[, "2.5%"]))
    expect_equal(vapply(studies, "[[", 0, "estimatedUpper"), unname(effects[, "97.5%"]))
    expect_equal(forest$data$studyLabels, labels)
    expect_equal(forest$data$effectSize, d$yi[ids])
    expect_equal(forest$data$lower, d$yi[ids] - stats::qnorm(0.975) * d$se[ids])
    expect_equal(forest$data$upper, d$yi[ids] + stats::qnorm(0.975) * d$se[ids])
    if (ordered) {
      expect_true(all(fit$ordered$summary[grep("^dstudy", rownames(fit$ordered$summary)), "mean"] < 0))
      for (parameter in c("ES", "SE"))
        expect_true(inherits(cochranePlot(result, cochraneChild(out$postContainer, parameter)), "ggplot"))
    }
  }
}
