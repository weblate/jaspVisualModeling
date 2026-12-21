test_that("Linear modeling reports the unstandardized intercept and slope", {
  withr::local_package("jaspBase")
  # Balanced residuals are orthogonal to the intercept and predictor.
  x <- 1:32
  dataset <- data.frame(x = x, y = 2 + 3 * x + rep(c(1, -1, -1, 1), 8))
  options <- jaspTools::analysisOptions("linmod")
  options$dependent <- "y"
  options$variables <- "x"
  options$interactions <- list(list(components = list("x"), polynoms = FALSE))
  options$model <- options$modinf <- options$means <- options$diff <- FALSE
  options$sl <- TRUE

  results <- jaspTools::runAnalysis("linmod", dataset, options, view = FALSE)
  expect_equal(results$status, "complete")
  rows <- results$results$linmod_table_slopes$data
  expect_equal(rows[[1]]$val, 2)
  expect_equal(rows[[2]]$val, 3)
})
