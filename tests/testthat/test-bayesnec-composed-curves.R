testthat::skip_if_not_installed("bayesnec")

test_that("composed predictions match saved bayesnec posterior curves", {
  cases <- readRDS(test_path(
    "fixtures",
    "bayesnec_composed_reference_curves.rds"
  ))
  fits <- list()
  for (item in cases) {
    if (is.null(fits[[item$fit]])) {
      env <- new.env(parent = emptyenv())
      load(test_path("fixtures", paste0(item$fit, ".rda")), envir = env)
      fits[[item$fit]] <- env[[item$fit]]
    }
    args <- list(object = fits[[item$fit]], resolution = 30)
    if (!is.null(item$component)) {
      args$which <- item$component
    }
    pred <- suppressMessages(suppressWarnings(do.call(
      toxval_predict,
      args
    )))
    expect_equal(pred$x_vec, item$grid, info = item$fit)
    expect_equal(
      pred$curves,
      item$curves,
      tolerance = 1e-12,
      info = paste(item$fit, item$component)
    )
  }
})
