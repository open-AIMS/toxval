testthat::skip_if_not_installed("bayesnec")

test_that("composed class draws match the pinned bayesnec reference", {
  cases <- readRDS(test_path(
    "fixtures",
    "bayesnec_composed_reference_draws.rds"
  ))
  load_fit <- function(name) {
    env <- new.env(parent = emptyenv())
    load(test_path("fixtures", paste0(name, ".rda")), envir = env)
    env[[name]]
  }
  fits <- list()
  predictions <- new.env(parent = emptyenv())
  for (item in cases) {
    if (is.null(fits[[item$fit]])) {
      fits[[item$fit]] <- load_fit(item$fit)
    }
    fit <- fits[[item$fit]]
    args <- list(
      object = fit,
      resolution = 30,
      x_control = item$control,
      extrapolate = item$extrapolate,
      draws = TRUE
    )
    if (!is.null(item$pool)) {
      args$pool <- item$pool
    }
    if (item$metric == "ecx") {
      args$proportion <- item$x / 100
      args$type <- item$type
    }
    if (!is.null(item$component)) {
      args[[if (inherits(fit, "bayesnechurdlefit")) "which" else "dpar"]] <-
        item$component
    }
    if (
      identical(item$extrapolate, FALSE) &&
        !identical(item$pool, "mean_curve")
    ) {
      key <- paste(
        item$fit,
        item$control,
        if (is.null(item$component)) "combined" else item$component,
        sep = "/"
      )
      if (!exists(key, envir = predictions, inherits = FALSE)) {
        predict_args <- list(
          object = fit,
          resolution = 30,
          x_control = item$control
        )
        if (!is.null(item$component)) {
          predict_args[[
            if (inherits(fit, "bayesnechurdlefit")) {
              "which"
            } else {
              "dpar"
            }
          ]] <- item$component
        }
        assign(
          key,
          suppressMessages(suppressWarnings(do.call(
            toxval_predict,
            predict_args
          ))),
          envir = predictions
        )
      }
      args$object <- get(key, envir = predictions, inherits = FALSE)
      args$resolution <- NULL
      args$x_control <- NULL
      args$extrapolate <- NULL
      if (!is.null(item$component)) {
        args[[
          if (inherits(fit, "bayesnechurdlefit")) {
            "which"
          } else {
            "dpar"
          }
        ]] <- NULL
      }
    }
    result <- suppressMessages(suppressWarnings(do.call(
      if (item$metric == "ecx") ecx else nsec,
      args
    )))
    actual <- lapply(which(result$direction == "decreasing"), function(i) {
      result$draws[[i]]$value.draw
    })
    info <- paste(
      item$fit,
      item$metric,
      item$pool,
      item$type,
      item$x,
      item$component
    )
    expect_equal(length(actual), length(item$expected), info = info)
    for (j in seq_along(actual)) {
      a <- actual[[j]]
      b <- item$expected[[j]]
      expect_equal(length(a), length(b), info = info)
      expect_identical(is.finite(a), is.finite(b), info = info)
      expect_identical(is.na(a), is.na(b), info = info)
      expect_identical(
        sign(a[is.infinite(a)]),
        sign(b[is.infinite(b)]),
        info = info
      )
      finite <- is.finite(a) & is.finite(b)
      if (any(finite)) {
        expect_equal(a[finite], b[finite], tolerance = 2e-5, info = info)
      }
    }
    if (
      identical(item$pool, "mean_estimate") &&
        identical(item$control, "own") &&
        item$metric == "ecx"
    ) {
      expect_true(
        any(vapply(actual, function(x) any(is.finite(x)), logical(1))),
        info = info
      )
    }
  }
})
