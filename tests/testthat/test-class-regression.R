test_that("existing fit classes retain the reference results", {
  read_fixture <- function(name) {
    env <- new.env(parent = emptyenv())
    load(test_path("fixtures", paste0(name, ".rda")), envir = env)
    env[[name]]
  }
  fits <- lapply(
    c("bnec_model_1", "bayesnec_manec_example", "brms_model_1", "nsec_drc_1"),
    read_fixture
  )
  names(fits) <- c("bayesnecfit", "bayesmanecfit", "brmsfit", "drc")
  dat <- data.frame(
    x = rep(c(0, 0.5, 1, 2, 3), each = 3),
    success = c(16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 3, 2, 1),
    failure = 20 - c(16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 3, 2, 1)
  )
  fits$glm <- stats::glm(
    cbind(success, failure) ~ x,
    data = dat,
    family = stats::binomial()
  )
  fits$toxval_pred <- toxval_predict(
    fits$brmsfit,
    x_var = "x",
    resolution = 30
  )
  baseline <- readRDS(test_path("fixtures", "class_regression_values.rds"))
  for (name in names(fits)) {
    common <- list(object = fits[[name]], resolution = 30)
    if (name %in% c("brmsfit", "glm")) {
      common$x_var <- "x"
    }
    if (name %in% c("drc", "glm")) {
      common <- c(common, list(n_boot = 50, seed = 42))
    }
    if (identical(name, "toxval_pred")) {
      common$resolution <- NULL
    }
    actual <- suppressWarnings(suppressMessages(list(
      ecx = do.call(ecx, c(common, list(proportion = 0.1, draws = TRUE))),
      nsec = do.call(nsec, c(common, list(draws = TRUE)))
    )))
    # Results on other platforms differ in the last digits, so compare to a
    # tolerance far below any change in an estimate.
    expect_equal(actual, baseline[[name]], tolerance = 1e-10, label = name)
  }
})

test_that("stored reference predictions retain their ECx and NSEC results", {
  baseline <- readRDS(test_path("fixtures", "class_regression_predictions.rds"))
  for (name in names(baseline$predictions)) {
    pred <- baseline$predictions[[name]]
    actual <- suppressWarnings(suppressMessages(list(
      ecx = ecx(pred, proportion = 0.1, draws = TRUE),
      nsec = nsec(pred, draws = TRUE)
    )))
    expect_equal(
      actual,
      baseline$results[[name]],
      tolerance = 1e-10,
      label = name
    )
  }
})

test_that("existing relative warnings keep their reference order", {
  env <- new.env(parent = emptyenv())
  load(test_path("fixtures", "bnec_model_1.rda"), envir = env)
  state <- .relative_warning_state
  previous <- state$warned
  on.exit(state$warned <- previous, add = TRUE)
  state$warned <- FALSE
  warnings <- character()
  withCallingHandlers(
    ecx(env$bnec_model_1, type = "relative", resolution = 10, x_control = -1),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(length(warnings) >= 2L)
  expect_match(warnings[[1L]], 'type = "relative"')
  expect_match(warnings[[2L]], "outside the range of the data")
})
