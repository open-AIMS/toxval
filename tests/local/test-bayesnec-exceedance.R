# Compare toxval's exceedance with bayesnec predev on the same stored draws.
# Run by hand from the repository root with testthat::test_file().

skip_if_not_installed("bayesnec")

load_exceedance_fixture <- function(name) {
  env <- new.env()
  load(
    test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

manec <- load_exceedance_fixture("bayesnec_manec_example")
fits <- list(
  ecx4param = suppressMessages(bayesnec::pull_out(manec, model = "ecx4param")),
  model_set = manec,
  logx = load_exceedance_fixture("bayesnec_logx")
)

check_pair <- function(
  fit,
  threshold,
  estimate,
  proportion,
  control,
  cap,
  xform = NULL
) {
  tox_args <- list(
    object = fit,
    threshold = threshold,
    estimate = estimate,
    resolution = 100,
    x_range = c(control, cap)
  )
  bnec_args <- tox_args
  if (estimate == "ecx") {
    tox_args$proportion <- proportion
    bnec_args$ecx_val <- 100 * proportion
  }
  if (!is.null(xform)) {
    tox_args$xform <- xform
    bnec_args$xform <- xform
  }
  tox <- suppressWarnings(suppressMessages(do.call(
    toxval::exceedance,
    tox_args
  )))
  bnec <- suppressWarnings(suppressMessages(do.call(
    bayesnec::exceedance,
    bnec_args
  )))
  cols <- c("prob", "prob_lower", "prob_upper", "n_above", "n_below", "n_draws")
  actual <- unlist(tox[tox$direction == "decreasing", cols], use.names = FALSE)
  expected <- unlist(bnec[cols], use.names = FALSE)
  expect_equal(
    actual,
    expected,
    tolerance = 1e-12,
    info = paste(class(fit)[1], estimate, proportion, threshold)
  )
}

test_that("EC10 and EC50 agree for an equation, its model set and logx", {
  cap <- 1.67
  for (name in names(fits)) {
    fit <- fits[[name]]
    control <- if (name == "model_set") {
      min(fit$mod_fits[[1]]$fit$data$x)
    } else {
      min(fit$fit$data$x)
    }
    grid <- if (name == "logx") {
      exp(seq(log(control), log(cap), length.out = 100)[50])
    } else {
      seq(control, cap, length.out = 100)[50]
    }
    for (proportion in c(0.1, 0.5)) {
      for (threshold in c(control / 2, 1, grid, 1.65, cap, 2)) {
        check_pair(fit, threshold, "ecx", proportion, control, cap)
      }
    }
  }
})

test_that("NSEC agrees for the model set at the same thresholds", {
  fit <- fits$model_set
  control <- min(fit$mod_fits[[1]]$fit$data$x)
  cap <- 1.67
  grid <- seq(control, cap, length.out = 100)[50]
  for (threshold in c(control / 2, 1, grid, cap, 2)) {
    check_pair(fit, threshold, "nsec", NA_real_, control, cap)
  }
})

test_that("a decreasing xform reverses the censored end", {
  fit <- fits$ecx4param
  control <- min(fit$fit$data$x)
  cap <- 1.67
  xform <- function(x) 2 - x
  lower <- xform(cap)
  upper <- xform(control)
  thresholds <- c(lower - 0.1, lower, lower + 0.1, 1, upper, upper + 0.1)
  for (threshold in thresholds) {
    check_pair(fit, threshold, "ecx", 0.5, control, cap, xform = xform)
  }
  below <- suppressWarnings(toxval::exceedance(
    fit,
    threshold = lower - 0.1,
    estimate = "ecx",
    proportion = 0.5,
    resolution = 100,
    x_range = c(control, cap),
    xform = xform
  ))
  expect_gt(below$n_below[below$direction == "decreasing"], 0)
})

test_that("a threshold equal to a finite draw uses strict exceedance", {
  fit <- fits$ecx4param
  control <- min(fit$fit$data$x)
  cap <- 1.67
  tox_draws <- suppressWarnings(toxval::ecx(
    fit,
    proportion = 0.5,
    draws = TRUE,
    resolution = 100,
    x_range = c(control, cap)
  ))$draws[[1]]$value.draw
  bnec_draws <- suppressWarnings(suppressMessages(bayesnec::ecx(
    fit,
    ecx_val = 50,
    posterior = TRUE,
    resolution = 100,
    x_range = c(control, cap)
  )))
  finite <- which(
    is.finite(tox_draws) &
      tox_draws == as.numeric(bnec_draws) &
      !attr(bnec_draws, "censored")$above
  )
  expect_gt(length(finite), 0)
  threshold <- tox_draws[finite[1]]
  check_pair(fit, threshold, "ecx", 0.5, control, cap)

  result <- suppressWarnings(toxval::exceedance(
    fit,
    threshold = threshold,
    estimate = "ecx",
    proportion = 0.5,
    resolution = 100,
    x_range = c(control, cap)
  ))
  expect_equal(
    result$prob[result$direction == "decreasing"],
    mean(tox_draws > threshold)
  )
  expect_gt(sum(tox_draws == threshold, na.rm = TRUE), 0)
})
