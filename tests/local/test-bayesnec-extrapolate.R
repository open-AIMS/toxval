# Run with testthat::test_file(..., package = "toxval", load_package = "source").
# The installed bayesnec build must be predev at 3ee59ae.

skip_if_not_installed("bayesnec")

load_extrapolate_fixture <- function(name) {
  env <- new.env()
  load(
    test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

compare_extrapolate_draws <- function(
  fit,
  fixture,
  metric,
  type = NULL,
  effect = NULL,
  x_range = NULL,
  limit = 4.5,
  resolution = 200
) {
  common <- list(resolution = resolution, extrapolate = limit)
  if (!is.null(x_range)) {
    common$x_range <- x_range
  }
  if (metric == "ecx") {
    tv <- suppressWarnings(do.call(
      toxval::ecx,
      c(
        list(fit, type = type, proportion = effect / 100, draws = TRUE),
        common
      )
    ))
    bn <- suppressWarnings(suppressMessages(do.call(
      bayesnec::ecx,
      c(
        list(fit, type = type, ecx_val = effect, posterior = TRUE),
        common
      )
    )))
  } else {
    tv <- suppressWarnings(do.call(
      toxval::nsec,
      c(
        list(fit, sig_val = 0.01, draws = TRUE),
        common
      )
    ))
    bn <- suppressWarnings(suppressMessages(do.call(
      bayesnec::nsec,
      c(
        list(fit, sig_val = 0.01, posterior = TRUE),
        common
      )
    )))
  }
  tv_draw <- tv$draws[[1]]$value.draw
  bn_draw <- as.numeric(bn)
  bn_censored <- attr(bn, "censored")
  bn_above <- if (is.null(bn_censored)) {
    is.infinite(bn_draw)
  } else {
    bn_censored$above
  }
  crossed <- is.finite(tv_draw) & is.finite(bn_draw)
  max_difference <- if (any(crossed)) {
    max(abs(tv_draw[crossed] - bn_draw[crossed]))
  } else {
    0
  }
  label <- paste(fixture, metric, type, effect, limit, sep = ":")
  expect_identical(length(tv_draw), length(bn_draw), info = label)
  expect_identical(is.infinite(tv_draw), bn_above, info = label)
  expect_identical(
    sum(is.infinite(tv_draw)),
    sum(bn_above),
    info = label
  )
  expect_equal(
    tv_draw[crossed],
    bn_draw[crossed],
    tolerance = 2e-5,
    info = label
  )
  cat(sprintf(
    "%s: draws=%d censored=%d max_difference=%.9g\n",
    label,
    length(tv_draw),
    sum(is.infinite(tv_draw)),
    max_difference
  ))
  invisible(list(
    censored = sum(is.infinite(tv_draw)),
    difference = max_difference
  ))
}

test_that("extended ECx and NSEC draws agree with bayesnec predev", {
  for (fixture in c("bayesnec_ecx4param", "bayesnec_manec_example")) {
    fit <- load_extrapolate_fixture(fixture)
    first <- if (inherits(fit, "bayesmanecfit")) fit$mod_fits[[1]] else fit
    control <- min(first$fit$data$x)
    for (setting in list(
      list(range = NULL, limit = 4.5),
      list(range = c(control, 0.6), limit = 0.9),
      list(range = c(control, 0.6), limit = 2.5)
    )) {
      for (type in c("absolute", "relative", "range")) {
        for (effect in c(10, 50)) {
          compare_extrapolate_draws(
            fit,
            fixture,
            "ecx",
            type,
            effect,
            setting$range,
            setting$limit
          )
        }
      }
      compare_extrapolate_draws(
        fit,
        fixture,
        "nsec",
        x_range = setting$range,
        limit = setting$limit
      )
    }
  }
})

test_that("an inline log predictor agrees on extended fitted-scale draws", {
  fit <- load_extrapolate_fixture("bayesnec_logx")
  for (type in c("absolute", "relative", "range")) {
    for (effect in c(10, 50)) {
      compare_extrapolate_draws(
        fit,
        "bayesnec_logx",
        "ecx",
        type,
        effect,
        limit = 4.5
      )
    }
  }
  compare_extrapolate_draws(fit, "bayesnec_logx", "nsec", limit = 4.5)
  control <- min(fit$fit$data$x)
  short <- compare_extrapolate_draws(
    fit,
    "bayesnec_logx",
    "ecx",
    "absolute",
    10,
    x_range = c(control, 0.3),
    limit = 1.5
  )
  expect_identical(short$censored, 386L)
  expect_lte(short$difference, 3.6e-7)
})

test_that("equal bounds and invalid lower bounds follow bayesnec", {
  fit <- load_extrapolate_fixture("bayesnec_ecx4param")
  compare_extrapolate_draws(
    fit,
    "bayesnec_ecx4param",
    "ecx",
    "absolute",
    10,
    limit = max(fit$fit$data$x)
  )
  logx <- load_extrapolate_fixture("bayesnec_logx")
  expect_error(
    toxval::ecx(logx, extrapolate = c(0, 4.5)),
    "finite on the fitted predictor scale"
  )
  expect_error(
    bayesnec::ecx(logx, extrapolate = c(0, 4.5)),
    "-Inf on the scale"
  )
  expect_error(
    suppressMessages(toxval::nsec(
      fit,
      resolution = 200,
      extrapolate = c(-1000, 4.5)
    )),
    "more than 20,000"
  )
  expect_error(
    suppressMessages(bayesnec::nsec(
      fit,
      resolution = 200,
      extrapolate = c(-1000, 4.5)
    )),
    "more than 20,000"
  )
})
