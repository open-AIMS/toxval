skip_if_not_installed("bayesnec")

# The single-equation bnec() fits among the fixtures: nechorme on a beta
# response, nec4param and ecx4param on a gaussian one (both pulled out of
# manec_example), nec3param on a binomial one, and ecx4param with its
# predictor log-transformed inside crf().
bnec_single_fits <- function() {
  list(
    bnec_model_1 = bnec_model_1,
    bayesnec_nec4param = bayesnec_nec4param,
    bayesnec_ecx4param = bayesnec_ecx4param,
    bayesnec_binomial = bayesnec_binomial,
    bayesnec_logx = bayesnec_logx
  )
}

# the curves --------------------------------------------------------------

test_that("toxval_predict on a bayesnecfit gives the curves bayesnec predicts", {
  fits <- bnec_single_fits()
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    pred <- toxval_predict(fit, resolution = 50)
    # bayesnec's own posterior_epred() method, over the same grid
    newdata <- bayesnec::bnec_newdata(fit, resolution = 50)
    newdata[[pred$meta$x_var]] <- as.numeric(pred$x_vec)
    expected <- brms::posterior_epred(
      fit,
      newdata = newdata
    )
    expect_identical(unname(pred$curves[[1]]), unname(expected), info = nm)
  }
})

test_that("an inline log predictor has an even fitted grid with exact recorded ends", {
  fit <- bayesnec_logx
  pred <- toxval_predict(fit, resolution = 50)
  ends <- range(fit$fit$data$x)

  expect_length(pred$x_vec, 50)
  expect_identical(unname(pred$x_vec[c(1, 50)]), unname(ends))
  expect_identical(pred$meta$x_control, ends[1])
  expect_identical(pred$meta$x_axis, "fitted")
  expect_equal(
    diff(log(pred$x_vec)),
    rep(diff(log(ends)) / 49, 49),
    tolerance = 1e-12
  )

  controlled <- suppressWarnings(toxval_predict(
    fit,
    resolution = 50,
    x_control = 0.01
  ))
  expect_identical(unname(controlled$x_vec[1]), 0.01)
  expect_equal(
    diff(log(controlled$x_vec)),
    rep(diff(log(c(0.01, ends[2]))) / 49, 49),
    tolerance = 1e-12
  )
})

test_that("inline predictions do not retain their fitted objects", {
  fit <- bayesnec_logx
  pred <- toxval_predict(fit, resolution = 50)
  expect_identical(pred, toxval_predict(fit, resolution = 50))
  expect_identical(
    environment(attr(pred$x_vec, "fitted_axis")$inverse),
    baseenv()
  )

  padded <- fit
  padded$padding <- raw(5e6)
  padded_pred <- toxval_predict(padded, resolution = 50)
  expect_identical(
    length(serialize(pred, NULL)),
    length(serialize(padded_pred, NULL))
  )
})

test_that("named crf arguments and bare predictors keep the correct grid", {
  fit <- bayesnec_logx
  fit$bayesnecformula[[3]] <- quote(crf(model = "ecx4param", x = log(x)))
  pred <- toxval_predict(fit, resolution = 50)
  expect_identical(pred$meta$x_axis, "fitted")
  expect_equal(
    diff(log(as.numeric(pred$x_vec))),
    rep(diff(log(range(fit$fit$data$x))) / 49, 49)
  )

  bare <- fit
  bare$bayesnecformula[[3]] <- quote(crf(x, model = "ecx4param"))
  bare_ecx <- ecx(bare, resolution = 50, draws = TRUE)$draws[[1]]$value.draw
  bare_nsec <- nsec(bare, resolution = 50, draws = TRUE)$draws[[1]]$value.draw

  for (term in list(
    quote(crf(I(x), model = "ecx4param")),
    quote(crf((x), model = "ecx4param"))
  )) {
    fit$bayesnecformula[[3]] <- term
    pred <- toxval_predict(fit, resolution = 50)
    expect_identical(pred$meta$x_axis, "recorded")
    expect_null(attr(pred$x_vec, "fitted_axis"))
    expect_identical(
      pred$x_vec,
      seq(min(fit$fit$data$x), max(fit$fit$data$x), length.out = 50)
    )
    expect_identical(
      ecx(fit, resolution = 50, draws = TRUE)$draws[[1]]$value.draw,
      bare_ecx
    )
    expect_identical(
      nsec(fit, resolution = 50, draws = TRUE)$draws[[1]]$value.draw,
      bare_nsec
    )
  }
  # bayesnec refuses these at fitting, but reads their formula operators as x.
  for (term in list(
    quote(crf(+x, model = "ecx4param")),
    quote(crf(x - 1, model = "ecx4param")),
    quote(crf(x^2, model = "ecx4param")),
    quote(crf(-x, model = "ecx4param"))
  )) {
    fit$bayesnecformula[[3]] <- term
    expect_null(toxval:::bnec_inline_call(fit))
  }
})

test_that("an inline shifted log predictor inverts the fitted grid", {
  fit <- bayesnec_logx
  fit$bayesnecformula[[3]] <- quote(crf(log(x + 0.1), model = "ecx4param"))
  pred <- toxval_predict(fit, resolution = 50)

  expect_identical(unname(pred$x_vec[c(1, 50)]), range(fit$fit$data$x))
  expect_equal(
    diff(log(pred$x_vec + 0.1)),
    rep(diff(range(log(fit$fit$data$x + 0.1))) / 49, 49),
    tolerance = 1e-12
  )
})

test_that("an unrecognised monotone inline predictor uses numeric inversion", {
  fit <- bayesnec_logx
  fit$bayesnecformula[[3]] <- quote(crf(I(log(x)^3), model = "ecx4param"))
  pred <- toxval_predict(fit, resolution = 30)
  axis <- attr(pred$x_vec, "fitted_axis")

  expect_identical(unname(pred$x_vec[c(1, 30)]), range(fit$fit$data$x))
  expect_equal(log(as.numeric(pred$x_vec))^3, axis$values, tolerance = 1e-6)
  expect_type(axis$inverse, "list")
  expect_identical(pred, toxval_predict(fit, resolution = 30))

  fit$bayesnecformula[[3]] <- quote(crf(sin(x), model = "ecx4param"))
  expect_error(
    toxval_predict(fit, resolution = 30),
    "inline predictor transformation has no monotone inverse"
  )
  expect_error(
    toxval_predict(fit, resolution = 2),
    "inline predictor transformation has no monotone inverse"
  )
})

test_that("numeric inversion remains accurate on a small recorded range", {
  fit <- bayesnec_logx
  fit$bayesnecformula[[3]] <- quote(crf(log(x, base = 10), model = "ecx4param"))
  recorded <- seq(1e-9, 1e-6, length.out = 50)
  grid <- toxval:::bnec_fitted_grid(fit, recorded, "x")
  expected <- 10^seq(-9, -6, length.out = 50)
  expect_equal(grid$recorded, expected, tolerance = 1e-6)
  expect_lt(max(abs(grid$recorded / expected - 1)), 1e-6)

  x_vec <- grid$recorded
  attr(x_vec, "fitted_axis") <- grid$axis
  crossing <- toxval:::find_crossings(
    c(1, 0, rep(0, 48)),
    x_vec,
    0.5
  )$decreasing
  exact <- 10^mean(seq(-9, -6, length.out = 50)[1:2])
  expect_lt(abs(crossing / exact - 1), 1e-6)
})

test_that("a non-finite fitted endpoint keeps the recorded grid", {
  recorded <- seq(0, 3, length.out = 30)
  expect_null(toxval:::bnec_fitted_grid(bayesnec_logx, recorded, "x"))
})

test_that("the supported inline inverse forms return recorded concentrations", {
  x <- 1.4
  expressions <- list(
    quote(log(x)),
    quote(log10(x)),
    quote(log2(x)),
    quote(log1p(x)),
    quote(sqrt(x)),
    quote(exp(x)),
    quote(log(x + 0.1)),
    quote(log(0.1 + x)),
    quote(log(x - 0.1)),
    quote(I(log(x + 0.1)))
  )
  for (expr in expressions) {
    inverse <- toxval:::bnec_closed_inverse(expr)
    expect_true(is.function(inverse))
    expect_equal(
      as.numeric(inverse(as.numeric(eval(expr)))),
      x,
      tolerance = 1e-12
    )
  }
})

test_that("an untransformed bayesnec fit keeps the recorded grid", {
  fit <- bayesnec_ecx4param
  pred <- toxval_predict(fit, resolution = 200)

  expect_identical(pred$meta$x_axis, "recorded")
  expect_null(attr(pred$x_vec, "fitted_axis"))
  expect_identical(
    pred$x_vec,
    seq(min(fit$fit$data$x), max(fit$fit$data$x), length.out = 200)
  )
})

test_that("inline log EC10 and NSEC draws agree with bayesnec", {
  fit <- bayesnec_logx
  fitted_step <- diff(log(range(fit$fit$data$x))) / 199
  tolerance <- .Machine$double.eps^0.25 * fitted_step * max(fit$fit$data$x)
  toxval_ecx <- ecx(fit, resolution = 200, draws = TRUE)$draws[[1]]$value.draw
  toxval_nsec <- nsec(fit, resolution = 200, draws = TRUE)$draws[[1]]$value.draw
  bnec_ecx <- as.numeric(bayesnec::ecx(
    fit,
    ecx_val = 10,
    resolution = 200,
    posterior = TRUE
  ))
  bnec_nsec <- as.numeric(bayesnec::nsec(
    fit,
    resolution = 200,
    posterior = TRUE
  ))

  expect_lte(max(abs(toxval_ecx - bnec_ecx)), tolerance)
  expect_lte(max(abs(toxval_nsec - bnec_nsec)), tolerance)
})

test_that("toxval_predict on a bayesnecfit takes x_vec from bayesnec's grid", {
  grid <- bayesnec::bnec_newdata(bnec_model_1, resolution = 50)
  pred <- toxval_predict(bnec_model_1, resolution = 50)

  expect_identical(pred$x_vec, grid$x)
  expect_equal(range(pred$x_vec), range(bnec_model_1$fit$data$x))
})

test_that("a bayesnecfit uses its recorded control for the grid and endpoints", {
  fit <- bayesnec_ecx4param
  fit$x_control <- 0.001
  fit$call_args$x_control <- 0.2

  expect_warning(
    pred <- toxval_predict(fit, resolution = 50),
    "lies outside the range of the data"
  )
  expect_identical(pred$x_vec[1], 0.001)
  expect_identical(pred$meta$x_control, 0.001)
  expect_identical(
    pred$x_vec,
    bayesnec::bnec_newdata(fit, resolution = 50)$x
  )
  for (f in list(ecx, nsec)) {
    inherited <- suppressWarnings(f(fit, resolution = 50, draws = TRUE))
    explicit <- suppressWarnings(f(
      fit,
      resolution = 50,
      draws = TRUE,
      x_control = 0.001
    ))
    expect_identical(inherited, explicit)
  }
})

test_that("an explicit control overrides a bayesnecfit record", {
  fit <- bayesnec_ecx4param
  fit$x_control <- 0.001
  pred <- toxval_predict(fit, resolution = 50, x_control = 0.05)

  expect_identical(pred$x_vec[1], 0.05)
  expect_identical(pred$meta$x_control, 0.05)
  for (f in list(ecx, nsec)) {
    overridden <- suppressWarnings(f(fit, resolution = 50, x_control = 0.05))
    unrecorded <- fit
    unrecorded$x_control <- NULL
    expected <- suppressWarnings(f(
      unrecorded,
      resolution = 50,
      x_control = 0.05
    ))
    expect_identical(overridden, expected)
  }
})

test_that("a bayesnecfit without a control record uses the observed minimum", {
  fit <- bayesnec_ecx4param
  fit$x_control <- NULL
  fit$call_args$x_control <- NULL
  pred <- toxval_predict(fit, resolution = 50)

  expect_identical(pred$x_vec[1], min(fit$fit$data$x))
  expect_identical(pred$meta$x_control, min(fit$fit$data$x))
})

test_that("a bayesnecfit reads a control from call_args when x_control is absent", {
  fit <- bayesnec_ecx4param
  fit$call_args$x_control <- 0.05

  expect_identical(toxval_predict(fit, resolution = 50)$meta$x_control, 0.05)
  expect_identical(bayesnec::bnec_newdata(fit, resolution = 50)$x[1], 0.05)
})

test_that("a bayesmanecfit reads the first equation's control", {
  fit <- bayesnec_manec_example
  fit$x_control <- 0.2
  for (m in names(fit$mod_fits)) {
    fit$mod_fits[[m]]$call_args$x_control <- 0.001
  }

  expect_warning(
    pred <- toxval_predict(fit, resolution = 50),
    "lies outside the range of the data"
  )
  expect_identical(pred$x_vec[1], 0.001)
  expect_identical(pred$meta$x_control, 0.001)
  expect_identical(bayesnec::bnec_newdata(fit, resolution = 50)$x[1], 0.001)
  override <- toxval_predict(fit, resolution = 50, x_control = 0.05)
  expect_identical(override$meta$x_control, 0.05)
  for (f in list(ecx, nsec)) {
    inherited <- suppressWarnings(f(fit, resolution = 50))
    explicit <- suppressWarnings(f(fit, resolution = 50, x_control = 0.001))
    expect_identical(inherited, explicit)
  }
})

test_that("a bayesmanecfit refuses differing recorded controls", {
  fit <- bayesnec_manec_example
  fit$mod_fits[[1]]$call_args$x_control <- 0.001
  fit$mod_fits[[2]]$call_args$x_control <- 0.02

  expect_identical(toxval:::bnec_recorded_x_control(fit), 0.001)
  expect_identical(bayesnec::bnec_newdata(fit, resolution = 50)$x[1], 0.001)
  expect_error(
    toxval_predict(fit, resolution = 50),
    "nec4param = 0.001, ecx4param = 0.02; supply an explicit `x_control` to use one control for the set",
    fixed = TRUE
  )
  expect_identical(
    toxval_predict(fit, resolution = 50, x_control = 0.05)$meta$x_control,
    0.05
  )

  fit$mod_fits[[2]]$call_args$x_control <- NULL
  expect_error(
    toxval_predict(fit, resolution = 50),
    "nec4param = 0.001, ecx4param = none",
    fixed = TRUE
  )
})

test_that("a crf(log(x)) fit reads a record on the original predictor scale", {
  fit <- bayesnec_logx
  fit$call_args$x_control <- 0.01

  expect_warning(
    pred <- toxval_predict(fit, resolution = 50),
    "lies outside the range of the data"
  )
  expect_identical(pred$x_vec[1], 0.01)
  expect_identical(pred$meta$x_control, 0.01)
  expect_identical(bayesnec::bnec_newdata(fit, resolution = 50)$x[1], 0.01)
  expect_identical(
    suppressWarnings(ecx(fit, resolution = 50)),
    suppressWarnings(ecx(fit, resolution = 50, x_control = 0.01))
  )
  expect_identical(
    suppressWarnings(nsec(fit, resolution = 50)),
    suppressWarnings(nsec(fit, resolution = 50, x_control = 0.01))
  )
})

test_that("a nonfinite control read from a fit record names the override", {
  fit <- bayesnec_logx
  fit$call_args$x_control <- -1

  for (f in list(toxval_predict, ecx, nsec)) {
    expect_error(
      suppressWarnings(f(fit, resolution = 50)),
      "control -1 read from the fit's record gives no finite prediction; supply an explicit `x_control` to override it",
      fixed = TRUE
    )
  }
})

test_that("a malformed control record names the record", {
  for (value in list(NA_real_, "bad")) {
    fit <- bayesnec_ecx4param
    fit$call_args$x_control <- value
    expect_error(
      toxval_predict(fit, resolution = 50),
      "The `x_control` recorded in the fit must be one finite number; supply an explicit `x_control` to override it",
      fixed = TRUE
    )
  }
})

test_that("an x_range mismatch identifies a recorded control", {
  fit <- bayesnec_ecx4param
  fit$call_args$x_control <- 0.001
  low <- min(fit$fit$data$x)

  expect_error(
    toxval_predict(fit, resolution = 50, x_range = c(low, 2)),
    "`x_range` must start at the control concentration, 0.001, read from the fit's record",
    fixed = TRUE
  )
  expect_identical(
    toxval_predict(
      fit,
      resolution = 50,
      x_range = c(low, 2),
      x_control = low
    )$meta$x_control,
    low
  )
})

test_that("toxval_predict on a bayesnecfit ends the grid at a supplied x_range", {
  x_min <- min(bnec_model_1$fit$data$x)
  pred <- toxval_predict(bnec_model_1, resolution = 50, x_range = c(x_min, 1))

  expect_equal(range(pred$x_vec), c(x_min, 1))
  expect_length(pred$x_vec, 50)
  expect_identical(pred$meta$x_control, x_min)
})

test_that("toxval_predict on a bayesnecfit starts the grid at x_control", {
  pred <- toxval_predict(
    bnec_model_1,
    resolution = 50,
    x_control = 0.6,
    x_range = c(0.6, 1)
  )

  expect_identical(pred$x_vec, seq(0.6, 1, length.out = 50))
  expect_identical(pred$meta$x_control, 0.6)
})

test_that("toxval_predict on a bayesnecfit refuses an x_range that does not start at the control concentration", {
  expect_error(
    toxval_predict(bnec_model_1, resolution = 50, x_range = c(0.6, 1)),
    "`x_range` must start at the control concentration, 0.5, not 0.6",
    fixed = TRUE
  )
})

test_that("toxval_predict on a bayesmanecfit starts the grid at x_control", {
  pred <- toxval_predict(
    bayesnec_manec_example,
    resolution = 50,
    x_control = 0.5,
    x_range = c(0.5, 2)
  )

  expect_identical(pred$x_vec, seq(0.5, 2, length.out = 50))
  expect_identical(pred$meta$x_control, 0.5)
})

test_that("ecx() passes x_control to a bayesnecfit", {
  # the increasing ECx of nechorme is censored in most realisations and warns
  result <- suppressWarnings(ecx(
    bnec_model_1,
    proportion = 0.1,
    resolution = 50,
    x_control = 0.6,
    x_range = c(0.6, 1)
  ))

  expect_s3_class(result, "toxval")
  expect_true(all(c(result$conf.low, result$conf.high) >= 0.6))
})

test_that("toxval_predict on a bayesnecfit records the required meta fields", {
  pred <- toxval_predict(bayesnec_nec4param, resolution = 50)
  meta <- pred$meta

  expect_identical(meta$source_class, "bayesnecfit")
  expect_identical(meta$x_var, "x")
  expect_null(meta$group_var)
  expect_identical(meta$x_control, min(bayesnec_nec4param$fit$data$x))
  expect_identical(meta$family, "gaussian")
  expect_identical(meta$realisation, "draws")
  expect_equal(meta$n_realisation, brms::ndraws(bayesnec_nec4param$fit))
  expect_null(meta$seed)
  expect_identical(ncol(pred$keys), 0L)
  expect_identical(
    pred$threshold[[1]],
    unname(
      brms::as_draws_df(
        bayesnec_nec4param$fit,
        variable = "b_nec_Intercept"
      )$b_nec_Intercept
    )
  )
})

test_that("a two-part bayesnec threshold belongs only to its mu component", {
  object <- list(
    fit = list(
      family = list(family = "hurdle_gamma"),
      formula = list(pforms = list(nec = stats::as.formula("nec ~ 1")))
    )
  )
  expect_null(toxval:::bnec_threshold(object, NULL, NULL, NA, dpar = "hu"))
  expect_null(toxval:::bnec_threshold(object, NULL, NULL, NA))
  object$fit$family$family <- "zero_inflated_beta"
  expect_null(toxval:::bnec_threshold(object, NULL, NULL, NA, dpar = "zi"))
})

test_that("toxval_predict on a bayesnecfit reports a crf(log(x)) predictor in x", {
  pred <- toxval_predict(bayesnec_logx, resolution = 50)

  # the grid is over x as recorded, not log(x), which is negative below x = 1
  expect_equal(range(pred$x_vec), range(bayesnec_nec_data$x))
  expect_true(all(pred$x_vec > 0))
  expect_identical(pred$meta$x_var, "x")
})

test_that("toxval_predict on a binomial bayesnecfit gives a proportion", {
  pred <- toxval_predict(bayesnec_binomial, resolution = 50)

  expect_true(all(pred$curves[[1]] >= 0 & pred$curves[[1]] <= 1))
  expect_identical(response_upper_bound(pred$meta, pred$keys, 1), 1)
})

# x_var and group_var -----------------------------------------------------

test_that("toxval_predict on a bayesnecfit reads x_var from the crf() term", {
  pred <- toxval_predict(bayesnec_binomial, resolution = 50)
  expect_identical(pred$meta$x_var, "x")

  expect_identical(
    toxval_predict(bayesnec_binomial, x_var = "x", resolution = 50),
    pred
  )
})

test_that("toxval_predict on a bayesnecfit errors on a different x_var", {
  expect_error(
    toxval_predict(bayesnec_binomial, x_var = "n"),
    "`x_var` must be 'x', the predictor in the `crf()` term of `object`, not 'n'.",
    fixed = TRUE
  )
})

test_that("toxval_predict on a bayesnecfit rejects an absent group_var", {
  expect_error(
    toxval_predict(bnec_model_1, group_var = "g"),
    "`group_var` must name a column of the data in `object`",
    fixed = TRUE
  )
})

# refusals ----------------------------------------------------------------

test_that("toxval_predict refuses one level of a joint refit", {
  fit <- bnec_model_1
  class(fit) <- c("bayesnecjointlevel", class(fit))

  expect_error(
    toxval_predict(fit),
    "`object` must not be one level of a `bnec_joint()` refit",
    fixed = TRUE
  )
})

test_that("toxval_predict reads the expected response of a joint two-part fit", {
  pred <- toxval_predict(bayesnec_joint_hurdle_gamma, resolution = 30)
  newdata <- bayesnec::bnec_newdata(
    bayesnec_joint_hurdle_gamma,
    resolution = 30,
    x_range = range(pred$x_vec)
  )
  expected <- brms::posterior_epred(
    bayesnec_joint_hurdle_gamma,
    newdata = newdata
  )
  expect_equal(pred$curves[[1]], expected, tolerance = 1e-12)
  expect_true(isTRUE(pred$meta$relative_unavailable))
})

test_that("toxval_predict refuses the count part of a bnec_hurdle() fit", {
  fit <- bnec_model_1
  fit$fit$family$family <- "poisson"
  attr(fit$bayesnecformula, "bayesnec_internal_truncation") <- TRUE

  expect_error(
    toxval_predict(fit),
    "`object` must not be the zero-truncated count part of a `bnec_hurdle()` fit",
    fixed = TRUE
  )
})

test_that("toxval_predict refuses a bayesnec subclass without a method", {
  fit <- structure(list(), class = c("bayesnecfuturefit", "bnecfit"))
  expect_error(toxval_predict(fit), "bayesnecfuturefit", fixed = TRUE)
})

test_that("toxval_predict on a bayesnecfit errors when bayesnec is not installed", {
  local_mocked_bindings(bayesnec_available = function() FALSE)

  expect_error(
    toxval_predict(bnec_model_1),
    "`bayesnec` must be installed to compute on a 'bayesnecfit'.",
    fixed = TRUE
  )
})

test_that("a misspelt or abbreviated argument errors for the bayesnec classes", {
  expect_error(
    ecx(bnec_model_1, proprtion = 0.5),
    "`...` must be unused for a `bayesnecfit`, not 'proprtion'"
  )
  expect_error(
    toxval_predict(bayesnec_manec_example, resol = 20),
    "`...` must be unused for a `bayesmanecfit`, not 'resol'"
  )
})

# the metric functions ----------------------------------------------------

test_that("a bayesnecfit toxval_pred passes through the compute functions", {
  pred <- toxval_predict(bayesnec_ecx4param, resolution = 50)

  ecx_rows <- summarise_metric(compute_ecx(pred), pred, "ecx")
  nsec_rows <- summarise_metric(compute_nsec(pred), pred, "nsec")

  expect_s3_class(ecx_rows, "toxval")
  expect_s3_class(nsec_rows, "toxval")
  expect_identical(ecx_rows$direction, c("decreasing", "increasing"))
  expect_identical(nsec_rows$direction, c("decreasing", "increasing"))
})

test_that("ecx() on a bayesnecfit returns a toxval tibble", {
  fits <- bnec_single_fits()
  for (nm in names(fits)) {
    # nechorme rises before it falls, so the increasing ECx of bnec_model_1 is
    # censored in most realisations and warns, which test-summarise.R
    # tests; only the class of the result is tested here
    result <- suppressWarnings(ecx(fits[[nm]], resolution = 50))
    expect_s3_class(result, "toxval")
    expect_identical(nrow(result), 2L, info = nm)
    expect_identical(
      pillar::tbl_sum(result)[["Model"]],
      "bayesnecfit",
      info = nm
    )
  }
})

test_that("nsec() on a bayesnecfit returns a toxval tibble", {
  fits <- bnec_single_fits()
  for (nm in names(fits)) {
    result <- suppressWarnings(nsec(fits[[nm]], resolution = 50))
    expect_s3_class(result, "toxval")
    expect_identical(result$direction, c("decreasing", "increasing"))
    expect_identical(
      pillar::tbl_sum(result)[["Model"]],
      "bayesnecfit",
      info = nm
    )
  }
})

test_that("nsec() on a bayesnecfit gives the same result under either anchor", {
  model <- nsec(bayesnec_ecx4param, resolution = 50)
  component <- nsec(bayesnec_ecx4param, resolution = 50, anchor = "component")

  expect_identical(component$anchor, c("component", "component"))
  expect_identical(component$estimate, model$estimate)
  expect_identical(component$reference, model$reference)
})

# the model average --------------------------------------------------------

# bayesnec's own averaged prediction of a model set, over its own grid
bnec_average <- function(fit, resolution = 50) {
  brms::posterior_epred(
    fit,
    newdata = bayesnec::bnec_newdata(fit, resolution = resolution)
  )
}

test_that("toxval_predict on a bayesmanecfit gives the curves bayesnec averages", {
  # manec_example holds no stored index, so bayesnec rebuilds it from seed 216
  pred <- toxval_predict(bayesnec_manec_example, resolution = 50)

  expect_identical(
    unname(pred$curves[[1]]),
    unname(bnec_average(bayesnec_manec_example))
  )
})

test_that("toxval_predict on a bayesmanecfit records the model of each realisation", {
  fit <- bayesnec_manec_example
  pred <- toxval_predict(fit, resolution = 50)
  model_set <- names(fit$mod_fits)
  weights <- fit$mod_stats[model_set, "wi"]

  # each model keeps round(n * weight) of the n = 100 draws, bound in the
  # order of mod_fits
  expect_identical(
    pred$meta$draw_model,
    rep(model_set, round(100 * weights))
  )
  expect_identical(
    as.vector(table(factor(pred$meta$draw_model, levels = model_set))),
    as.integer(round(100 * weights))
  )
  expect_equal(pred$meta$model_weights, stats::setNames(weights, model_set))
  expect_equal(pred$meta$seed, 216)
  expect_identical(pred$meta$source_class, "bayesmanecfit")
  expect_identical(pred$meta$family, "gaussian")
  expect_identical(pred$meta$n_realisation, 100L)
  expect_identical(
    pred$meta$x_control,
    min(fit$mod_fits[[1]]$fit$data$x)
  )
})

test_that("toxval_predict on a bayesmanecfit leaves the random number state unchanged", {
  # a non-default normal kind shows that the kinds are restored, not only the
  # seed
  withr::local_seed(42, .rng_normal_kind = "Box-Muller")
  seed_before <- get(".Random.seed", envir = globalenv())
  kind_before <- RNGkind()

  first <- toxval_predict(bayesnec_manec_example, resolution = 50)

  expect_identical(get(".Random.seed", envir = globalenv()), seed_before)
  expect_identical(RNGkind(), kind_before)
  expect_identical(
    toxval_predict(bayesnec_manec_example, resolution = 50),
    first
  )
})

test_that("toxval_predict on a bayesmanecfit uses a stored index made for the same draws", {
  fit <- bayesnec_manec_example
  fit$w_draw_index <- list(nec4param = 1:80, ecx4param = 81:100)
  fit$w_draw_seed <- 7L
  fit$sample_size <- 100

  pred <- toxval_predict(fit, resolution = 50)

  expect_identical(unname(pred$curves[[1]]), unname(bnec_average(fit)))
  expect_identical(
    pred$meta$draw_model,
    rep(c("nec4param", "ecx4param"), c(80, 20))
  )
  expect_identical(pred$meta$seed, 7L)
})

test_that("toxval_predict on a bayesmanecfit rebuilds an index made for other draws", {
  fit <- bayesnec_manec_example
  fit$w_draw_index <- list(nec4param = 1:80, ecx4param = 81:100)
  fit$w_draw_seed <- 7L
  # the stored index was made for 99 draws, not the 100 each model holds
  fit$sample_size <- 99

  pred <- toxval_predict(fit, resolution = 50)

  expect_identical(unname(pred$curves[[1]]), unname(bnec_average(fit)))
  expect_identical(
    as.vector(table(factor(
      pred$meta$draw_model,
      levels = names(fit$mod_fits)
    ))),
    c(83L, 17L)
  )
  expect_identical(pred$meta$seed, 7L)
})

test_that("a legacy undercount keeps the index used by bayesnec", {
  fit <- bayesnec_manec_example
  fit$w_draw_index <- list(nec4param = 1:80, ecx4param = 81:99)
  fit$w_draw_seed <- 7L
  fit$sample_size <- 99
  # Legacy formula: ceiling(148 / 3 * 2) = 99, although the fits hold 100.
  fit$mod_fits[[1]]$fit$fit@sim$iter <- 198L
  fit$mod_fits[[1]]$fit$fit@sim$warmup <- 50L
  fit$mod_fits[[1]]$fit$fit@sim$thin <- 3L
  fit$mod_fits[[1]]$fit$fit@sim$chains <- 2L
  expect_true(toxval:::bnec_undercounted_set(fit, 100L))

  weights <- stats::setNames(
    fit$mod_stats[names(fit$mod_fits), "wi"],
    names(fit$mod_fits)
  )
  index <- toxval:::bnec_draw_index(fit, names(fit$mod_fits), weights, 100L)

  expect_identical(index$rows, fit$w_draw_index)
  expect_identical(index$seed, 7L)

  fit$w_draw_index <- NULL
  rebuilt <- toxval:::bnec_draw_index(fit, names(fit$mod_fits), weights, 100L)
  expect_lte(max(unlist(rebuilt$rows)), 99L)
  expect_identical(
    unname(lengths(rebuilt$rows)),
    as.integer(round(99 * weights))
  )
})

test_that("toxval_predict on a bayesmanecfit keeps the weight of a model given no draws", {
  fit <- bayesnec_manec_example
  fit$mod_stats[c("nec4param", "ecx4param"), "wi"] <- c(0.999, 0.001)

  pred <- toxval_predict(fit, resolution = 50)

  # round(100 * 0.001) is 0, so ecx4param gives no realisation
  expect_identical(pred$meta$draw_model, rep("nec4param", 100))
  expect_equal(
    pred$meta$model_weights,
    c(nec4param = 0.999, ecx4param = 0.001)
  )
  expect_named(pred$meta$model_control[[1]], c("nec4param", "ecx4param"))
  expect_identical(unname(pred$curves[[1]]), unname(bnec_average(fit)))
})

test_that("toxval_predict refuses a bayesmanecfit whose models differ in family", {
  fit <- bayesnec_manec_example
  fit$mod_fits$ecx4param$fit$family$family <- "beta"

  expect_error(
    toxval_predict(fit),
    "Every model in `object` must have the same family, not 'gaussian' and 'beta'.",
    fixed = TRUE
  )
})

test_that("toxval_predict refuses a bayesmanecfit with a two-part family", {
  fit <- bayesnec_manec_example
  fit$mod_fits$ecx4param$fit$family$family <- "hurdle_gamma"

  expect_error(
    toxval_predict(fit),
    "`object` must not be fitted with the family 'hurdle_gamma'",
    fixed = TRUE
  )
})

test_that("toxval_predict on a bayesmanecfit rejects an absent group_var", {
  expect_error(
    toxval_predict(bayesnec_manec_example, group_var = "g"),
    "`group_var` must name a column of the data in `object`",
    fixed = TRUE
  )
})

test_that("toxval_predict on a bayesmanecfit errors when bayesnec is not installed", {
  local_mocked_bindings(bayesnec_available = function() FALSE)

  expect_error(
    toxval_predict(bayesnec_manec_example),
    "`bayesnec` must be installed to compute on a 'bayesmanecfit'.",
    fixed = TRUE
  )
})

test_that("ecx() on a bayesmanecfit returns a toxval tibble", {
  result <- ecx(bayesnec_manec_example, resolution = 50)

  expect_s3_class(result, "toxval")
  expect_identical(nrow(result), 2L)
  expect_identical(pillar::tbl_sum(result)[["Model"]], "bayesmanecfit")
})

test_that("nsec() on a bayesmanecfit returns a toxval tibble", {
  result <- nsec(bayesnec_manec_example, resolution = 50)
  component <- nsec(
    bayesnec_manec_example,
    resolution = 50,
    anchor = "component"
  )
  model <- nsec(bayesnec_manec_example, resolution = 50, anchor = "model")

  expect_s3_class(result, "toxval")
  expect_identical(result$direction, c("decreasing", "increasing"))
  expect_identical(result$anchor, c("component", "component"))
  expect_identical(result$estimate, component$estimate)
  expect_false(isTRUE(all.equal(result$reference, model$reference)))
  expect_identical(pillar::tbl_sum(result)[["Model"]], "bayesmanecfit")
})

test_that("toxval_predict on a bayesmanecfit records the control of every draw of each model", {
  fit <- bayesnec_manec_example
  pred <- toxval_predict(fit, resolution = 50)
  model_set <- names(fit$mod_fits)
  weights <- stats::setNames(fit$mod_stats[model_set, "wi"], model_set)
  index <- toxval:::bnec_draw_index(fit, model_set, weights, 100L)
  model_control <- pred$meta$model_control[[1]]
  newdata <- bayesnec::bnec_newdata(fit, resolution = 50)

  expect_named(model_control, model_set)
  for (m in model_set) {
    full <- brms::posterior_epred(
      fit$mod_fits[[m]]$fit,
      newdata = newdata,
      re_formula = NA
    )
    expect_identical(model_control[[m]], unname(full[, 1]), info = m)
    expect_identical(
      model_control[[m]][index$rows[[m]]],
      unname(pred$curves[[1]][pred$meta$draw_model == m, 1]),
      info = m
    )
  }
})

test_that("nsec() on a bayesmanecfit takes each model's reference under the component anchor", {
  pred <- toxval_predict(bayesnec_manec_example, resolution = 50)
  control <- pred$curves[[1]][, 1]
  draw_model <- pred$meta$draw_model
  model_control <- pred$meta$model_control[[1]]

  component <- toxval:::compute_nsec(pred, anchor = "component")
  for (m in unique(draw_model)) {
    # over every draw of the model's fit, not only its realisations
    expect_equal(
      unique(component$reference[[1]][draw_model == m]),
      stats::quantile(model_control[[m]], 0.01, names = FALSE),
      info = m
    )
  }
  model <- toxval:::compute_nsec(pred, anchor = "model")
  expect_equal(
    model$reference[[1]],
    stats::quantile(control, 0.01, names = FALSE)
  )

  result <- nsec(bayesnec_manec_example, resolution = 50, anchor = "component")
  expect_s3_class(result, "toxval")
  expect_identical(result$anchor, c("component", "component"))
})

# the asymptotes ----------------------------------------------------------------

test_that("toxval_predict on a bayesnecfit takes the lower asymptote from bot", {
  for (nm in c("bayesnec_nec4param", "bayesnec_logx")) {
    fit <- get(nm)
    pred <- toxval_predict(fit, resolution = 50)
    expect_identical(
      pred$asymptote[[1]]$decreasing,
      unname(as.matrix(fit$fit, variable = "b_bot_Intercept")[, 1]),
      info = nm
    )
  }
})

test_that("toxval_predict on a bayesnecfit without bot takes a lower asymptote of 0", {
  # nechorme tends to zero, and a beta response is a proportion
  pred <- toxval_predict(bnec_model_1, resolution = 50)
  n <- brms::ndraws(bnec_model_1$fit)

  expect_identical(pred$asymptote[[1]]$decreasing, rep(0, n))
  expect_identical(pred$asymptote[[1]]$increasing, rep(1, n))
})

test_that("toxval_predict on a gaussian bayesnecfit has no upper asymptote", {
  pred <- toxval_predict(bayesnec_nec4param, resolution = 50)

  expect_true(all(is.na(pred$asymptote[[1]]$increasing)))
})

test_that("a bayesnecfit without bot on an unbounded family has no asymptote", {
  fit <- bnec_model_1
  fit$fit$family$family <- "gaussian"

  expect_true(all(is.na(unlist(toxval:::bnec_asymptote(fit$fit)))))
  expect_error(
    suppressWarnings(ecx(fit, resolution = 50, type = "relative")),
    "must not be 'relative' when `object` supplies no asymptote"
  )
})

test_that("a logit link puts the bayesnec asymptote on the response scale", {
  with_bot <- bayesnec_logit_ecx4param
  without_bot <- bayesnec_logit_ecxlin
  bot <- unname(as.matrix(with_bot$fit, variable = "b_bot_Intercept")[, 1])
  n <- brms::ndraws(without_bot$fit)

  expect_identical(
    toxval_predict(with_bot, resolution = 50)$asymptote[[1]]$decreasing,
    stats::plogis(bot)
  )
  no_linkinv <- with_bot$fit
  no_linkinv$family$linkinv <- NULL
  expect_equal(
    toxval:::bnec_asymptote(no_linkinv)$decreasing,
    stats::plogis(bot),
    tolerance = 1e-15
  )
  pred <- toxval_predict(without_bot, resolution = 50)
  expect_identical(pred$asymptote[[1]]$decreasing, rep(0, n))
  expect_identical(pred$asymptote[[1]]$increasing, rep(1, n))
})

test_that("binary additive ogl offsets remain recognised under subtraction", {
  fit <- bayesnec_ogl_manec$mod_fits$ecxlin$fit
  expect_identical(toxval:::bnec_ogl_kind(fit), "none")

  fit$formula$formula[[3]] <- quote(ogl + top - exp(slope) * x + 0)
  expect_identical(toxval:::bnec_ogl_kind(fit), "none")

  fit$formula$formula[[3]] <- quote(
    ogl + top - exp(slope) * (x - nec) * step(x - nec)
  )
  expect_identical(toxval:::bnec_ogl_kind(fit), "none")

  fit$formula$formula[[3]] <- quote(
    ogl + (top + exp(slope) * x) - exp(beta) * (x - nec) * step(x - nec)
  )
  expect_identical(toxval:::bnec_ogl_kind(fit), "none")

  fit$formula$formula[[3]] <- quote(-ogl)
  expect_true(is.na(toxval:::bnec_ogl_kind(fit)))

  fit$formula$formula[[3]] <- quote(top + ogl - exp(slope) * x)
  expect_true(is.na(toxval:::bnec_ogl_kind(fit)))
})

test_that("the additive ecxlin asymptote equals its far expected response", {
  fit <- bayesnec_ogl_manec$mod_fits$ecxlin
  far_data <- fit$fit$data[1, , drop = FALSE]
  far_data$x <- 1e4
  far <- unname(brms::posterior_epred(
    fit$fit,
    newdata = far_data,
    re_formula = NA
  )[, 1])
  asymptote <- toxval:::bnec_asymptote(fit$fit)$decreasing

  expect_identical(asymptote, rep(0, brms::ndraws(fit$fit)))
  expect_equal(asymptote, far, tolerance = 1e-12)
})

test_that("a Gaussian additive linear curve has no lower asymptote", {
  fit <- bayesnec_ogl_manec$mod_fits$ecxlin$fit
  fit$family <- brms::brmsfamily("gaussian", link = "identity")

  expect_true(all(is.na(toxval:::bnec_asymptote(fit)$decreasing)))
})

test_that("relative ECx retains the additive ecxlin draws and agrees with bayesnec", {
  fit <- bayesnec_ogl_manec
  pred <- toxval_predict(fit, resolution = 200)
  ecxlin_draws <- which(pred$meta$draw_model == "ecxlin")
  expect_length(ecxlin_draws, 29L)
  for (percentage in c(10, 50)) {
    warnings <- character()
    toxval_draws <- withCallingHandlers(
      ecx(
        fit,
        type = "relative",
        proportion = percentage / 100,
        resolution = 200,
        draws = TRUE
      ),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )$draws[[1]]$value.draw
    expect_false(any(grepl("asymptote is undefined", warnings)))
    bayesnec_draws <- as.numeric(suppressWarnings(suppressMessages(
      bayesnec::ecx(
        fit,
        type = "relative",
        ecx_val = percentage,
        resolution = 200,
        posterior = TRUE
      )
    )))

    expect_identical(sum(is.finite(toxval_draws)), 50L)
    expect_true(all(is.finite(toxval_draws[ecxlin_draws])))
    expect_identical(is.finite(toxval_draws), is.finite(bayesnec_draws))
    expect_equal(toxval_draws, bayesnec_draws, tolerance = 1e-5)
  }
})

test_that("relative ECx on a logit link agrees with bayesnec per draw", {
  for (name in c("bayesnec_logit_ecx4param", "bayesnec_logit_ecxlin")) {
    fit <- get(name)
    resolution <- 200
    pred <- toxval_predict(fit, resolution = resolution)
    toxval_draws <- suppressWarnings(ecx(
      fit,
      type = "relative",
      proportion = 0.1,
      resolution = resolution,
      draws = TRUE
    ))
    toxval_draws <- toxval_draws$draws[[1]]$value.draw
    bayesnec_draws <- as.numeric(suppressWarnings(suppressMessages(
      bayesnec::ecx(
        fit,
        type = "relative",
        ecx_val = 10,
        resolution = resolution,
        posterior = TRUE
      )
    )))
    expect_identical(is.na(toxval_draws), is.na(bayesnec_draws), info = name)
    crossed <- is.finite(toxval_draws) & is.finite(bayesnec_draws)
    expect_true(any(crossed), info = name)
    tolerance <- .Machine$double.eps^0.25 * max(diff(pred$x_vec))
    difference <- max(abs(toxval_draws[crossed] - bayesnec_draws[crossed]))
    expect_true(difference <= tolerance, info = name)
  }
})

test_that("an ogl population intercept changes the asymptote with the curve", {
  for (link in c("logit", "identity")) {
    fit <- get(paste0("bayesnec_ogl_", link))
    pred <- toxval_predict(fit, resolution = 200)
    bot <- unname(as.matrix(fit$fit, variable = "b_bot_Intercept")[, 1])
    offset <- unname(as.matrix(fit$fit, variable = "b_ogl_Intercept")[, 1])
    expected <- if (link == "logit") {
      stats::plogis(bot + offset)
    } else {
      bot * exp(offset) / (1 - bot + bot * exp(offset))
    }
    expect_equal(
      toxval:::bnec_asymptote(fit$fit)$decreasing,
      expected,
      info = link
    )

    spec <- toxval:::observed_level_spec(fit$fit, fit$fit$data, "x")
    for (i in seq_len(nrow(spec$combinations))) {
      far_data <- toxval:::bnec_grid(fit, 1e4)
      far_data$g <- spec$combinations$g[i]
      curve_limit <- unname(brms::posterior_epred(
        fit$fit,
        newdata = far_data,
        re_formula = spec$re_formula
      )[, 1])
      expect_equal(
        pred$asymptote[[i]]$decreasing,
        curve_limit,
        tolerance = 1e-12,
        info = paste(link, i)
      )
    }
    actual <- suppressWarnings(ecx(
      fit,
      type = "relative",
      resolution = 200,
      draws = TRUE,
      pool = "none"
    ))
    from_prediction <- suppressWarnings(ecx(
      pred,
      type = "relative",
      draws = TRUE,
      pool = "none"
    ))
    expect_equal(actual$draws, from_prediction$draws, info = link)
  }
})

test_that("an unrecognised ogl formula supplies no relative asymptote", {
  fit <- bayesnec_ogl_logit
  altered <- fit$fit
  altered$formula$formula[[3]] <- quote(top + ogl)
  asymptote <- toxval:::bnec_asymptote(altered)
  expect_true(all(is.na(unlist(asymptote))))

  pred <- toxval_predict(fit, resolution = 50)
  pred$asymptote <- rep(list(asymptote), length(pred$asymptote))
  expect_error(
    suppressWarnings(ecx(pred, type = "relative")),
    "must not be 'relative' when `object` supplies no asymptote"
  )
})

test_that("the multiplicative ogl form changes a bot asymptote", {
  altered <- bayesnec_ogl_identity$fit
  altered$formula$formula[[3]] <- quote(bnecmu * exp(ogl))
  bot <- unname(as.matrix(altered, variable = "b_bot_Intercept")[, 1])
  offset <- unname(as.matrix(altered, variable = "b_ogl_Intercept")[, 1])
  expect_equal(
    toxval:::bnec_asymptote(altered)$decreasing,
    bot * exp(offset)
  )
})

test_that("zero-inflated count asymptotes equal their expected-curve limits", {
  for (family in c("zero_inflated_poisson", "zero_inflated_negbinomial")) {
    fit <- get(paste("bayesnec", family, "ecx4param", sep = "_"))
    pred <- toxval_predict(fit, resolution = 200)
    bot <- unname(as.matrix(fit$fit, variable = "b_bot_Intercept")[, 1])
    zi <- unname(as.matrix(fit$fit, variable = "zi")[, 1])
    limit <- (1 - zi) * exp(bot)
    far_data <- toxval:::bnec_grid(fit, 1e4)
    far <- unname(brms::posterior_epred(
      fit$fit,
      newdata = far_data,
      re_formula = NA
    )[, 1])

    expect_equal(pred$asymptote[[1]]$decreasing, limit, info = family)
    expect_equal(
      pred$asymptote[[1]]$decreasing,
      far,
      tolerance = 1e-12,
      info = family
    )
    expect_true(all(is.na(pred$asymptote[[1]]$increasing)), info = family)
  }
})

test_that("zero-inflated count limits use the fitted mean link", {
  fit <- bayesnec_zero_inflated_poisson_ecx4param$fit
  bot <- unname(as.matrix(fit, variable = "b_bot_Intercept")[, 1])
  zi <- unname(as.matrix(fit, variable = "zi")[, 1])

  for (link in c("identity", "logit")) {
    altered <- fit
    altered$family$link <- link
    altered$family$linkinv <- stats::make.link(link)$linkinv
    expect_equal(
      toxval:::bnec_asymptote(altered)$decreasing,
      (1 - zi) * altered$family$linkinv(bot),
      info = link
    )
  }
})

test_that("a zero-inflated count equation without bot has a zero limit", {
  fit <- bayesnec_zero_inflated_poisson_ecxlin
  pred <- toxval_predict(fit, resolution = 200)
  far_data <- toxval:::bnec_grid(fit, 1e4)
  far <- unname(brms::posterior_epred(
    fit$fit,
    newdata = far_data,
    re_formula = NA
  )[, 1])

  expect_identical(
    pred$asymptote[[1]]$decreasing,
    rep(0, brms::ndraws(fit$fit))
  )
  expect_equal(pred$asymptote[[1]]$decreasing, far, tolerance = 1e-12)
})

test_that("relative EC10 uses the zero-inflated expected-curve limit per draw", {
  fit <- bayesnec_zero_inflated_poisson_ecx4param
  pred <- toxval_predict(fit, resolution = 200)
  curve <- pred$curves[[1]]
  x <- pred$x_vec
  limit <- pred$asymptote[[1]]$decreasing
  target <- curve[, 1] - 0.1 * (curve[, 1] - limit)
  hand <- vapply(
    seq_len(nrow(curve)),
    function(i) {
      j <- which(
        curve[i, -ncol(curve)] >= target[i] &
          curve[i, -1] < target[i]
      )[1]
      if (is.na(j)) {
        return(NA_real_)
      }
      x[j] +
        (target[i] - curve[i, j]) *
          (x[j + 1] - x[j]) /
          (curve[i, j + 1] - curve[i, j])
    },
    numeric(1)
  )
  current <- suppressWarnings(ecx(
    fit,
    type = "relative",
    proportion = 0.1,
    resolution = 200,
    draws = TRUE
  ))$draws[[1]]$value.draw

  expect_equal(current, hand, tolerance = 1e-12)
})

test_that("toxval_predict on a bayesmanecfit takes each realisation's asymptote from its model", {
  fit <- bayesnec_manec_example
  pred <- toxval_predict(fit, resolution = 50)
  model_set <- names(fit$mod_fits)
  weights <- stats::setNames(fit$mod_stats[model_set, "wi"], model_set)
  # the index is the one the curve comparison with bayesnec checks
  index <- toxval:::bnec_draw_index(fit, model_set, weights, 100L)
  expected <- unlist(lapply(model_set, function(m) {
    bot <- as.matrix(fit$mod_fits[[m]]$fit, variable = "b_bot_Intercept")
    unname(bot[index$rows[[m]], 1])
  }))

  expect_identical(pred$asymptote[[1]]$decreasing, expected)
})

test_that("ecx() and nsec() compute a relative estimate on a bayesmanecfit", {
  # both models have bot, so neither is excluded
  for (f in list(ecx, nsec)) {
    warnings <- character()
    result <- withCallingHandlers(
      f(bayesnec_manec_example, resolution = 50, type = "relative"),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_s3_class(result, "toxval")
    expect_identical(result$type, c("relative", "relative"))
    expect_true(is.finite(result$estimate[result$direction == "decreasing"]))
    expect_false(any(grepl("asymptote is undefined", warnings)))
  }
})
