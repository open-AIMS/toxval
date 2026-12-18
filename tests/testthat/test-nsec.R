# parameters --------------------------------------------------------------
test_that("nsec direction keeps default rows and their draws across fit classes", {
  skip_if_not_installed("bayesnec")
  drc_fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  glm_fit <- stats::glm(
    rootl ~ conc,
    data = drc::ryegrass,
    family = gaussian()
  )
  cases <- list(
    list(object = brms_model_1, x_var = "x"),
    list(object = drc_fit, n_boot = 4, seed = 42),
    list(object = list(LL = drc_fit), n_boot = 4, seed = 42),
    list(object = glm_fit, x_var = "conc", n_boot = 4, seed = 42),
    list(object = bnec_model_1),
    list(object = bayesnec_manec_example),
    list(object = bayesnec_group_unequal, pool = "mean_curve"),
    list(object = bayesnec_hurdle_log),
    list(object = brms_observed_plate, x_var = "x", group_var = "treatment"),
    list(object = bayesnec_group_plates, pool = "mixture")
  )
  for (i in seq_along(cases)) {
    args <- c(cases[[i]], list(resolution = 12, draws = TRUE))
    full <- suppressWarnings(do.call(nsec, args))
    one <- c("decreasing", "increasing")[(i - 1L) %% 2L + 1L]
    selected <- suppressWarnings(do.call(
      nsec,
      c(args, list(direction = one))
    ))
    expect_identical(selected, full[full$direction == one, , drop = FALSE])
  }
})

test_that("nsec returns the same default rows for either pair order", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  full <- nsec(pred, draws = TRUE)
  expect_identical(
    nsec(pred, direction = c("decreasing", "increasing"), draws = TRUE),
    full
  )
  expect_identical(
    nsec(pred, direction = c("increasing", "decreasing"), draws = TRUE),
    full
  )
  for (one in c("decreasing", "increasing")) {
    expect_identical(
      nsec(pred, direction = one, draws = TRUE),
      full[full$direction == one, , drop = FALSE]
    )
  }
})

test_that("nsec direction rejects invalid selections", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  for (value in list(
    "sideways",
    c("decreasing", "decreasing"),
    NA_character_,
    character()
  )) {
    expect_error(
      nsec(pred, direction = value),
      "`direction`.*'decreasing'.*'increasing'"
    )
  }
})

test_that("nsec direction omits censoring warnings for a left-out row", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_nsec_curves(x_vec)), x_vec)
  expect_warning(nsec(pred, direction = "decreasing"), "`censored` column")
  expect_no_warning(nsec(pred, direction = "increasing"))
})

test_that("nsec direction omits asymptote warnings for a left-out row", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- TRUE
  pred <- compute_pred(
    list(rbind(c(10, 9, 8), c(11, 10, 9))),
    0:2,
    asymptote = list(list(
      decreasing = c(0, NA_real_),
      increasing = c(20, 20)
    ))
  )
  pred$meta$draw_model <- c("a", "b")
  warnings_for <- function(direction) {
    warnings <- character()
    withCallingHandlers(
      nsec(pred, type = "relative", direction = direction),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    warnings
  }
  expect_false(any(grepl("asymptote", warnings_for("increasing"))))
  expect_true(any(grepl("decreasing asymptote", warnings_for("decreasing"))))
})

# The argument checks in the nsec() generic run before dispatch, so the error
# tests in this section do not depend on the class of the fit.
test_that("prob_vals warnings behave as expected", {
  expect_error(
    nsec(brms_model_1, x_var = "x", prob_vals = 0.9, resolution = 10),
    regexp = "`prob_vals` must be length 3 not 1"
  )

  expect_error(
    nsec(
      brms_model_1,
      x_var = "x",
      prob_vals = c(0.6, 0.9, 0.1),
      resolution = 10
    ),
    regexp = "`prob_vals` must be the central, lower and upper quantiles, in that order, not 0.6, 0.9 and 0.1"
  )

  expect_error(
    nsec(
      brms_model_1,
      x_var = "x",
      prob_vals = c(0.4, 0.1, 0.6, 0.7, 0.05)
    ),
    regexp = "`prob_vals` must be length 3 not 5"
  )
})

test_that("hormesis_def is deprecated and ignored", {
  lifecycle::expect_deprecated(
    nsec(brms_model_3, x_var = "x", hormesis_def = "other")
  )
})

test_that("xform errors if function not passed ", {
  expect_error(
    nsec(brms_model_1, x_var = "x", xform = 1),
    regexp = "`xform` must be a function"
  )
})

test_that("x_range can be passed various values", {
  skip_if_not_installed("drc")
  expect_error(
    nsec(nsec_drc_1, x_range = c(100), x_var = "x"),
    regexp = "`x_range` must be length 2 not 1"
  )

  output_1 <- nsec(
    nsec_drc_1,
    x_control = 0.5,
    x_range = c(0.5, 100),
    x_var = "x",
    seed = 1
  )
  expect_equal(output_1$estimate, c(1.158826, NA_real_), tolerance = 0.001)

  output_2 <- nsec(
    brms_model_3,
    x_control = 0.5,
    x_range = c(0.5, 100),
    x_var = "x"
  )
  expect_equal(output_2$estimate, c(1.3688852, 0.6452353), tolerance = 0.001)
})

test_that("nsec type = range changes ecnsec but not the NSEC", {
  absolute <- nsec(brms_model_3, x_var = "x")
  range <- nsec(brms_model_3, x_var = "x", type = "range")

  expect_equal(range$type, c("range", "range"))
  expect_equal(range$estimate, absolute$estimate)
  expect_equal(range$reference, absolute$reference)
  expect_equal(range$ecnsec[[1]], 0.037344, tolerance = 0.001)
  expect_equal(range$ecnsec.low[[1]], 0.006111, tolerance = 0.001)
  expect_equal(range$ecnsec.high[[1]], 0.062751, tolerance = 0.001)

  ecnsec_cols <- c("ecnsec", "ecnsec.low", "ecnsec.high")
  expect_false(isTRUE(all.equal(range[ecnsec_cols], absolute[ecnsec_cols])))
})

# different model types ---------------------------------------------------

test_that("additional examples brms 1", {
  output <- nsec(brms_model_3, x_var = "x", resolution = 1000)

  expect_type(output$estimate, "double")
  expect_equal(output$estimate[[1]], 0.2576897, tolerance = 0.001)
  expect_equal(output$conf.low[[1]], 0.1164777, tolerance = 0.001)
  expect_equal(output$conf.high[[1]], 1.2818, tolerance = 0.001)
  expect_equal(output$metric, c("nsec", "nsec"))
  expect_equal(output$sig_val, c(0.01, 0.01))
  expect_equal(output$direction, c("decreasing", "increasing"))
  expect_equal(output$ecnsec[[1]], 0.03685049, tolerance = 0.001)
  expect_equal(output$ecnsec.low[[1]], 0.006062251, tolerance = 0.001)
  expect_equal(output$ecnsec.high[[1]], 0.06172548, tolerance = 0.001)

  expect_equal(
    pillar::tbl_sum(output)[["Settings"]],
    "resolution 1000 | 1000 posterior draws"
  )
})


test_that("additional examples brms 2", {
  lifecycle::expect_deprecated(
    output <- nsec(
      brms_model_4,
      x_var = "x",
      by_group = TRUE,
      group_var = "herbicide"
    )
  )
  expect_snapshot({
    print(output, width = Inf)
  })
})

test_that("nsec works for drc using continuous data", {
  skip_if_not_installed("drc")
  model_LL4 <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::LL.4())
  output <- nsec(model_LL4, x_var = "x", seed = 1)

  expect_snapshot({
    print(output, width = Inf)
  })

  expect_equal(
    round(
      c(output$estimate[[1]], output$conf.low[[1]], output$conf.high[[1]]),
      1
    ),
    c(1.2, 1.0, 1.3)
  )
})

test_that("grouped S.alba nsec returns censoring shares", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  warnings <- character()
  result <- withCallingHandlers(
    nsec(
      fit,
      group_var = "Herbicide",
      x_range = c(0, 20),
      seed = 42,
      draws = TRUE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # All increasing draws are Inf because none crosses; those rows have no
  # reported quantiles, so their share of 1 does not raise a warning.
  expect_equal(result$censored, c(0.160, 1, 0.756, 1))
  expect_equal(result$excluded, rep(0, 4))
  expect_equal(
    result$censored,
    vapply(result$draws, function(d) mean(is.infinite(d$value.draw)), 0.0)
  )
  expect_length(warnings, 1)
  expect_length(strsplit(warnings, "\n", fixed = TRUE)[[1]], 1)
  expect_match(
    warnings,
    "2 rows have a reported interval limit at the evaluated range boundary"
  )
})

test_that("nsec for drc works for curveid and binomial data", {
  skip_if_not_installed("drc")
  daphnids_m2 <- drc::drm(
    (total - no) / total ~ dose,
    weights = total,
    curveid = time,
    data = drc::daphnids,
    fct = drc::LL.2(),
    type = "binomial"
  )
  lifecycle::expect_deprecated(
    output <- nsec(daphnids_m2, x_var = "dose", curveid = "time", seed = 1)
  )

  expect_snapshot({
    print(output, width = Inf)
  })
})

test_that("nsec for drc NEC.3 has a median above fitted e and stable endpoints", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.3())
  result <- nsec(fit, resolution = 500, n_boot = 1000, seed = 42)
  decreasing <- result[result$direction == "decreasing", ]
  grid_step <- diff(range(bayesnec_nec_data$x)) / (500 - 1)
  old <- c(1.531440, 1.502684, 1.559162)
  current <- unlist(
    decreasing[c("estimate", "conf.low", "conf.high")],
    use.names = FALSE
  )

  expect_true(is.finite(decreasing$estimate))
  expect_gte(decreasing$estimate, stats::coef(fit)[["e:(Intercept)"]])
  expect_lt(max(abs(current - old)), grid_step)
  expect_equal(current, c(1.531440, 1.502897, 1.559384), tolerance = 1e-3)
})

test_that("nsec for drc NEC.2 with tied controls is near fitted e", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.2())
  result <- nsec(fit, resolution = 500, n_boot = 1000, seed = 42)
  decreasing <- result[result$direction == "decreasing", ]
  grid_step <- diff(range(bayesnec_nec_data$x)) / (500 - 1)

  expect_equal(decreasing$reference, decreasing$control)
  expect_true(is.finite(decreasing$estimate))
  expect_lte(
    abs(decreasing$estimate - stats::coef(fit)[["e:(Intercept)"]]),
    grid_step
  )
})

test_that("nsec for drc NEC.3 agrees through the toxval_pred route", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.3())
  direct <- nsec(fit, resolution = 500, n_boot = 1000, seed = 42)
  pred <- toxval_predict(fit, resolution = 500, n_boot = 1000, seed = 42)
  from_pred <- nsec(pred)

  expect_equal(
    direct$estimate[direct$direction == "decreasing"],
    from_pred$estimate[from_pred$direction == "decreasing"]
  )
})

test_that("nsec for drc accepts an NEC.4 model", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.4())

  expect_no_error(
    result <- nsec(fit, resolution = 500, n_boot = 1000, seed = 42)
  )
  expect_true(is.finite(result$estimate[result$direction == "decreasing"]))
})

test_that("nsec for drc throws an error for an increasing function", {
  skip_if_not_installed("drc")
  daphnids_m1 <- drc::drm(
    no / total ~ dose,
    weights = total,
    curveid = time,
    data = drc::daphnids,
    fct = drc::LL.2(),
    type = "binomial"
  )

  output <- nsec(daphnids_m1, group_var = "time", seed = 1)

  expect_equal(output$estimate[c(1, 3)], c(NA_real_, NA_real_))
  expect_equal(
    output$estimate[c(2, 4)],
    c(523.0816, 270.7910),
    tolerance = 0.001
  )

  expect_snapshot({
    print(output, width = Inf)
  })
})

test_that("nsec drc additional example 1", {
  skip_if_not_installed("drc")
  data <- bayesnec_herbicide[bayesnec_herbicide$herbicide == "ametryn", ]
  data$concentration <- sqrt(data$concentration)
  output_drc <- drc::drm(
    fvfm ~ concentration,
    data = data,
    fct = drc::LL.3(names = c("Slope", "Upper Limit", "Midpoint"))
  )
  output <- nsec(output_drc, x_var = "concentration", seed = 1)

  expect_equal(
    c(output$estimate[[1]], output$conf.low[[1]], output$conf.high[[1]]),
    c(0.38956, 0.33727, 0.42759),
    tolerance = 0.01
  )

  expect_snapshot({
    print(output, width = Inf)
  })
})

test_that("nsec drc additional example 2", {
  skip_if_not_installed("drc")
  data <- bayesnec_herbicide[bayesnec_herbicide$herbicide == "ametryn", ]
  data$concentration <- sqrt(data$concentration)
  output_drc <- drc::drm(
    fvfm ~ concentration,
    data = data,
    fct = drc::LN.4(
      names = c("Slope", "Lower Limit", "Upper Limit", "Midpoint")
    )
  )
  output <- nsec(output_drc, x_var = "concentration", seed = 1)

  expect_equal(
    c(output$estimate[[1]], output$conf.low[[1]], output$conf.high[[1]]),
    c(0.4018911, 0.3380835, 0.4405638),
    tolerance = 0.01
  )

  # the bootstrap quantiles differ between platforms in the third significant
  # figure (conf.high 0.440 on ubuntu-24.04, 0.441 on macOS), so the values are
  # snapshot and compared with a tolerance rather than printed
  expect_snapshot_value(output, style = "json2", tolerance = 0.01)
})

test_that("nsec accepts a toxval_pred", {
  output <- toxval_predict(brms_model_3, x_var = "x")

  expect_snapshot(print(nsec(output), width = Inf))
})

test_that("nsec gives NA when no realisation has a finite control", {
  x_vec <- 0:10
  y <- 10 - x_vec
  y[1] <- NaN
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  expect_warning(
    output <- nsec(pred),
    "2 rows have excluded realisations \\(100% per row\\) because their controls were non-finite"
  )
  expect_equal(output$reference, c(NA_real_, NA_real_))
  expect_equal(output$estimate, c(NA_real_, NA_real_))
})

test_that("a toxval_pred with no family has no upper bound on the response", {
  x_vec <- 0:10
  # This can't occur through the methods created inside the package but if
  # externals build a toxval_pred this helps to check that behaviour
  pred <- compute_pred(
    list(rbind(10 + x_vec, 10 + x_vec)),
    x_vec,
    family = NULL
  )

  output <- ecx(pred)

  # relative deviation: a 10 per cent increase from a control of 10 is 11
  expect_equal(output$reference[[2]], 11)
  expect_equal(output$estimate[[2]], 1)
})

# brms --------------------------------------------------------------------

test_that("brms model errors without x_var", {
  expect_error(
    nsec(brms_model_1),
    regexp = "`x_var` must be supplied for a `brmsfit`"
  )
})

test_that("brms model errors if x_var isn't in the dataset", {
  expect_error(
    nsec(brms_model_1, x_var = "z"),
    regexp = "`x_var` must name a column of the data in `object`, not 'z'"
  )
})


test_that("brms model errors if by_group is true but no group_var is supplied", {
  expect_error(
    suppressWarnings(nsec(brms_model_2, x_var = "x", by_group = TRUE)),
    regexp = "`group_var` must be supplied when `by_group` is TRUE"
  )
})

test_that("brms model errors if there are additional groups but aren't specified", {
  expect_error(
    nsec(brms_model_2, x_var = "x"),
    regexp = "`object` needs a value of 'z' to predict; name it as `x_var`, or as `group_var` to get one curve per level"
  )
})

test_that("brms model errors if group_var is not in the dataset", {
  expect_error(
    nsec(brms_model_2, x_var = "x", group_var = "a"),
    regexp = "group_var` must name a column of the data in `object`, not 'a'"
  )
})

test_that("brms model errors if group_var is not in the dataset when non-character types passed", {
  expect_error(
    nsec(brms_model_2, x_var = "x", group_var = 1),
    regexp = "`group_var` must be a string \\(non-missing character scalar\\) or NULL"
  )
  expect_error(
    nsec(brms_model_2, x_var = "x", group_var = TRUE),
    regexp = "`group_var` must be a string \\(non-missing character scalar\\) or NULL"
  )
})

test_that("brms model errors if by_group is FALSE and a group_var is supplied", {
  expect_error(
    suppressWarnings(
      nsec(brms_model_2, x_var = "x", group_var = "z", by_group = FALSE)
    ),
    regexp = "`by_group = FALSE` with a `group_var` is no longer supported"
  )
})

test_that("brms model runs when multiple variables in data and group_var specified", {
  output <- suppressWarnings(nsec(
    brms_model_2,
    x_var = "x",
    group_var = "z",
    x_control = "shared",
    by_group = TRUE
  ))

  expect_equal(
    output$estimate,
    c(NA_real_, 1.05, 1.05, 1.05),
    tolerance = 0.001
  )
  # In group 2, 9 decreasing and 8 increasing realisations start past the
  # reference, change away from the effect and pass to the other side without
  # returning, so they are censored (#74).
  expect_equal(
    output$conf.low,
    c(NA_real_, 1.05, 1.0008581, 0.9415798),
    tolerance = 0.001
  )
  expect_equal(
    output$conf.high,
    c(NA_real_, 1.05, 1.05, 1.05),
    tolerance = 0.001
  )
  expect_equal(
    output$direction,
    rep(c("decreasing", "increasing"), 2)
  )
  expect_equal(
    output$group,
    factor(c("1", "1", "2", "2"))
  )
})

test_that("brms model throws deprecated message for horme and argument is ignored", {
  lifecycle::expect_deprecated(nsec(brms_model_3, x_var = "x", horme = TRUE))
})

test_that("a hormetic fit gives a decreasing and an increasing NSEC", {
  output <- nsec(brms_model_5, x_var = "x")

  expect_equal(output$direction, c("decreasing", "increasing"))
  expect_equal(output$estimate[[1]], 2.2916, tolerance = 0.001)
  expect_equal(output$estimate[[2]], 0.1635, tolerance = 0.001)
})

# The expected values use observed order statistics when draws are censored.
test_that("nsec censors the brms_model_1 realisations that show no effect (#74)", {
  pred <- toxval_predict(brms_model_1, x_var = "x")
  output <- suppressWarnings(nsec(pred, draws = TRUE))

  # 10 realisations start at or below the decreasing reference without
  # crossing it; 7 rise, away from the effect, and pass above it without
  # returning, so they are censored.
  past <- pred$curves[[1]][, 1] <= output$reference[[1]]
  expect_equal(sum(past), 10)
  expect_equal(sum(is.infinite(output$draws[[1]]$value.draw[past])), 7)
  expect_equal(
    unlist(output[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 1.05, conf.low = 0.9911504, conf.high = 1.05),
    tolerance = 1e-6
  )
})

test_that("nsec censors observed-level realisations that show no effect", {
  pred <- toxval_predict(brms_model_6, x_var = "x")
  output <- suppressWarnings(nsec(pred, draws = TRUE, pool = "none"))

  # Six of the ten draws of the first level that start past the reference
  # show no effect again in the tested range.
  past <- pred$curves[[1]][, 1] <= output$reference[[1]]
  expect_equal(sum(past), 10)
  expect_equal(sum(is.infinite(output$draws[[1]]$value.draw[past])), 6)
  expect_equal(
    unlist(output[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 1.05, conf.low = 1.0123602, conf.high = 1.05),
    tolerance = 1e-6
  )
})

test_that("nsec posterior is defunct, draws replaced it", {
  lifecycle::expect_defunct(
    nsec(brms_model_2, x_var = "x", posterior = TRUE, group_var = "z")
  )
})

test_that("brms model when posterior is true and group_var is na", {
  output <- suppressWarnings(nsec(
    brms_model_3,
    x_var = "x",
    by_group = FALSE,
    draws = TRUE,
    group_var = NA
  ))

  expect_equal(nrow(output$draws[[1]]), 1000)
  expect_equal(output$sig_val, c(0.01, 0.01))
  expect_equal(output$metric, c("nsec", "nsec"))
  expect_named(output$draws[[1]], c(".draw", "value.draw", "ecnsec.draw"))
  expect_false("group" %in% names(output))
})

# drc ---------------------------------------------------------------------

test_that("drc model can read x_var from the fit", {
  skip_if_not_installed("drc")
  expect_no_error(nsec(nsec_drc_1))
})

test_that("drc model errors if wrong x_var is supplied", {
  skip_if_not_installed("drc")
  expect_error(
    nsec(nsec_drc_1, x_var = "a"),
    regexp = "`x_var` must be 'x', the dose variable of `object`, not 'a'"
  )
})

test_that("drc model errors if more than 1 sig_val is passed", {
  skip_if_not_installed("drc")
  expect_error(
    nsec(nsec_drc_1, x_var = "x", sig_val = c(0.1, 0.2)),
    regexp = "`sig_val` must be a number \\(non-missing numeric scalar\\)"
  )
})

test_that("drc model gives the expected NSEC and ecnsec values", {
  skip_if_not_installed("drc")
  output <- nsec(nsec_drc_1, x_var = "x", seed = 1)
  output <- output[1, ]

  expect_equal(
    c(output$estimate, output$conf.low, output$conf.high),
    c(1.183818, 0.995025, 1.284760),
    tolerance = 0.0001
  )
  expect_equal(output$control, 0.897248, tolerance = 0.0001)
  expect_equal(output$reference, 0.8821086, tolerance = 0.0001)
  expect_equal(output$ecnsec, 0.0168731, tolerance = 0.0001)
  expect_equal(output$ecnsec.low, 0.003576807, tolerance = 0.0001)
  expect_equal(output$ecnsec.high, 0.03038984, tolerance = 0.0001)
  expect_equal(output$sig_val, 0.01, tolerance = 0.0001)
})

test_that("drc curveid is translated to group_var", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    (total - no) / total ~ dose,
    weights = total,
    curveid = time,
    data = drc::daphnids,
    fct = drc::LL.2(),
    type = "binomial"
  )

  lifecycle::expect_deprecated(
    output <- nsec(fit, curveid = "time", seed = 1)
  )
  expect_identical(output, nsec(fit, group_var = "time", seed = 1))
})

test_that("drc curveid must name the curveid column of the fit", {
  skip_if_not_installed("drc")
  expect_error(
    suppressWarnings(nsec(nsec_drc_1, curveid = "a")),
    "`group_var` must name a column of the data in `object`, not 'a'"
  )
})

test_that("drc model provides NA estimates when no realisation crosses the reference", {
  skip_if_not_installed("drc")
  # SE(e) exceeds e in nsec_drc_2; e is drawn on the log scale, so no
  # replicate is excluded, but none crosses the reference in either direction
  expect_no_warning(output <- nsec(nsec_drc_2, seed = 1, draws = TRUE))

  expect_equal(output$direction, c("decreasing", "increasing"))
  expect_equal(output$estimate, c(NA_real_, NA_real_))
  for (row_draws in output$draws) {
    expect_false(anyNA(row_draws$value.draw))
  }
})

# nsec.brmsfit — additional tests ------------------------------------------

# Realisations that start past the reference, change away from the effect and
# pass to the other side are censored (#74). No realisation of group 1 crosses
# in the decreasing direction, so that row is NA.
test_that("brms grouped nsec with draws has one row per group and direction", {
  output <- suppressWarnings(
    nsec(
      brms_model_2,
      x_var = "x",
      group_var = "z",
      x_control = "shared",
      draws = TRUE
    )
  )

  expect_equal(
    output$censored,
    vapply(output$draws, function(d) mean(is.infinite(d$value.draw)), 0.0)
  )
  expect_equal(
    output$excluded,
    vapply(output$draws, function(d) mean(is.na(d$value.draw)), 0.0)
  )

  expect_snapshot({
    print(output, width = Inf)
    output$draws[[1]]
  })
})

test_that("brmsfit nsec resolution is stored correctly", {
  output <- nsec(brms_model_3, x_var = "x", resolution = 600)

  expect_equal(
    pillar::tbl_sum(output)[["Settings"]],
    "resolution 600 | 1000 posterior draws"
  )
})

test_that("a larger sig_val moves the decreasing reference towards the control", {
  strict <- nsec(brms_model_3, x_var = "x", sig_val = 0.001)
  loose <- suppressWarnings(nsec(brms_model_3, x_var = "x", sig_val = 0.1))

  expect_gt(loose$reference[[1]], strict$reference[[1]])
  expect_lt(loose$estimate[[1]], strict$estimate[[1]])
})

test_that("brmsfit nsec xform changes output values with grouping", {
  output_1 <- suppressWarnings(
    nsec(brms_model_2, x_var = "x", group_var = "z", by_group = TRUE)
  )
  output_2 <- suppressWarnings(nsec(
    brms_model_2,
    x_var = "x",
    group_var = "z",
    by_group = TRUE,
    xform = function(x) x * 10
  ))

  expect_equal(output_1$estimate * 10, output_2$estimate)
  expect_equal(output_1$conf.low * 10, output_2$conf.low)
  expect_equal(output_1$conf.high * 10, output_2$conf.high)

  expect_equal(output_1$reference, output_2$reference)
  expect_equal(output_1$ecnsec, output_2$ecnsec)
  expect_equal(output_1$ecnsec.low, output_2$ecnsec.low)
  expect_equal(output_1$ecnsec.high, output_2$ecnsec.high)
})

test_that("a decreasing xform mirrors a censored NSEC and its draws (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_nsec_curves(x_vec)), x_vec)

  ident <- suppressWarnings(nsec(pred, draws = TRUE))
  neg <- suppressWarnings(nsec(pred, draws = TRUE, xform = function(x) -x))

  expect_equal(neg$estimate[[1]], -ident$estimate[[1]])
  expect_equal(neg$conf.low[[1]], -ident$conf.high[[1]])
  expect_equal(neg$conf.high[[1]], -ident$conf.low[[1]])
  expect_identical(
    neg$draws[[1]]$value.draw,
    -ident$draws[[1]]$value.draw
  )
})

# nsec.drc — additional tests ---------------------------------------------

test_that("nsec drc model has expected structure and shape", {
  skip_if_not_installed("drc")
  output <- nsec(
    nsec_drc_1,
    x_var = "x",
    sig_val = 0.05,
    resolution = 600,
    seed = 1
  )

  expect_named(
    output,
    c(
      "metric",
      "direction",
      "estimate",
      "conf.low",
      "conf.high",
      "sig_val",
      "type",
      "anchor",
      "pool",
      "control",
      "reference",
      "asymptote",
      "ecnsec",
      "ecnsec.low",
      "ecnsec.high",
      "censored",
      "excluded"
    )
  )

  expect_snapshot({
    print(output, width = Inf)
  })
})

test_that("drc nsec xform changes output values", {
  skip_if_not_installed("drc")
  output_1 <- nsec(nsec_drc_1, x_var = "x", seed = 1)
  output_2 <- nsec(nsec_drc_1, x_var = "x", xform = function(x) x * 2, seed = 1)

  expect_equal(output_1$estimate * 2, output_2$estimate)
  expect_equal(output_1$conf.low * 2, output_2$conf.low)
  expect_equal(output_1$conf.high * 2, output_2$conf.high)

  expect_equal(output_1$reference, output_2$reference)
  expect_equal(output_1$ecnsec, output_2$ecnsec)
  expect_equal(output_1$ecnsec.low, output_2$ecnsec.low)
  expect_equal(output_1$ecnsec.high, output_2$ecnsec.high)
})

# nsec input validation ----------------------------------------------------

test_that("nsec input validation catches non-numeric sig_val", {
  expect_error(
    nsec(brms_model_3, x_var = "x", sig_val = "strict"),
    "`sig_val` must be a number \\(non-missing numeric scalar\\)"
  )
})

test_that("nsec input validation catches non-numeric resolution", {
  expect_error(
    nsec(brms_model_1, x_var = "x", resolution = "high"),
    "`resolution` must be a whole number \\(non-missing integer scalar or double equivalent\\)"
  )
})

test_that("nsec input validation catches non-logical draws", {
  expect_error(
    nsec(brms_model_1, x_var = "x", draws = "yes"),
    "`draws` must be a flag \\(TRUE or FALSE\\)"
  )
})


test_that("nsec errors when a toxval_pred is given predict-level arguments", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    nsec(pred, resolution = 100, x_range = c(0, 5)),
    "so `resolution`, `x_range` must not be supplied"
  )
  expect_error(
    nsec(pred, x_control = 1),
    "so `x_control` must not be supplied"
  )
})

test_that("curveid must not be supplied with group_var", {
  skip_if_not_installed("drc")
  expect_error(
    suppressWarnings(nsec(nsec_drc_1, curveid = "time", group_var = "time")),
    "`curveid` must not be supplied with `group_var`"
  )
})

test_that("anchor is model or component and is recorded in the result", {
  model <- nsec(brms_model_3, x_var = "x")
  component <- nsec(brms_model_3, x_var = "x", anchor = "component")

  expect_equal(model$anchor, c("model", "model"))
  expect_equal(component$anchor, c("component", "component"))
  # the two coincide for a fit that is not model-averaged
  expect_equal(component$estimate, model$estimate)

  expect_error(
    nsec(brms_model_3, x_var = "x", anchor = "control"),
    "`anchor` must match 'component' or 'model', not 'control'"
  )
})

test_that("nsec censors range effects when no realisation has a span", {
  x_vec <- 0:10
  # rising curves have no decreasing span under range
  pred <- compute_pred(list(rbind(10 + x_vec, 11 + x_vec)), x_vec)

  output <- suppressWarnings(nsec(pred, type = "range"))

  expect_equal(
    unlist(
      output[1, c("ecnsec", "ecnsec.low", "ecnsec.high")],
      use.names = FALSE
    ),
    c(1, 1, 1)
  )
})

# Multivariate fits -------------------------------------------------------

test_that("nsec gives rows for each response of a multivariate brmsfit", {
  result <- suppressWarnings(
    nsec(nsec_multi_model_2, x_var = "dose", resolution = 50)
  )

  expect_identical(
    result$response,
    factor(
      c("spsurvival", "spsurvival", "spgrowth", "spgrowth"),
      levels = c("spsurvival", "spgrowth")
    )
  )
  expect_identical(result$direction, rep(c("decreasing", "increasing"), 2))
})

test_that("nsec takes extra risk for a binomial response", {
  # predicted at one trial, a binomial response is a proportion bounded at 1,
  # so its increasing reference and ecnsec are defined
  result <- suppressWarnings(
    nsec(brms_model_7, x_var = "x", resolution = 50)
  )
  row <- result[
    result$response == "survived" & result$direction == "increasing",
  ]

  expect_true(is.finite(row$reference))
  expect_lte(row$reference, 1)
  expect_true(is.finite(row$ecnsec))
})

test_that("nsec relative takes ecnsec as a proportion of the span to the asymptote", {
  # with an asymptote of 0 the decreasing span is the control, as under absolute
  absolute <- suppressWarnings(
    nsec(brms_model_1, x_var = "x", resolution = 50)
  )
  relative <- suppressWarnings(
    nsec(
      brms_model_1,
      x_var = "x",
      type = "relative",
      asymptote = c(decreasing = 0),
      resolution = 50
    )
  )

  expect_equal(relative$ecnsec[[1]], absolute$ecnsec[[1]])
  expect_equal(relative$estimate[[1]], absolute$estimate[[1]])
})

# multivariate fits ------------------------------------------------------------

# The deprecated nsec_multi() gave, for this fit:
#                          lower,     estimate,  upper      reference:
#   sp_survival decreasing 0.2026466, 0.4624833, 0.6802316, 0.9208626
#   sp_survival increasing 0.001,     1.5,       1.5,       1.0
#   sp_growth   decreasing 0.4181719, 0.8688531, 1.5,       0.8209478
#   sp_growth   increasing 1.5,       1.5,       1.5,       2.350757
# The references agree. nsec() places or censors a realisation with no crossing
# rather than setting it to max(x_vec) (#60). sp_survival increasing has no
# realisation that crosses its reference, so it is NA. In sp_growth decreasing,
# 10 realisations start below the reference without crossing it. 5 rise, away
# from the effect, and pass above the reference without returning, so they are
# censored (#74).
test_that("nsec of a multivariate fit against the deprecated nsec_multi", {
  output <- suppressWarnings(
    nsec(nsec_multi_model_2, x_var = "dose", resolution = 50)
  )
  expect_length(output$censored, nrow(output))
  expect_length(output$excluded, nrow(output))

  expect_equal(
    output$estimate,
    c(0.4615262, NA, 0.8663563, 1.5),
    tolerance = 1e-6
  )
  expect_equal(
    output$conf.low,
    c(0.1559251, NA, 0.4073518, 1.5),
    tolerance = 1e-6
  )
  expect_equal(
    output$conf.high,
    c(0.6570357, NA, 1.5, 1.5),
    tolerance = 1e-6
  )
  expect_equal(
    output$reference,
    c(0.9208626, 1, 0.8209478, 2.350757),
    tolerance = 1e-6
  )
})

test_that("nsec gives each response its own realisations", {
  output <- suppressWarnings(
    nsec(nsec_multi_model_2, x_var = "dose", resolution = 50, draws = TRUE)
  )

  expect_equal(vapply(output$draws, nrow, integer(1)), rep(1000L, 4))
  expect_false(identical(
    output$draws[[1]]$value.draw,
    output$draws[[3]]$value.draw
  ))
})

test_that("nsec of a multivariate toxval_pred matches nsec of the fit", {
  pred <- toxval_predict(nsec_multi_model_2, x_var = "dose", resolution = 50)

  expect_identical(
    suppressWarnings(nsec(pred)),
    suppressWarnings(
      nsec(nsec_multi_model_2, x_var = "dose", resolution = 50)
    )
  )
})

test_that("nsec returns both types from the same predictions", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec)),
    x_vec,
    family = "beta"
  )

  result <- nsec(pred, type = c("absolute", "relative_deviation"))
  expect_identical(
    result$type,
    c("absolute", "absolute", "relative_deviation", "relative_deviation")
  )
  expect_equal(result$estimate[1:2], result$estimate[3:4])
  expect_equal(result$ecnsec[1], result$ecnsec[3])
  expect_gt(result$ecnsec[4], result$ecnsec[2])
})

test_that("nsec orders several types within each group and preserves single-type draws", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(
      rbind(0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec),
      rbind(0.1 + 0.04 * x_vec, 0.15 + 0.04 * x_vec)
    ),
    x_vec,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "group",
    family = "beta"
  )

  types <- c("absolute", "relative_deviation")
  both <- suppressWarnings(nsec(pred, type = types, draws = TRUE))
  absolute <- suppressWarnings(nsec(pred, type = "absolute", draws = TRUE))
  relative_deviation <- suppressWarnings(nsec(
    pred,
    type = "relative_deviation",
    draws = TRUE
  ))

  expect_identical(as.character(both$group), rep(c("A", "B"), each = 4))
  expect_identical(both$type, rep(rep(types, each = 2), 2))
  expect_identical(both$direction, rep(c("decreasing", "increasing"), 4))
  for (single in list(absolute, relative_deviation)) {
    selected <- both[both$type == single$type[1], ]
    expect_identical(selected$estimate, single$estimate)
    expect_identical(selected$reference, single$reference)
    expect_identical(selected$ecnsec, single$ecnsec)
    expect_identical(selected$draws, single$draws)
  }
})

test_that("nsec several types retain their rows through pooling and contrasts", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(
      rbind(0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec),
      rbind(0.1 + 0.04 * x_vec, 0.15 + 0.04 * x_vec)
    ),
    x_vec,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "group",
    family = "beta"
  )
  pred$meta$group_counts <- c(A = 10, B = 20)
  types <- c("absolute", "relative_deviation")

  for (pool in c("mixture", "mean_estimate", "mean_curve")) {
    both <- suppressWarnings(nsec(pred, type = types, pool = pool))
    expect_identical(both$type, rep(types, each = 2))
    for (one_type in types) {
      single <- suppressWarnings(nsec(pred, type = one_type, pool = pool))
      selected <- both[both$type == one_type, ]
      expect_equal(selected$estimate, single$estimate)
      expect_equal(selected$ecnsec, single$ecnsec)
    }
  }

  source <- suppressWarnings(nsec(pred, type = types, draws = TRUE))
  from_fit <- suppressWarnings(group_contrast(
    pred,
    c("A", "B"),
    metric = "nsec",
    type = types
  ))
  from_source <- suppressWarnings(group_contrast(source, c("A", "B")))
  expect_identical(from_fit, from_source)
  expect_identical(from_fit$type, rep(rep(types, each = 4), 1))
})

test_that("nsec refuses direct before prediction, alone or among other types", {
  object <- structure(list(), class = "unrecognised_fit")
  message <- "`type` must not be 'direct' for an NSEC"

  expect_error(nsec(object, type = "direct"), message, fixed = TRUE)
  expect_error(
    nsec(object, type = c("absolute", "direct")),
    message,
    fixed = TRUE
  )
  expect_error(
    nsec(object, type = c("absolute", "invalid")),
    "'absolute', 'range', 'relative' or 'relative_deviation'",
    fixed = TRUE
  )
})

test_that("invalid nsec type leaves the relative warning for a valid call", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- FALSE
  predict_calls <- 0L
  local_mocked_bindings(toxval_predict = function(...) {
    predict_calls <<- predict_calls + 1L
    stop("prediction was called")
  })

  expect_no_warning(expect_error(
    nsec(brms_model_1, x_var = "x", type = c("relative", "invalid")),
    "invalid"
  ))
  expect_identical(predict_calls, 0L)
  expect_false(warning_state$warned)
})

test_that("bayesnec fit classes inherit recorded sig_val and accept an override", {
  skip_if_not_installed("bayesnec")
  fits <- list(
    bayesnec_ecx4param,
    bayesnec_manec_example,
    bayesnec_group_unequal,
    bayesnec_joint_shifted,
    bayesnec_hurdle_log
  )
  set_record <- function(fit, value) {
    if (inherits(fit, "bayesnecgroupfit")) {
      fit$fits <- lapply(fit$fits, set_record, value = value)
    } else if (inherits(fit, "bayesnechurdlefit")) {
      fit$growth <- set_record(fit$growth, value)
      fit$survival <- set_record(fit$survival, value)
    } else {
      record <- attr(fit, "bnec_expand_args")
      record$sig_val <- value
      attr(fit, "bnec_expand_args") <- record
    }
    fit
  }
  for (fit in fits) {
    recorded <- set_record(fit, 0.05)
    inherited <- suppressWarnings(nsec(recorded, resolution = 30))
    explicit <- suppressWarnings(nsec(
      recorded,
      sig_val = 0.05,
      resolution = 30
    ))
    override <- suppressWarnings(nsec(
      recorded,
      sig_val = 0.02,
      resolution = 30
    ))
    legacy <- suppressWarnings(nsec(set_record(fit, NULL), resolution = 30))
    from_prediction <- suppressWarnings(nsec(toxval_predict(
      recorded,
      resolution = 30
    )))
    expect_identical(inherited, explicit)
    expect_identical(inherited, from_prediction)
    expect_true(all(inherited$sig_val == 0.05))
    expect_true(all(override$sig_val == 0.02))
    expect_true(all(legacy$sig_val == 0.01))
  }
})

test_that("separately fitted bayesnec levels use their own recorded sig_val", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_group_unequal
  values <- c(0.05, 0.1)
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- values[i]
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  result <- suppressWarnings(nsec(fit, resolution = 30, draws = TRUE))
  expect_identical(unique(result$sig_val), values)
  for (i in seq_along(values)) {
    explicit <- suppressWarnings(nsec(
      fit,
      sig_val = values[i],
      resolution = 30,
      draws = TRUE
    ))
    level <- fit$levels[i]
    selected <- as.character(result$group) == level
    expect_identical(result$draws[selected], explicit$draws[selected])
  }
  expect_error(nsec(fit, pool = "mixture", resolution = 30), "one `sig_val`")
})

test_that("a third-party toxval_pred without a recorded reference retains 0.01", {
  skip_if_not_installed("bayesnec")
  source <- toxval_predict(bayesnec_ecx4param, resolution = 30)
  source$meta$source_class <- "thirdpartyfit"
  source$meta$sig_val <- NULL
  pred <- new_toxval_pred(
    curves = source$curves,
    keys = source$keys,
    x_vec = source$x_vec,
    control = source$control,
    asymptote = source$asymptote,
    meta = source$meta
  )
  inherited <- suppressWarnings(nsec(pred))
  explicit <- suppressWarnings(nsec(pred, sig_val = 0.01))
  expect_identical(inherited, explicit)
  expect_true(all(inherited$sig_val == 0.01))
})

test_that("hurdle component records agree or fall back to 0.01", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_hurdle_log
  growth <- attr(fit$growth, "bnec_expand_args")
  survival <- attr(fit$survival, "bnec_expand_args")
  growth$sig_val <- 0.05
  survival$sig_val <- 0.1
  attr(fit$growth, "bnec_expand_args") <- growth
  attr(fit$survival, "bnec_expand_args") <- survival
  fallback <- suppressWarnings(nsec(fit, resolution = 30))
  expect_true(all(fallback$sig_val == 0.01))
  expect_true(all(
    suppressWarnings(nsec(fit, sig_val = 0.02, resolution = 30))$sig_val == 0.02
  ))
  attr(fit$survival, "bnec_expand_args") <- NULL
  inherited <- suppressWarnings(nsec(fit, resolution = 30))
  expect_true(all(inherited$sig_val == 0.05))
  attr(fit$survival, "bnec_expand_args") <- list()
  expect_true(all(suppressWarnings(nsec(fit, resolution = 30))$sig_val == 0.01))
})

test_that("an empty explicit sig_val retains the scalar validation message", {
  expect_error(
    nsec(brms_model_3, x_var = "x", sig_val = numeric(0)),
    "must be a number"
  )
})

test_that("plate levels keep their own reference with and without full parts", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_group_plates
  values <- c(0.05, 0.1)
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- values[i]
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  check <- function(force_full) {
    if (force_full) {
      original <- toxval:::assemble_bnec_levels
      local_mocked_bindings(assemble_bnec_levels = function(
        object,
        parts,
        x_var,
        family
      ) {
        pred <- original(object, parts, x_var, family)
        n <- pred$meta$n_realisation
        pred$meta$full_parts <- stats::setNames(
          toxval:::pack_bnec_parts(parts, n),
          object$levels
        )
        pred
      })
    }
    pred <- suppressWarnings(toxval_predict(fit, resolution = 30))
    expect_identical(is.null(pred$meta$full_parts), !force_full)
    expect_identical(unique(pred$meta$sig_val), values)
    from_fit <- suppressWarnings(nsec(fit, resolution = 30, draws = TRUE))
    from_pred <- suppressWarnings(nsec(pred, draws = TRUE))
    expect_identical(from_fit, from_pred)
    expect_identical(unique(from_fit$sig_val), values)
    for (i in seq_along(values)) {
      explicit <- suppressWarnings(nsec(
        fit,
        sig_val = values[i],
        resolution = 30,
        draws = TRUE
      ))
      selected <- as.character(from_fit$group) == fit$levels[i]
      expect_identical(from_fit$draws[selected], explicit$draws[selected])
    }
    ex_fit <- suppressWarnings(exceedance(fit, 1, resolution = 30))
    ex_pred <- suppressWarnings(exceedance(pred, 1))
    expect_identical(ex_fit, ex_pred)
    expect_error(
      suppressWarnings(group_contrast(
        fit,
        fit$levels[1:2],
        metric = "nsec",
        resolution = 30
      )),
      "recompute a `toxval` result"
    )
    contrast_fit <- suppressWarnings(group_contrast(
      fit,
      fit$levels[1:2],
      metric = "nsec",
      sig_val = 0.05,
      resolution = 30
    ))
    contrast_pred <- suppressWarnings(group_contrast(
      pred,
      fit$levels[1:2],
      metric = "nsec",
      sig_val = 0.05
    ))
    expect_identical(contrast_fit, contrast_pred)
  }
  check(FALSE)
  check(TRUE)
})

test_that("a bayesnec record above the NSEC range leaves other estimates usable", {
  skip_if_not_installed("bayesnec")
  legacy <- bayesnec_ecx4param
  fit <- legacy
  record <- attr(fit, "bnec_expand_args")
  record$sig_val <- 0.6
  attr(fit, "bnec_expand_args") <- record
  pred <- toxval_predict(fit, resolution = 30)
  old_pred <- toxval_predict(legacy, resolution = 30)
  expect_identical(pred$meta$sig_val, 0.6)
  expect_identical(pred$curves, old_pred$curves)
  expect_identical(ecx(fit, resolution = 30), ecx(legacy, resolution = 30))
  expect_identical(
    effect_at(fit, 1, resolution = 30),
    effect_at(legacy, 1, resolution = 30)
  )
  expect_error(
    nsec(fit, resolution = 30),
    "recorded `sig_val` is 0\\.6; supply an explicit `sig_val` below 0\\.5"
  )
  expect_error(
    nsec(pred),
    "recorded `sig_val` is 0\\.6; supply an explicit `sig_val` below 0\\.5"
  )
  explicit <- nsec(fit, sig_val = 0.05, resolution = 30)
  expect_identical(explicit, nsec(legacy, sig_val = 0.05, resolution = 30))
  expect_identical(explicit, nsec(pred, sig_val = 0.05))
  expect_identical(
    exceedance(fit, 1, sig_val = 0.05, resolution = 30),
    exceedance(legacy, 1, sig_val = 0.05, resolution = 30)
  )
})

test_that("one high bayesnec group record does not block ECx or an override", {
  skip_if_not_installed("bayesnec")
  legacy <- bayesnec_group_unequal
  fit <- legacy
  record <- attr(fit$fits[[2]], "bnec_expand_args")
  record$sig_val <- 0.6
  attr(fit$fits[[2]], "bnec_expand_args") <- record
  pred <- suppressWarnings(toxval_predict(fit, resolution = 30))
  old_pred <- suppressWarnings(toxval_predict(legacy, resolution = 30))
  expect_identical(pred$meta$sig_val, c(0.01, 0.6))
  expect_identical(pred$curves, old_pred$curves)
  expect_identical(
    suppressWarnings(ecx(fit, resolution = 30)),
    suppressWarnings(ecx(legacy, resolution = 30))
  )
  expect_identical(
    suppressWarnings(effect_at(fit, 1, resolution = 30)),
    suppressWarnings(effect_at(legacy, 1, resolution = 30))
  )
  expect_error(
    suppressWarnings(nsec(fit, resolution = 30)),
    "recorded `sig_val` is 0\\.6; supply an explicit `sig_val` below 0\\.5"
  )
  expect_identical(
    suppressWarnings(nsec(fit, sig_val = 0.05, resolution = 30)),
    suppressWarnings(nsec(legacy, sig_val = 0.05, resolution = 30))
  )
})
