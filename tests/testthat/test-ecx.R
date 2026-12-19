# brms --------------------------------------------------------------------
test_that("ecx direction keeps default rows and their draws across fit classes", {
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
    list(object = bayesnec_group_unequal, pool = "mixture"),
    list(object = bayesnec_joint_shifted),
    list(object = bayesnec_hurdle_log),
    list(object = brms_observed_plate, x_var = "x", group_var = "treatment"),
    list(object = bayesnec_group_plates, pool = "mixture")
  )
  for (i in seq_along(cases)) {
    args <- c(cases[[i]], list(resolution = 12, draws = TRUE))
    full <- suppressWarnings(do.call(ecx, args))
    one <- c("decreasing", "increasing")[(i - 1L) %% 2L + 1L]
    selected <- suppressWarnings(do.call(
      ecx,
      c(args, list(direction = one))
    ))
    expect_identical(selected, full[full$direction == one, , drop = FALSE])
  }
})

test_that("ecx returns the same default rows for either pair order", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  full <- ecx(pred, draws = TRUE)
  expect_identical(
    ecx(pred, direction = c("decreasing", "increasing"), draws = TRUE),
    full
  )
  expect_identical(
    ecx(pred, direction = c("increasing", "decreasing"), draws = TRUE),
    full
  )
  for (one in c("decreasing", "increasing")) {
    expect_identical(
      ecx(pred, direction = one, draws = TRUE),
      full[full$direction == one, , drop = FALSE]
    )
  }
})

test_that("ecx direction warns only for returned rows", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- TRUE
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  args <- list(
    object = fit,
    type = "relative",
    proportion = 0.1,
    x_range = c(0, 1),
    n_boot = 30,
    seed = 42
  )
  warnings <- character()
  withCallingHandlers(
    do.call(ecx, c(args, list(direction = "decreasing"))),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("`excluded` column", warnings, fixed = TRUE)))
  warnings <- character()
  withCallingHandlers(
    do.call(ecx, c(args, list(direction = "increasing"))),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("`excluded` column", warnings, fixed = TRUE)))
  expect_false(any(grepl("`censored` column", warnings, fixed = TRUE)))

  x_vec <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x_vec)), x_vec)
  expect_warning(
    ecx(pred, type = "direct", reference = 5, direction = "decreasing"),
    "`censored` column"
  )
  expect_no_warning(
    ecx(pred, type = "direct", reference = 5, direction = "increasing")
  )
})

test_that("ecx direction omits asymptote warnings for a left-out row", {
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
      ecx(pred, type = "relative", direction = direction),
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

test_that("ecx direction rejects invalid selections", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  for (value in list(
    "sideways",
    c("decreasing", "decreasing"),
    NA_character_,
    character()
  )) {
    expect_error(
      ecx(pred, direction = value),
      "`direction`.*'decreasing'.*'increasing'"
    )
  }
})

test_that("exceedance and group contrast accept one direction", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  full_exceedance <- suppressWarnings(exceedance(pred, 1, estimate = "ecx"))
  selected <- suppressWarnings(exceedance(
    pred,
    1,
    estimate = "ecx",
    direction = "decreasing"
  ))
  expect_identical(
    selected,
    full_exceedance[full_exceedance$direction == "decreasing", , drop = FALSE]
  )
  full_nsec <- suppressWarnings(exceedance(pred, 1, estimate = "nsec"))
  selected_nsec <- suppressWarnings(exceedance(
    pred,
    1,
    estimate = "nsec",
    direction = "increasing"
  ))
  expect_identical(
    selected_nsec,
    full_nsec[full_nsec$direction == "increasing", , drop = FALSE]
  )

  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  result <- suppressWarnings(ecx(
    fit,
    group_var = "Herbicide",
    direction = "decreasing",
    n_boot = 12,
    seed = 42,
    draws = TRUE
  ))
  groups <- unique(as.character(result$group))[1:2]
  contrast <- group_contrast(result, groups = groups)
  expect_true(all(contrast$direction == "decreasing"))
  fit_contrast <- suppressWarnings(group_contrast(
    fit,
    groups = groups,
    group_var = "Herbicide",
    direction = "decreasing",
    n_boot = 12,
    seed = 42
  ))
  expect_identical(fit_contrast, contrast)
})

test_that("outputs ecx value", {
  output <- suppressWarnings(ecx(brms_model_1, x_var = "x", resolution = 1000))
  settings <- pillar::tbl_sum(output)[["Settings"]]

  expect_type(output$estimate, "double")
  expect_equal(output$estimate[[1]], 0.8320, tolerance = 0.001)
  expect_equal(output$conf.low[[1]], 0.820, tolerance = 0.001) # EXPECT-CHANGE delete commment the small change here comes from the tolerance not being strict enough,
  expect_equal(output$conf.high[[1]], 1.0500, tolerance = 0.001)
  expect_equal(output$metric, c("ecx", "ecx"))
  expect_equal(output$proportion, c(0.1, 0.1))
  expect_equal(settings, "resolution 1000 | 1000 posterior draws")
  expect_equal(output$direction, c("decreasing", "increasing"))
})

test_that("ecx_val changes when different value provided", {
  output_1 <- suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = 50))

  expect_equal(output_1$estimate[[1]], 0.975, tolerance = 0.001)
  expect_equal(output_1$conf.low[[1]], 0.9028335, tolerance = 1e-6)
  expect_equal(output_1$conf.high[[1]], 1.05, tolerance = 0.001)
  expect_equal(output_1$proportion, c(0.50, 0.50))

  output_2 <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    proportion = 0.50
  ))

  expect_equal(output_2$estimate[[1]], 0.975, tolerance = 0.001)
  expect_equal(output_2$conf.low[[1]], 0.9028335, tolerance = 1e-6)
  expect_equal(output_2$conf.high[[1]], 1.05, tolerance = 0.001)
  expect_equal(output_2$proportion, c(0.50, 0.50))

  expect_identical(output_1, output_2)
})

test_that("check ecx_val must be a numeric scalar and gives deprecation warning", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)
  lifecycle::expect_deprecated(ecx(pred, ecx_val = 10))

  expect_length(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = 50L)),
    13
  )
  expect_length(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = 50)),
    13
  )
  expect_error(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = c(50, 10, 2))),
    "`ecx_val` must be a number"
  )
  expect_error(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = "50")),
    "`ecx_val` must be a number"
  )
  expect_error(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = TRUE)),
    "`ecx_val` must be a number"
  )
})

test_that("resolution changes when different value is provided", {
  output <- suppressWarnings(ecx(brms_model_1, x_var = "x", resolution = 2))

  expect_equal(output$estimate[[1]], 0.836, tolerance = 0.001)
  expect_equal(output$conf.low[[1]], 0.822, tolerance = 0.001)
  expect_equal(output$conf.high[[1]], 1.050, tolerance = 0.001)
  expect_match(pillar::tbl_sum(output)[["Settings"]], "resolution 2")
})

test_that("proper resolution values can be passed", {
  expect_error(
    ecx(brms_model_1, x_var = "x", resolution = 1),
    regex = "`resolution` must be greater than 1, not 1"
  )

  expect_error(
    ecx(brms_model_1, x_var = "x", resolution = -2),
    regexp = "`resolution` must be greater than 1, not -2"
  )

  expect_error(
    ecx(brms_model_1, x_var = "x", resolution = TRUE),
    regexp = "`resolution` must be a whole number \\(non-missing integer scalar or double equivalent\\)"
  )

  expect_error(
    ecx(brms_model_1, x_var = "x", resolution = "3"),
    regexp = "`resolution` must be a whole number"
  )

  expect_error(
    ecx(brms_model_1, x_var = "x", resolution = 0),
    regexp = "`resolution` must be greater than 1, not 0"
  )
})

test_that("ecx posterior is defunct, draws replaced it", {
  skip_if_not_installed("drc")
  lifecycle::expect_defunct(ecx(nsec_drc_1, posterior = TRUE, seed = 1))
  lifecycle::expect_defunct(ecx(brms_model_1, x_var = "x", posterior = TRUE))
})

test_that("ecx draws returns the realisations", {
  output <- suppressWarnings(ecx(brms_model_1, x_var = "x", draws = TRUE))

  expect_type(output$draws[[1]]$value.draw, "double")
  expect_equal(nrow(output$draws[[1]]), 1000)
  expect_equal(output$estimate[[1]], 0.832, tolerance = 0.001)
  expect_equal(output$draws[[1]]$value.draw[[100]], 0.8189, tolerance = 0.001)
  expect_equal(output$draws[[1]]$value.draw[[1000]], 0.8247, tolerance = 0.001)
})

test_that("type = relative errors without an asymptote and type = range gives values (#19)", {
  expect_error(
    suppressWarnings(ecx(brms_model_1, x_var = "x", type = "relative")),
    regexp = "`type` must not be 'relative' when `object` supplies no asymptote"
  )

  output <- suppressWarnings(ecx(brms_model_1, x_var = "x", type = "range"))

  # 951 draws decrease and 49 increase; a draw with no span in a direction is
  # censored, so each row has an upper limit of max(x_vec)
  expect_equal(output$estimate[[1]], 0.822, tolerance = 0.0001)
  expect_equal(output$conf.low[[1]], 0.822, tolerance = 0.0001)
  expect_equal(output$conf.high[[1]], 1.05, tolerance = 0.0001)
  expect_equal(output$estimate[[2]], 1.05, tolerance = 0.0001)
  expect_equal(output$conf.low[[2]], 0.822, tolerance = 0.0001)
  expect_equal(output$conf.high[[2]], 1.05, tolerance = 0.0001)
})

test_that("check type = direct argument", {
  expect_error(
    ecx(brms_model_1, x_var = "x", type = "direct"),
    regexp = "`reference` must be supplied when `type` is 'direct'"
  )

  output <- ecx(brms_model_1, x_var = "x", type = "direct", reference = 10)

  expect_equal(output$estimate[[1]], NA_real_)
  expect_equal(output$conf.low[[1]], NA_real_)
  expect_equal(output$conf.high[[1]], NA_real_)
  expect_equal(output$proportion[[1]], NA_real_)
})

test_that("check type = direct argument with in range value", {
  expect_warning(
    expect_warning(
      output <- ecx(brms_model_1, x_var = "x", type = "direct", ecx_val = 0.5),
      regexp = 'Use `proportion`, a proportion rather than a percentage, or `reference` under `type = "direct"`'
    )
  )

  expect_equal(output$estimate[[1]], 0.954, tolerance = 0.001)
  expect_equal(output$conf.low[[1]], 0.8, tolerance = 0.001)
  expect_equal(output$conf.high[[1]], 1.05, tolerance = 0.001)
  expect_equal(output$proportion[[1]], NA_real_)
})

# Censoring a realisation that changes away from the effect (#74) applies to
# nsec() only. Under `direct` the
# reference is a level the user supplies, so a realisation past it at the
# control keeps the control. 95% of these controls exceed 0.5, and the
# increasing row stays at the control.
test_that("ecx under direct keeps the control for a realisation past the reference (#74)", {
  output <- suppressWarnings(
    ecx(brms_model_1, x_var = "x", type = "direct", reference = 0.5)
  )

  expect_equal(
    unlist(output[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 0.9537893, conf.low = 0.8, conf.high = 1.05),
    tolerance = 1e-6
  )
  expect_equal(
    unlist(output[2, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 0.8, conf.low = 0.8, conf.high = 1.0307254),
    tolerance = 1e-6
  )
})

test_that("check type = absolute argument", {
  output <- suppressWarnings(ecx(brms_model_1, x_var = "x", type = "absolute"))

  expect_equal(output$estimate[[1]], 0.8320, tolerance = 0.001)
  expect_equal(output$conf.low[[1]], 0.820, tolerance = 0.01)
  expect_equal(output$conf.high[[1]], 1.050, tolerance = 0.001)
  expect_equal(output$type[[1]], "absolute")
})

test_that("check type = range and absolute arguments behave as expeceted", {
  output1 <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    type = "range",
    proportion = 0.50
  ))
  output2 <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    type = "absolute",
    proportion = 0.50
  ))

  expect_gt(output2$estimate[[1]], output1$estimate[[1]])
  expect_equal(output1$estimate[[1]], 0.9165, tolerance = 0.001)
  expect_equal(output2$estimate[[1]], 0.9747, tolerance = 0.001)
})

test_that("type = absolute and value passed to trigger NAN catch and throws error", {
  expect_error(
    expect_warning(
      expect_warning(
        ecx(brms_model_1, x_var = "x", type = "absolute", x_control = -1),
        regexp = "lies outside the range of the data"
      ),
      regexp = "NaNs produced"
    ),
    regexp = "`object` gives no finite prediction at 244 of 500 grid values, between -1 and -0.001703; `x_control` and `x_range` must lie where the model is defined"
  )
})

test_that("type = range and value passed to trigger NAN catch and throws error", {
  expect_error(
    expect_warning(
      expect_warning(
        ecx(brms_model_1, x_var = "x", type = "range", x_control = -1),
        regexp = "lies outside the range of the data"
      ),
      regexp = "NaNs produced"
    ),
    regexp = "`object` gives no finite prediction at 244 of 500 grid values, between -1 and -0.001703; `x_control` and `x_range` must lie where the model is defined"
  )
})

test_that("type = direct and value passed to trigger NAN catch", {
  expect_error(
    expect_warning(
      expect_warning(
        ecx(brms_model_1, x_var = "x", type = "direct", x_control = -1),
        regexp = "lies outside the range of the data"
      ),
      regexp = "NaNs produced"
    ),
    regexp = "`object` gives no finite prediction at 244 of 500 grid values, between -1 and -0.001703; `x_control` and `x_range` must lie where the model is defined"
  )
})

test_that("type errors for an unsupported value and accepts distinct values", {
  expect_error(
    ecx(brms_model_1, x_var = "x", type = "something"),
    regex = "`type` must match 'absolute', 'direct', 'range', 'relative' or 'relative_deviation', not 'something'"
  )

  output <- suppressWarnings(
    ecx(brms_model_1, x_var = "x", type = c("range", "absolute"))
  )
  expect_identical(output$type, rep(c("range", "absolute"), each = 2))
})

test_that("several types give the same-seed single-type rows", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  types <- c("range", "absolute")
  proportions <- c(0.1, 0.5)
  args <- list(
    object = fit,
    proportion = proportions,
    seed = 42,
    n_boot = 30,
    resolution = 50,
    draws = TRUE
  )

  combined <- suppressWarnings(do.call(ecx, c(args, list(type = types))))
  separate <- dplyr::bind_rows(lapply(types, function(one_type) {
    suppressWarnings(do.call(ecx, c(args, list(type = one_type))))
  }))

  expect_identical(combined, separate)
})

test_that("relative in a type vector matches the single-type rows", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  types <- c("absolute", "relative")
  args <- list(
    object = fit,
    proportion = c(0.1, 0.5),
    seed = 42,
    n_boot = 30,
    resolution = 50,
    draws = TRUE
  )

  combined <- suppressWarnings(do.call(ecx, c(args, list(type = types))))
  separate <- dplyr::bind_rows(lapply(types, function(one_type) {
    suppressWarnings(do.call(ecx, c(args, list(type = one_type))))
  }))

  expect_identical(combined, separate)
  expect_identical(
    combined[c("asymptote", "control", "reference")],
    separate[c("asymptote", "control", "reference")]
  )
})

test_that("several types call toxval_predict once", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)
  calls <- 0L
  local_mocked_bindings(toxval_predict = function(...) {
    calls <<- calls + 1L
    pred
  })

  suppressWarnings(
    ecx(structure(list(), class = "example_fit"), type = c("range", "absolute"))
  )

  expect_identical(calls, 1L)
})

test_that("type values must be distinct and direct must be supplied alone", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    ecx(pred, type = c("range", "range")),
    "`type` must contain distinct values"
  )
  expect_error(
    ecx(pred, type = c("absolute", "invalid", "other")),
    "not 'invalid' or 'other'"
  )
  expect_error(
    ecx(pred, type = c("direct", "absolute"), reference = 5),
    "`type = 'direct'` must be supplied alone"
  )
  expect_error(
    ecx(pred, type = c("absolute", "range"), proportion = 1.5),
    "`proportion` must be less than or equal to 1 under `type = 'range'`"
  )
  direct <- ecx(pred, type = "direct", reference = 5)
  expect_identical(direct$type, rep("direct", 2))
  expect_true(all(is.na(direct$proportion)))
  expect_equal(direct$reference, c(5, 5))
})

test_that("grouped ECx rows follow curve, type, proportion and direction", {
  output <- suppressWarnings(ecx(
    brms_model_2,
    x_var = "x",
    group_var = "z",
    type = c("range", "absolute"),
    proportion = c(0.1, 0.5),
    resolution = 50
  ))

  expect_identical(as.character(output$group), rep(c("1", "2"), each = 8))
  expect_identical(output$type, rep(rep(c("range", "absolute"), each = 4), 2))
  expect_identical(output$proportion, rep(rep(c(0.1, 0.5), each = 2), 4))
  expect_identical(output$direction, rep(c("decreasing", "increasing"), 8))
})

test_that("hormesis_def is deprecated and ignored", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  lifecycle::expect_deprecated(
    output_max <- ecx(pred, hormesis_def = "max")
  )
  expect_identical(output_max, ecx(pred))

  lifecycle::expect_deprecated(
    output_con <- ecx(pred, hormesis_def = "control")
  )

  expect_identical(output_max, output_con)
})

test_that("a hormetic curve gives both an increasing and a decreasing ECx", {
  x_vec <- seq(0, 10, by = 0.01)
  # rises from a control of 10 to a peak of 14 at x = 2, then falls
  y <- 10 + 4 * x_vec - x_vec^2
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  output <- ecx(pred)

  expect_identical(output$direction, c("decreasing", "increasing"))
  expect_false(anyNA(output$estimate))
})

test_that("a hormetic fit gives a decreasing and an increasing EC50", {
  output <- ecx(brms_model_5, x_var = "x", proportion = 0.5)

  expect_equal(output$estimate[[1]], 2.4621, tolerance = 0.001)
  expect_equal(output$estimate[[2]], 0.394, tolerance = 0.001)
  expect_equal(output$direction, c("decreasing", "increasing"))
})

test_that("xform function is applied to the values", {
  output_1 <- suppressWarnings(ecx(brms_model_1, x_var = "x"))
  output_2 <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    xform = function(x) x - 1
  ))

  expect_equal(
    output_2$estimate[[1]],
    output_1$estimate[[1]] - 1,
    tolerance = 0.01
  )
  expect_equal(
    output_2$conf.low[[1]],
    output_1$conf.low[[1]] - 1,
    tolerance = 0.01
  )
  expect_equal(
    output_2$conf.high[[1]],
    output_1$conf.high[[1]] - 1,
    tolerance = 0.01
  )
})

test_that("a decreasing xform mirrors a censored ECx and its draws (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x_vec)), x_vec)

  ident <- suppressWarnings(
    ecx(pred, type = "direct", reference = 5, draws = TRUE)
  )
  neg <- suppressWarnings(ecx(
    pred,
    type = "direct",
    reference = 5,
    draws = TRUE,
    xform = function(x) -x
  ))

  expect_equal(neg$estimate[[1]], -ident$estimate[[1]])
  expect_equal(neg$conf.low[[1]], -ident$conf.high[[1]])
  expect_equal(neg$conf.high[[1]], -ident$conf.low[[1]])
  expect_identical(
    neg$draws[[1]]$value.draw,
    -ident$draws[[1]]$value.draw
  )
})

test_that("xform fails if function not passed", {
  expect_error(
    ecx(brms_model_1, x_var = "x", xform = 1),
    "`xform` must be a function"
  )
})

# The check is in the ecx() generic, so the class of the fit does not matter.
test_that("posterior is defunct whatever its value", {
  lifecycle::expect_defunct(
    ecx(brms_model_1, x_var = "x", posterior = "yes")
  )
})

test_that("prob_vals argument changes when new values provided", {
  output_1 <- suppressWarnings(ecx(brms_model_1, x_var = "x"))
  output_2 <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    prob_vals = c(0.35, 0.05, 0.9)
  ))
  columns <- c("estimate", "conf.low", "conf.high")

  expect_false(any(output_1[1, columns] == output_2[1, columns]))
})

test_that("check prob_vals argument errors with less then 3 values", {
  expect_error(
    ecx(brms_model_1, x_var = "x", prob_vals = c(0.45, 0.1)),
    regexp = "`prob_vals` must be length 3 not 2"
  )
})

test_that("check prob_vals argument errors if the first value is not in the middle", {
  expect_error(
    ecx(brms_model_1, x_var = "x", prob_vals = c(0.1, 0.5, 0.60)),
    regex = "`prob_vals` must be the central, lower and upper quantiles, in that order, not 0.1, 0.5 and 0.6"
  )
})

test_that("check prob_vals argument errors if the 2nd value is not the lowest", {
  expect_error(
    ecx(brms_model_1, x_var = "x", prob_vals = c(0.5, 0.6, 0.10)),
    regex = "`prob_vals` must be the central, lower and upper quantiles, in that order, not 0.5, 0.6 and 0.1"
  )
})

test_that("check prob_vals argument errors if the 3nd value is not the highest", {
  expect_error(
    ecx(brms_model_1, x_var = "x", prob_vals = c(0.5, 0.1, 0.05)),
    regex = "`prob_vals` must be the central, lower and upper quantiles, in that order, not 0.5, 0.1 and 0.05"
  )
})

test_that("check prob_vals errors with more than 3 values", {
  expect_error(
    ecx(
      brms_model_1,
      x_var = "x",
      prob_vals = c(0.4, 0.1, 0.6, 0.7, 0.05)
    ),
    regexp = "`prob_vals` must be length 3 not 5"
  )
})

# BRMS specific tests -----------------------------------------------------

test_that("ecx_val must be a single number, but proportion can take several", {
  expect_error(
    suppressWarnings(ecx(brms_model_1, x_var = "x", ecx_val = c(10, 50, 100))),
    "`ecx_val` must be a number"
  )

  output <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    proportion = c(0.10, 0.50, 1)
  ))
  expect_equal(output$metric, rep("ecx", 6))
  expect_equal(output$direction, rep(c("decreasing", "increasing"), 3))
  expect_equal(output$proportion, c(0.10, 0.10, 0.50, 0.50, 1, 1))
})

test_that("proportion must be greater than 0, and at most 1 under range", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  expect_no_error(suppressWarnings(ecx(
    pred,
    proportion = 0.02,
    type = "absolute"
  )))
  expect_no_error(suppressWarnings(ecx(
    pred,
    proportion = 1.5,
    type = "absolute"
  )))
  expect_no_error(suppressWarnings(ecx(pred, type = "range", proportion = 1)))

  expect_error(ecx(pred, proportion = 0), "`proportion` must be greater than 0")
  expect_error(
    ecx(pred, type = "range", proportion = 1.5),
    "`proportion` must be less than or equal to 1"
  )
})

test_that("reference under direct can be any number", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  expect_no_error(suppressWarnings(ecx(pred, type = "direct", reference = 0)))
  expect_no_error(suppressWarnings(ecx(
    pred,
    type = "direct",
    reference = 1000
  )))
  expect_no_error(suppressWarnings(ecx(
    pred,
    type = "direct",
    reference = -0.25
  )))
})

test_that("errors if x_var argument not provided", {
  expect_error(
    ecx(brms_model_1),
    regex = "`x_var` must be supplied for a `brmsfit`"
  )
})

test_that("errors if x_var is not in the data set", {
  expect_error(
    ecx(brms_model_1, x_var = "z"),
    "`x_var` must name a column of the data in `object`, not 'z'"
  )
})

test_that("errors if x_var is not in a predictor variable", {
  expect_error(
    ecx(brms_model_1, x_var = "y"),
    "`object` needs a value of 'x' to predict; name it as `x_var`, or as `group_var` to get one curve per level"
  )
})

test_that("errors if additional groups are present but group_var not specified", {
  expect_error(
    ecx(brms_model_2, x_var = "x"),
    regexp = "`object` needs a value of 'z' to predict; name it as `x_var`, or as `group_var` to get one curve per level"
  )
})

test_that("if by_group is TRUE you must supply a grouping variable in group_var that is in the data", {
  expect_error(
    suppressWarnings(ecx(brms_model_2, x_var = "x", by_group = TRUE)),
    "`group_var` must be supplied when `by_group` is TRUE"
  )

  expect_error(
    suppressWarnings(
      ecx(brms_model_2, x_var = "x", by_group = TRUE, group_var = "aa")
    ),
    "`group_var` must name a column of the data in `object`, not 'aa'"
  )

  expect_error(
    suppressWarnings(
      ecx(brms_model_2, x_var = "x", by_group = TRUE, group_var = 1)
    ),
    "`group_var` must be a string \\(non-missing character scalar\\) or NULL"
  )
})

test_that("by_group = TRUE and group_var supplied it groups the data based on the group_var", {
  expect_warning(
    lifecycle::expect_deprecated(
      output <- ecx(brms_model_2, x_var = "x", by_group = TRUE, group_var = "z")
    ),
    "a reported interval limit at the evaluated range boundary"
  )

  expect_equal(dim(output), c(4, 14))
  expect_true("group" %in% colnames(output))
  expect_equal(output$group, factor(c("1", "1", "2", "2")))
})

test_that("by_group = FALSE, group_var is a value in the data then it throws an", {
  expect_error(
    suppressWarnings(ecx(
      brms_model_2,
      x_var = "z",
      by_group = FALSE,
      group_var = "x",
      prob_vals = c(0.5, 0.025, 0.975)
    )),
    regexp = "`by_group = FALSE` with a `group_var` is no longer supported; every level of `group_var` now gives its own estimate"
  )
})

test_that("x_range limits where ecx looks for a crossing", {
  output <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    x_range = c(0.8, 0.9)
  ))
  expect_equal(output$conf.high, c(0.9, 0.9))
})

test_that("when group_var == x_var will error it errors", {
  expect_error(
    suppressWarnings(
      ecx(
        brms_model_1,
        x_var = "x",
        by_group = TRUE,
        group_var = "x",
        draws = TRUE
      )
    ),
    regexp = "group_var` and `x_var` must name different columns, not both 'x'"
  )
})

test_that("when by_group = TRUE, group_var is provided and draws = TRUE, you get draws for each group", {
  output <- suppressWarnings(ecx(
    brms_model_2,
    x_var = "x",
    by_group = TRUE,
    group_var = "z",
    draws = TRUE
  ))

  expect_equal(dim(output), c(4, 15))
  expect_true("group" %in% colnames(output))
  expect_true("draws" %in% colnames(output))
})

test_that("ecx passes other brms errors through unchanged", {
  local_mocked_bindings(
    posterior_epred = function(...) {
      stop(structure(
        class = c("brms_error", "error", "condition"),
        list(message = "some other brms problem", call = NULL)
      ))
    }
  )

  expect_error(
    ecx(brms_model_1, x_var = "x"),
    "some other brms problem",
    class = "brms_error"
  )
})

# more realistic examples -------------------------------------------------

test_that("brms additional example 1", {
  output <- suppressWarnings(ecx(brms_model_3, x_var = "x", ecx_val = 50))

  expect_equal(
    c(output$estimate[[1]], output$conf.low[[1]], output$conf.high[[1]]),
    c(2.0105, 1.9682, 2.055),
    tolerance = 0.0001
  )
})

# ecx.brmsfit — edge cases ------------------------------------------------

test_that("brmsfit ec50 is larger than ec10", {
  output <- suppressWarnings(
    ecx(brms_model_3, x_var = "x", proportion = c(0.1, 0.5))
  )
  decreasing <- output[output$direction == "decreasing", ]

  expect_identical(decreasing$proportion, c(0.1, 0.5))
  expect_gt(decreasing$estimate[[2]], decreasing$estimate[[1]])
})

test_that("brmsfit type = range gives smaller ECx than type = absolute", {
  e_rel <- suppressWarnings(ecx(
    brms_model_3,
    x_var = "x",
    type = "range",
    ecx_val = 50
  ))
  e_abs <- suppressWarnings(ecx(
    brms_model_3,
    x_var = "x",
    type = "absolute",
    ecx_val = 50
  ))

  expect_lt(e_rel$estimate[[1]], e_abs$estimate[[1]])
})

# Argument tests non model specific ---------------------------------------

test_that("ecx and nsec error when a toxval_pred is given predict-level arguments", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    ecx(pred, x_var = "x"),
    "`object` is a `toxval_pred`, whose grid is already built, so `x_var` must not be supplied"
  )
})

test_that("proportion must not be supplied under type = direct", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    ecx(pred, type = "direct", proportion = 0.1, reference = 5),
    "`proportion` must not be supplied when `type` is 'direct'"
  )
})

test_that("reference must not be supplied unless type is direct", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    ecx(pred, reference = 5),
    "`reference` must be NULL unless `type` is 'direct'"
  )
})

test_that("ecx_val must not be supplied with proportion or reference", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 11 - x_vec)), x_vec)

  expect_error(
    ecx(pred, ecx_val = 10, proportion = 0.1),
    "`ecx_val` must not be supplied with `proportion` or `reference`"
  )
  expect_error(
    ecx(pred, type = "direct", ecx_val = 5, reference = 5),
    "`ecx_val` must not be supplied with `proportion` or `reference`"
  )
})

test_that("horme is deprecated and ignored by ecx", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  lifecycle::expect_deprecated(output <- ecx(pred, horme = TRUE))
  expect_identical(output, ecx(pred))
})

test_that("proportion must not be empty", {
  expect_error(
    ecx(brms_model_3, x_var = "x", proportion = numeric(0)),
    "`proportion` must have at least one value"
  )
})

test_that("proportion must be finite", {
  expect_error(
    ecx(brms_model_3, x_var = "x", proportion = Inf),
    "`proportion` must be finite"
  )
})

test_that("EC10 and EC50 for drc NEC.3 change by less than one grid step", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.3())
  result <- ecx(fit, proportion = c(0.1, 0.5), seed = 42)
  decreasing <- result[result$direction == "decreasing", ]
  grid_step <- diff(range(bayesnec_nec_data$x)) / (500 - 1)
  old <- rbind(
    c(1.590343, 1.567348, 1.616369),
    c(1.965493, 1.939065, 1.996900)
  )
  current <- as.matrix(decreasing[c("estimate", "conf.low", "conf.high")])

  expect_lt(max(abs(current - old)), grid_step)
  expect_equal(
    unname(current),
    rbind(
      c(1.590278, 1.567494, 1.616530),
      c(1.965286, 1.938305, 1.995021)
    ),
    tolerance = 1e-3
  )
})

# Comparison to drc::ED() -------------------------------------------------

test_that("ecx direct matches drc::ED absolute", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())

  output <- ecx(fit, type = "direct", reference = 5, seed = 1)
  expected <- drc::ED(fit, 5, type = "absolute", display = FALSE)

  expect_equal(output$estimate[[1]], expected[[1]], tolerance = 0.01)
})

test_that("ecx absolute matches drc::ED for a curve with a lower limit of 0", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.3())

  output <- ecx(fit, proportion = 0.5, seed = 1)
  expected <- drc::ED(fit, 50, display = FALSE)

  expect_equal(output$estimate[[1]], expected[[1]], tolerance = 0.01)
})

test_that("ecx relative matches drc::ED relative", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())

  output <- suppressWarnings(
    ecx(fit, type = "relative", proportion = c(0.1, 0.5), seed = 1)
  )
  decreasing <- output[output$direction == "decreasing", ]
  expected <- drc::ED(fit, c(10, 50), type = "relative", display = FALSE)

  expect_equal(decreasing$estimate, unname(expected[, 1]), tolerance = 0.01)
})

test_that("ecx relative for drc Weibull fits matches drc::ED", {
  skip_if_not_installed("drc")
  for (constructor in list(drc::W1.4, drc::W2.4)) {
    fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = constructor())
    output <- suppressWarnings(
      ecx(
        fit,
        type = "relative",
        proportion = c(0.1, 0.5),
        n_boot = 3000,
        seed = 42
      )
    )
    decreasing <- output[output$direction == "decreasing", ]
    expected <- drc::ED(fit, c(10, 50), display = FALSE)

    expect_equal(decreasing$estimate, unname(expected[, 1]), tolerance = 0.015)
  }
})

test_that("relative ECx uses the smaller drc limit for decreasing fits", {
  skip_if_not_installed("drc")
  for (name in c("MM.3", "AR.3", "EXD.3")) {
    constructor <- getExportedValue("drc", name)
    fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = constructor())
    output <- suppressWarnings(
      ecx(
        fit,
        type = "relative",
        proportion = c(0.1, 0.5),
        n_boot = 3000,
        seed = 42
      )
    )
    expected <- drc::ED(fit, c(10, 50), display = FALSE)
    decreasing <- output$estimate[output$direction == "decreasing"]

    if (name != "EXD.3") {
      expect_gt(stats::coef(fit)[[1]], stats::coef(fit)[[2]])
    }
    expect_equal(decreasing, unname(expected[, 1]), tolerance = 0.015)
  }
})

test_that("relative EC10 uses the larger drc limit for increasing fits", {
  skip_if_not_installed("drc")
  set.seed(24)
  dose <- rep(c(0, 0.2, 0.5, 1, 2, 4, 8, 16), each = 3)
  fct <- drc::W2.4()
  parms <- matrix(
    rep(c(1.3, 1, 8, 3), each = length(dose)),
    nrow = length(dose)
  )
  mean <- fct$fct(dose, parms)
  data <- data.frame(
    dose = dose,
    response = mean + stats::rnorm(length(dose), sd = 0.1)
  )

  for (constructor in list(drc::W2.4, drc::LL.4)) {
    fit <- drc::drm(response ~ dose, data = data, fct = constructor())
    output <- suppressWarnings(
      ecx(fit, type = "relative", proportion = 0.1, n_boot = 3000, seed = 42)
    )
    expected <- drc::ED(fit, 10, display = FALSE)
    increasing <- output$estimate[output$direction == "increasing"]

    expect_equal(increasing, unname(expected[1, 1]), tolerance = 0.015)
  }
})

test_that("a continuous fit with a negative control warns when both directions are excluded", {
  skip_if_not_installed("drc")
  data <- drc::ryegrass
  data$shifted_rootl <- data$rootl - 10
  fit <- drc::drm(shifted_rootl ~ conc, data = data, fct = drc::LL.4())

  expect_warning(
    result <- ecx(fit, n_boot = 100, seed = 42),
    "2 rows have excluded realisations \\(100% per row\\).*`excluded` column"
  )
  expect_equal(result$excluded, c(1, 1))
  expect_true(all(is.na(result$estimate)))
})

# type = "relative" ----------------------------------------------------------

test_that("ecx relative warns that its meaning has changed", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- FALSE

  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec)),
    x_vec,
    asymptote = list(list(
      decreasing = c(2, 2),
      increasing = c(NA_real_, NA_real_)
    ))
  )

  # The increasing direction has no asymptote, but the decreasing direction
  # has an estimate, so only the change in meaning warns.
  warnings <- character()
  output <- withCallingHandlers(
    ecx(pred, type = "relative"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(
    warnings,
    "`type = \"relative\"` now measures from the control to the asymptote",
    fixed = TRUE
  )
  expect_equal(output$excluded, c(0, 1))
})

test_that("a wholly excluded direction is silent when its pair has a reference but no crossing", {
  skip_if_not_installed("drc")
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- FALSE

  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  warnings <- character()
  result <- withCallingHandlers(
    ecx(
      fit,
      type = "relative",
      proportion = c(0.1, 0.5),
      x_range = c(0, 1),
      seed = 42
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  decreasing <- result[result$direction == "decreasing", ]
  increasing <- result[result$direction == "increasing", ]
  expect_true(all(is.finite(decreasing$reference)))
  expect_true(is.na(decreasing$estimate[decreasing$proportion == 0.5]))
  expect_equal(decreasing$censored[decreasing$proportion == 0.5], 1)
  expect_equal(increasing$excluded, c(1, 1))
  expect_length(warnings, 2)
  expect_match(
    warnings[[1]],
    "`type = \"relative\"` now measures from the control to the asymptote",
    fixed = TRUE
  )
  expect_match(warnings[[2]], "`censored` column", fixed = TRUE)
  expect_false(any(grepl("`excluded` column", warnings, fixed = TRUE)))
})

test_that("ecx and nsec share one relative warning per session", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- FALSE

  x_vec <- 0:10
  curve <- c(10, 9, 8, 7, 6, 7, 8, 9, 10, 11, 12)
  pred <- compute_pred(
    list(rbind(curve, curve)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0, 0),
      increasing = c(20, 20)
    ))
  )

  expect_no_warning(ecx(pred, type = "absolute"))
  expect_no_warning(ecx(pred, type = "relative_deviation"))
  expect_no_warning(ecx(pred, type = "range"))
  expect_no_warning(ecx(pred, type = "direct", reference = 9))
  expect_no_warning(nsec(pred, type = "absolute"))
  expect_no_warning(nsec(pred, type = "relative_deviation"))
  expect_no_warning(nsec(pred, type = "range"))

  message <- '`type = "relative"` now measures from the control to the asymptote'
  expect_warning(ecx(pred, type = "relative"), message, fixed = TRUE)
  expect_no_warning(ecx(pred, type = "relative"))
  expect_no_warning(nsec(pred, type = "relative"))

  warning_state$warned <- FALSE
  expect_warning(nsec(pred, type = "relative"), message, fixed = TRUE)
  expect_no_warning(ecx(pred, type = "relative"))
})

test_that("relative among several types warns once in a fresh session state", {
  warning_state <- toxval:::.relative_warning_state
  was_warned <- warning_state$warned
  withr::defer(warning_state$warned <- was_warned)
  warning_state$warned <- FALSE

  x_vec <- 0:10
  curve <- c(10, 9, 8, 7, 6, 7, 8, 9, 10, 11, 12)
  pred <- compute_pred(
    list(rbind(curve, curve)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0, 0),
      increasing = c(20, 20)
    ))
  )

  message <- '`type = "relative"` now measures from the control to the asymptote'
  expect_warning(
    ecx(pred, type = c("absolute", "relative")),
    message,
    fixed = TRUE
  )
  expect_no_warning(ecx(pred, type = c("absolute", "relative")))
})

test_that("ecx relative measures from the control to the asymptote", {
  # a control of 10 and a lower asymptote of 2: the EC50 reference is 6
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec)),
    x_vec,
    asymptote = list(list(
      decreasing = c(2, 2),
      increasing = c(NA_real_, NA_real_)
    ))
  )

  output <- suppressWarnings(ecx(pred, type = "relative", proportion = 0.5))

  expect_equal(output$estimate, c(4, NA))
  expect_equal(output$reference, c(6, NA))
  expect_equal(output$asymptote, c(2, NA))
})

test_that("ecx relative with an asymptote of 0 matches absolute", {
  absolute <- suppressWarnings(
    ecx(brms_model_1, x_var = "x", resolution = 50)
  )
  relative <- suppressWarnings(
    ecx(
      brms_model_1,
      x_var = "x",
      type = "relative",
      asymptote = c(decreasing = 0),
      resolution = 50
    )
  )

  expect_equal(relative$estimate[[1]], absolute$estimate[[1]])
  expect_equal(relative$asymptote, c(0, NA))
})

test_that("ecx relative takes a named parameter of a brmsfit on the response scale", {
  # brms_model_4 is a beta fit with a logit link, so `bot` is on the logit
  # scale
  output <- suppressWarnings(
    ecx(
      brms_model_4,
      x_var = "x",
      group_var = "herbicide",
      type = "relative",
      asymptote = c(decreasing = "bot"),
      resolution = 50
    )
  )
  bot <- brms::posterior_linpred(
    brms_model_4,
    newdata = data.frame(x = min(brms_model_4$data$x), herbicide = "ametryn"),
    nlpar = "bot",
    re_formula = NA
  )

  expect_equal(output$asymptote[[1]], stats::median(stats::plogis(bot[, 1])))
})

test_that("ecx gives an NA asymptote unless type is relative", {
  skip_if_not_installed("drc")
  output <- ecx(nsec_drc_1, seed = 1, n_boot = 50, resolution = 50)

  expect_equal(output$asymptote, c(NA_real_, NA_real_))
})

test_that("ecx relative caps proportion at 1", {
  skip_if_not_installed("drc")
  expect_error(
    suppressWarnings(
      ecx(nsec_drc_1, type = "relative", proportion = 1.5, n_boot = 10)
    ),
    "`proportion` must be less than or equal to 1, not 1.5"
  )
})

test_that("ecx relative errors for a drc function that supplies no asymptote", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::L.4())

  expect_error(
    suppressWarnings(ecx(fit, type = "relative", n_boot = 10)),
    "`type` must not be 'relative' when `object` supplies no asymptote"
  )
})

test_that("ecx errors when asymptote names no non-linear parameter", {
  expect_error(
    ecx(
      brms_model_4,
      x_var = "x",
      group_var = "herbicide",
      asymptote = c(decreasing = "slope")
    ),
    "`asymptote` must name non-linear parameters of `object`, one of 'top', 'bot', 'beta' or 'ec50', not 'slope'"
  )
})

test_that("ecx errors when asymptote is supplied for a multivariate brmsfit", {
  expect_error(
    ecx(nsec_multi_model_2, x_var = "dose", asymptote = c(decreasing = 0)),
    "`asymptote` must be NULL for a multivariate `brmsfit`"
  )
})

test_that("ecx reports the control at the lowest concentration in the data", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  pred <- toxval_predict(fit, n_boot = 50, seed = 1)
  at_zero <- stats::median(pred$curves[[1]][, 1])

  expect_equal(pred$x_vec[1], 0)
  expect_equal(ecx(fit, n_boot = 50, seed = 1)$control, c(at_zero, at_zero))
  expect_equal(
    ecx(fit, x_range = c(0, 30), n_boot = 50, seed = 1)$control,
    c(at_zero, at_zero)
  )
  expect_error(
    ecx(fit, x_range = c(1, 30), n_boot = 50, seed = 1),
    "`x_range` must start at the control concentration, 0, not 1; supply `x_control`",
    fixed = TRUE
  )
})
