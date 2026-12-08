testthat::skip_if_not_installed("bayesnec")

test_that("observed levels retain their own grids and the common mean range", {
  for (fit in list(bayesnec_group_plates, bayesnec_joint_plates)) {
    pred <- toxval_predict(fit, resolution = 30)
    expect_length(pred$curves, 6)
    expect_equal(
      sort(unique(vapply(pred$x_vec, `[`, numeric(1), 1L))),
      c(0.05, 0.15)
    )
    common <- common_mean_prediction(fit, pred, NULL, NULL, 30, FALSE)
    expect_equal(vapply(common$x_vec, `[`, numeric(1), 1L), rep(0.15, 6))
  }
  fit <- bayesnec_hurdle_plates
  for (component in c("combined", "growth", "survival")) {
    pred <- toxval_predict(fit, resolution = 30, which = component)
    expect_length(pred$curves, 3)
    expect_equal(vapply(pred$x_vec, `[`, numeric(1), 1L), c(0.05, 0.05, 0.15))
  }
})

test_that("recorded control applies to every plate in composed fits", {
  group <- bayesnec_group_plates
  for (i in seq_along(group$fits)) {
    group$fits[[i]]$call_args$x_control <- 0.05
  }
  joint <- bayesnec_joint_plates
  joint$call_args$x_control <- 0.05
  hurdle <- bayesnec_hurdle_plates
  hurdle$survival$call_args$x_control <- 0.05
  for (fit in list(group, joint, hurdle)) {
    pred <- toxval_predict(fit, resolution = 30)
    expect_true(all(vapply(pred$x_vec, `[`, numeric(1), 1L) == 0.05))
    expect_true(all(as.numeric(pred$meta$x_control) == 0.05))
  }
  direct <- toxval_predict(group$fits$a, resolution = 30)
  composed <- toxval_predict(group, resolution = 30)
  expect_equal(composed$curves[[3]], direct$curves[[3]], tolerance = 1e-12)
})

test_that("own x_range sets a common upper end and keeps each control", {
  for (fit in list(bayesnec_group_unequal, bayesnec_joint_shifted)) {
    pred <- toxval_predict(fit, resolution = 30, x_range = c(0, 3))
    expect_equal(vapply(pred$x_vec, `[`, numeric(1), 1L), c(0, 0.2))
    expect_equal(vapply(pred$x_vec, max, numeric(1)), c(3, 3))
    expect_error(
      toxval_predict(fit, x_range = c(0.2, 3)),
      "must start at the control"
    )
  }
})

test_that("inline fitted grids and extended group NSEC use each level fit", {
  for (fit in list(bayesnec_joint_log, bayesnec_hurdle_log)) {
    pred <- toxval_predict(fit, resolution = 30)
    grids <- if (is.list(pred$x_vec)) pred$x_vec else list(pred$x_vec)
    for (grid in grids) {
      axis <- attr(grid, "fitted_axis")
      expect_type(axis, "list")
      expect_equal(
        diff(axis$values),
        rep(diff(range(axis$values)) / 29, 29),
        tolerance = 1e-10
      )
    }
  }
  for (fit in list(
    bayesnec_group_unequal,
    bayesnec_joint_shifted,
    bayesnec_hurdle_log
  )) {
    expect_error(
      toxval_predict(fit, x_range = c(0.7, 2)),
      "must start at the control"
    )
  }
  group <- toxval_predict(
    bayesnec_group_log,
    resolution = 30,
    extrapolate = c(0.01, 3)
  )
  expect_true(all(vapply(
    group$x_vec,
    function(grid) !is.null(attr(grid, "fitted_axis")),
    logical(1)
  )))
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    expect_s3_class(
      suppressWarnings(nsec(
        bayesnec_group_log,
        resolution = 30,
        pool = pool,
        extrapolate = c(0.01, 3)
      )),
      "toxval"
    )
  }
  for (pool in c("mixture", "mean_estimate")) {
    result <- suppressWarnings(nsec(
      bayesnec_group_log,
      resolution = 30,
      pool = pool,
      x_control = "shared",
      extrapolate = c(0.01, 3),
      draws = TRUE
    ))
    values <- result$draws[[which(
      result$direction == "decreasing"
    )]]$value.draw
    expect_equal(sum(values == -Inf), if (pool == "mixture") 1 else 2)
    expect_false(any(is.finite(values) & abs(values - 0.05) < 1e-9))
  }
})

test_that("grouped model sets retain component references", {
  fit <- bayesnec_group_unequal
  model_set <- bayesnec_manec_example
  fit$fits <- list(a = model_set, b = model_set)
  fit$formula <- model_set$mod_fits[[1]]$bayesnecformula
  fit$family <- model_set$mod_fits[[1]]$fit$family
  data <- model_set$mod_fits[[1]]$fit$data
  fit$data <- rbind(
    transform(data, site = factor("a", levels = c("a", "b"))),
    transform(data, site = factor("b", levels = c("a", "b")))
  )
  fit$n <- c(nrow(data), nrow(data))
  pred <- toxval_predict(fit, resolution = 30)
  expect_true(is.list(pred$meta$draw_model))
  for (pool in c("none", "mean_estimate")) {
    expect_s3_class(
      suppressWarnings(ecx(fit, resolution = 30, pool = pool)),
      "toxval"
    )
    expect_s3_class(
      suppressWarnings(nsec(fit, resolution = 30, pool = pool)),
      "toxval"
    )
  }
})

test_that("positive count components use the exact truncated mean", {
  fit <- bayesnec_hurdle_log
  for (family in c("poisson", "negbinomial")) {
    changed <- fit
    attr(changed$growth$bayesnecformula, "bayesnec_internal_truncation") <- TRUE
    changed$growth$fit$family$family <- family
    growth <- toxval_predict(changed, resolution = 15, which = "growth")
    newdata <- bnec_grid(fit$growth, growth$x_vec)
    newdata$x <- as.numeric(growth$x_vec)
    mu <- brms::posterior_epred(fit$growth$fit, newdata = newdata, dpar = "mu")
    nonzero <- if (family == "poisson") {
      -expm1(-mu)
    } else {
      shape <- brms::posterior_epred(
        fit$growth$fit,
        newdata = newdata,
        dpar = "shape"
      )
      -expm1(-shape * log1p(mu / shape))
    }
    expect_equal(growth$curves[[1]], mu / nonzero, tolerance = 1e-12)
    combined <- toxval_predict(changed, resolution = 15)
    survival <- toxval_predict(changed, resolution = 15, which = "survival")
    expect_equal(
      combined$curves[[1]],
      growth$curves[[1]] * survival$curves[[1]],
      tolerance = 1e-12
    )
  }
})

test_that("two-part dpar names select only their family's blocks", {
  expect_identical(bnec_zero_dpar("hurdle_gamma"), "hu")
  expect_identical(bnec_zero_dpar("zero_inflated_beta"), "zi")
  expect_identical(bnec_zero_dpar("zero_inflated_poisson"), "zi")
  fit <- bayesnec_joint_hurdle_gamma
  expect_error(toxval_predict(fit, dpar = "zi"), "'hu'.*hurdle")
  positive <- toxval_predict(fit, resolution = 30, dpar = "mu")
  survival <- toxval_predict(fit, resolution = 30, dpar = "hu")
  combined <- toxval_predict(fit, resolution = 30)
  expect_equal(
    combined$curves[[1]],
    positive$curves[[1]] * survival$curves[[1]],
    tolerance = 1e-12
  )
  expect_false(isTRUE(all.equal(positive$curves[[1]], survival$curves[[1]])))
})

test_that("a spanning two-part fit passes dpar to each observed level", {
  fit <- bayesnec_ogl_identity
  fit$fit$family$family <- "hurdle_gamma"
  testthat::local_mocked_bindings(
    predict_bnec_observed = function(..., dpar) dpar,
    .package = "toxval"
  )
  expect_identical(toxval_predict(fit, dpar = "hu"), "hu")
})

test_that("weighted pools use fitted observation counts", {
  group <- bayesnec_group_unequal
  group$n <- c(15, 45)
  group$data <- rbind(
    group$data,
    group$data[group$data$site == "b", , drop = FALSE],
    group$data[group$data$site == "b", , drop = FALSE]
  )
  joint <- bayesnec_joint_shifted
  joint$data <- rbind(
    joint$data,
    joint$data[joint$data$site == "b", , drop = FALSE],
    joint$data[joint$data$site == "b", , drop = FALSE]
  )
  for (fit in list(group, joint)) {
    pred <- suppressWarnings(toxval_predict(
      fit,
      resolution = 30,
      x_control = "shared"
    ))
    counts <- pool_group_counts(fit, pred)
    expect_equal(unname(counts), c(15, 45))
    expect_equal(mixture_counts(counts, 40), c(10L, 30L))
    common <- suppressWarnings(common_mean_prediction(
      fit,
      pred,
      NULL,
      NULL,
      30,
      FALSE
    ))
    pooled <- pool_mean_curve(common, counts)
    expect_equal(
      pooled$curves[[1L]],
      (common$curves[[1L]] * 15 + common$curves[[2L]] * 45) / 60,
      tolerance = 1e-12
    )
  }
})


test_that("mean curves use the common fitted range and report its limiting level", {
  fit <- bayesnec_group_unequal
  pred <- toxval_predict(fit, resolution = 30)
  mean_pred <- suppressWarnings(common_mean_prediction(
    fit,
    pred,
    NULL,
    NULL,
    30,
    FALSE
  ))
  equal_controls <- fit
  equal_controls$fits$b <- equal_controls$fits$a
  extended <- suppressWarnings(toxval_predict(
    equal_controls,
    resolution = 30,
    x_range = c(0, 3)
  ))
  mean_extended <- suppressWarnings(common_mean_prediction(
    equal_controls,
    extended,
    NULL,
    NULL,
    30,
    FALSE
  ))
  shared <- suppressWarnings(toxval_predict(
    fit,
    resolution = 30,
    x_control = 0,
    x_range = c(0, 3)
  ))
  mean_shared <- suppressWarnings(common_mean_prediction(
    fit,
    shared,
    NULL,
    NULL,
    30,
    FALSE,
    x_control = 0
  ))
  tested_upper <- min(vapply(
    fit$fits,
    function(level) {
      max(level$fit$data$x)
    },
    numeric(1)
  ))
  expect_equal(max(mean_extended$x_vec[[1L]]), tested_upper)
  expect_equal(max(mean_shared$x_vec[[1L]]), 3)
  starts <- vapply(pred$x_vec, `[`, numeric(1), 1L)
  expect_identical(
    mean_pred$meta$mean_curve_lower_groups,
    as.character(pred$keys$group)[starts == max(starts)]
  )
  warnings <- character()
  withCallingHandlers(
    common_mean_prediction(fit, shared, NULL, NULL, 30, FALSE, x_control = 0),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("No observation at the shared control", warnings)))
})


test_that("joint relative asymptotes include zero inflation", {
  fit <- bayesnec_joint_zip
  pred <- suppressWarnings(toxval_predict(
    fit,
    resolution = 30,
    x_range = c(0.05, 200),
    x_control = 0.05
  ))
  for (i in seq_along(pred$curves)) {
    lower <- pred$asymptote[[i]]$decreasing
    expect_true(all(is.finite(lower)))
    expect_gt(stats::median(lower), 0)
    expect_equal(
      lower,
      pred$curves[[i]][, ncol(pred$curves[[i]])],
      tolerance = 1e-4
    )
  }
  relative <- suppressWarnings(ecx(fit, type = "relative", resolution = 30))
  expect_true(any(is.finite(relative$estimate)))
})


test_that("composed prediction metadata is checked before estimation", {
  pred <- toxval_predict(bayesnec_group_unequal, resolution = 12)
  bad <- pred
  bad$meta$draw_lengths <- c(1, 1)
  expect_error(validate_toxval_pred(bad), "draw_lengths")
  bad <- pred
  bad$meta$mixture_seed <- 1.5
  expect_error(validate_toxval_pred(bad), "mixture_seed")
  bad <- pred
  bad$meta$full_parts[[1]]$curves[[1]] <- matrix(0, 1, 2)
  expect_error(validate_toxval_pred(bad), "full_parts")
  bad <- toxval_predict(bayesnec_hurdle_log, resolution = 12)
  bad$meta$component <- "missing"
  expect_error(validate_toxval_pred(bad), "component")
  bad$meta$component <- "combined"
  bad$meta$relative_unavailable <- NA
  expect_error(validate_toxval_pred(bad), "relative_unavailable")
  bad <- pred
  bad$meta$mean_curve_lower <- NA
  expect_error(validate_toxval_pred(bad), "mean_curve_lower")
  bad$meta$mean_curve_lower <- TRUE
  bad$meta$mean_curve_lower_groups <- c("a", "a")
  expect_error(validate_toxval_pred(bad), "mean_curve_lower_groups")
})


test_that("hurdle refusals and outside controls have one clear message", {
  warnings <- character()
  withCallingHandlers(
    toxval_predict(bayesnec_hurdle_log, resolution = 10, x_control = 0.01),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  expect_match(warnings, "outside the range of the data")
  warning_count <- 0L
  expect_error(
    withCallingHandlers(
      ecx(bayesnec_joint_hurdle_gamma, type = "relative"),
      warning = function(w) warning_count <<- warning_count + 1L
    ),
    "dpar"
  )
  expect_error(
    withCallingHandlers(
      nsec(bayesnec_joint_hurdle_gamma, type = "relative"),
      warning = function(w) warning_count <<- warning_count + 1L
    ),
    "dpar"
  )
  expect_identical(warning_count, 0L)
})


test_that("hurdle controls are predicted at the control row", {
  testthat::local_mocked_bindings(
    bnec_hurdle_part = function(fit, newdata, re_formula) {
      values <- newdata$x + if (nrow(newdata) == 1L) 0.25 else 0
      matrix(rep(values, each = 2L), nrow = 2L)
    },
    .package = "toxval"
  )
  pred <- toxval_predict(
    bayesnec_hurdle_log,
    resolution = 10,
    which = "growth"
  )
  expect_equal(pred$control[[1L]], pred$curves[[1L]][, 1L] + 0.25)
})
