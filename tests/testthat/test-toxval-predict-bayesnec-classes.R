testthat::skip_if_not_installed("bayesnec")

test_that("separate and joint levels retain their own controls and expected curves", {
  for (fit in list(bayesnec_group_unequal, bayesnec_joint_shifted)) {
    pred <- toxval_predict(fit, resolution = 30)
    expect_identical(as.numeric(pred$meta$x_control), c(0, 0.2))
    expect_identical(vapply(pred$x_vec, `[`, numeric(1), 1L), c(0, 0.2))
    expect_equal(vapply(pred$x_vec, max, numeric(1)), c(2, 2.2))
    expect_identical(as.character(pred$keys$group), c("a", "b"))
    expect_warning(
      shared <- toxval_predict(fit, resolution = 30, x_control = "shared"),
      "group\\(s\\): b"
    )
    expect_equal(as.numeric(shared$meta$x_control), c(0, 0))
    expect_warning(
      numbered <- toxval_predict(fit, resolution = 30, x_control = 0.1),
      "group\\(s\\): a, b"
    )
    expect_equal(as.numeric(numbered$meta$x_control), c(0.1, 0.1))
  }
})

test_that("separately fitted levels pair their shared draw indices", {
  expect_identical(
    vapply(
      bayesnec_group_unequal$fits,
      function(fit) brms::ndraws(fit$fit),
      numeric(1)
    ),
    c(a = 40, b = 32)
  )
  per_level <- suppressWarnings(ecx(
    bayesnec_group_unequal,
    resolution = 30,
    pool = "none",
    draws = TRUE
  ))
  a <- per_level$draws[[base::which(
    per_level$group == "a" & per_level$direction == "decreasing"
  )]]$value.draw
  b <- per_level$draws[[base::which(
    per_level$group == "b" & per_level$direction == "decreasing"
  )]]$value.draw
  expect_length(a, 40)
  expect_length(b, 32)
  contrast <- suppressWarnings(group_contrast(
    bayesnec_group_unequal,
    c("a", "b"),
    resolution = 30
  ))
  difference <- contrast$draws[[base::which(
    contrast$direction == "decreasing" & contrast$contrast == "difference"
  )]]$value.draw
  expect_equal(difference, a[seq_along(b)] - b)
})

test_that("each level extends from its own control", {
  for (fit in list(bayesnec_group_unequal, bayesnec_joint_shifted)) {
    pred <- suppressMessages(toxval_predict(
      fit,
      resolution = 20,
      extrapolate = c(-0.1, 3)
    ))
    expect_equal(vapply(pred$x_vec, `[`, numeric(1), 1L), c(0, 0.2))
    expect_equal(vapply(pred$x_vec, max, numeric(1)), c(3, 3))
    expect_equal(
      vapply(pred$meta$x_original_range, `[[`, numeric(1), 2L),
      c(2, 2.2)
    )
    messages <- character()
    pooled <- withCallingHandlers(
      suppressWarnings(ecx(
        fit,
        proportion = 0.1,
        resolution = 20,
        pool = "mean_curve",
        extrapolate = c(-0.1, 3)
      )),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_true(any(grepl("lower.*limit", messages)))
    expect_true(all(is.finite(pooled$estimate[
      pooled$direction == "decreasing"
    ])))
  }
})

test_that("the hurdle combined curve is the product of its components", {
  fit <- bayesnec_hurdle_log
  combined <- toxval_predict(fit, resolution = 30)
  growth <- toxval_predict(fit, resolution = 30, which = "growth")
  survival <- toxval_predict(fit, resolution = 30, which = "survival")
  expect_equal(
    combined$curves[[1]],
    growth$curves[[1]] * survival$curves[[1]],
    tolerance = 1e-12
  )
})

test_that("hurdle relative estimates and incorrect level names are refused", {
  expect_error(
    suppressWarnings(ecx(bayesnec_hurdle_log, type = "relative")),
    "unavailable for the selected hurdle curve"
  )
  expect_error(
    nsec(bayesnec_joint_hurdle_gamma, type = "relative"),
    "unavailable for the selected hurdle curve"
  )
  expect_error(
    toxval_predict(bayesnec_hurdle_log, which = "zero"),
    "should be one of"
  )
  expect_error(
    toxval_predict(bayesnec_group_unequal, group_var = "wrong"),
    "fitted grouping variable"
  )
  expect_error(
    toxval_predict(bayesnec_joint_shifted, group_var = "wrong"),
    "fitted grouping variable"
  )
})

test_that("new class predictions work with downstream presentation and exceedance", {
  for (fit in list(
    bayesnec_group_unequal,
    bayesnec_joint_shifted,
    bayesnec_hurdle_log,
    bayesnec_joint_hurdle_gamma
  )) {
    pred <- toxval_predict(fit, resolution = 20)
    expect_s3_class(
      suppressWarnings(exceedance(pred, threshold = 1, estimate = "ecx")),
      "toxval"
    )
    expect_s3_class(ggplot2::autoplot(pred), "ggplot")
    expect_output(print(pred), "toxval_pred")
    plot_file <- tempfile(fileext = ".pdf")
    grDevices::pdf(plot_file)
    expect_identical(plot(pred), pred)
    grDevices::dev.off()
    unlink(plot_file)
  }
})

test_that("a grouped level can retain its own observed levels", {
  fit <- bayesnec_group_unequal
  level <- bayesnec_ogl_identity
  fit$fits <- list(a = level, b = level)
  fit$formula <- level$bayesnecformula
  fit$family <- level$fit$family
  data <- level$fit$data
  fit$data <- rbind(
    transform(data, site = factor("a", levels = c("a", "b"))),
    transform(data, site = factor("b", levels = c("a", "b")))
  )
  fit$n <- c(nrow(data), nrow(data))
  pred <- suppressWarnings(toxval_predict(fit, resolution = 20))
  expect_identical(pred$meta$population_group, rep(c("a", "b"), each = 4))
  expect_identical(
    as.character(pred$keys$group),
    c(
      paste0("a: g=", letters[1:4]),
      paste0("b: g=", letters[1:4])
    )
  )
  expect_equal(pred$curves[[1]], pred$curves[[5]])
  pooled <- suppressWarnings(ecx(fit, resolution = 20, pool = "none"))
  expect_identical(unique(as.character(pooled$group)), c("a", "b"))
})

test_that("a joint level can retain its own observed levels", {
  fit <- bayesnec_joint_shifted
  level <- bayesnec_ogl_identity
  fit$fit <- level$fit
  fit$bayesnecformula <- level$bayesnecformula
  fit$models <- c(a = level$model, b = level$model)
  fit$family <- level$fit$family
  data <- level$fit$data
  fit$data <- rbind(
    transform(data, site = factor("a", levels = c("a", "b"))),
    transform(data, site = factor("b", levels = c("a", "b")))
  )
  pred <- toxval_predict(fit, resolution = 20)
  expect_identical(pred$meta$population_group, rep(c("a", "b"), each = 4))
  expect_identical(
    as.character(pred$keys$group),
    c(
      paste0("a: g=", letters[1:4]),
      paste0("b: g=", letters[1:4])
    )
  )
  expect_equal(pred$curves[[1]], pred$curves[[5]])
  pooled <- suppressWarnings(ecx(fit, resolution = 20, pool = "none"))
  expect_identical(unique(as.character(pooled$group)), c("a", "b"))
})
test_that("recorded reference metadata follows grouped prediction transforms", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_group_plates
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- c(0.05, 0.1)[i]
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  pred <- suppressWarnings(toxval_predict(fit, resolution = 30))
  expect_identical(
    toxval:::curve_meta(pred$meta, 2L)$sig_val,
    pred$meta$sig_val[2L]
  )
  expect_identical(
    pred$meta$sig_val,
    c(
      rep(0.05, sum(pred$meta$population_group == fit$levels[1])),
      rep(0.1, sum(pred$meta$population_group == fit$levels[2]))
    )
  )
  mixture <- toxval:::population_mixture_curves(pred)
  expect_identical(unname(mixture$meta$sig_val), c(0.05, 0.1))
  common <- suppressWarnings(toxval:::common_mean_prediction(
    fit,
    pred,
    NULL,
    NULL,
    30,
    FALSE
  ))
  expect_identical(common$meta$sig_val, pred$meta$sig_val)
  population <- toxval:::population_mixture_curves(common)
  pooled <- toxval:::pool_mean_curve(
    population,
    unname(population$meta$group_counts)
  )
  expect_null(pooled$meta$sig_val)
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- 0.05
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  equal <- suppressWarnings(toxval_predict(fit, resolution = 30))
  equal <- suppressWarnings(toxval:::common_mean_prediction(
    fit,
    equal,
    NULL,
    NULL,
    30,
    FALSE
  ))
  population <- toxval:::population_mixture_curves(equal)
  pooled <- toxval:::pool_mean_curve(
    population,
    unname(population$meta$group_counts)
  )
  expect_identical(pooled$meta$sig_val, 0.05)
  expect_true(all(suppressWarnings(nsec(pooled))$sig_val == 0.05))
})

test_that("assembled levels expand one reference per multi-curve part", {
  fit <- bayesnec_group_plates
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- c(0.05, 0.1)[i]
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  original <- toxval:::assemble_bnec_levels
  local_mocked_bindings(assemble_bnec_levels = function(
    object,
    parts,
    x_var,
    family
  ) {
    parts <- lapply(parts, function(part) {
      part$meta$sig_val <- part$meta$sig_val[[1L]]
      part
    })
    original(object, parts, x_var, family)
  })
  pred <- suppressWarnings(toxval_predict(fit, resolution = 20))
  expect_length(pred$meta$sig_val, length(pred$curves))
  expect_identical(
    pred$meta$sig_val,
    c(
      rep(0.05, sum(pred$meta$population_group == fit$levels[1L])),
      rep(0.1, sum(pred$meta$population_group == fit$levels[2L]))
    )
  )
})
