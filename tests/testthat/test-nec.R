test_that("a flat bayesnec threshold uses its aligned parameter draws", {
  skip_if_not_installed("bayesnec")
  pred <- toxval_predict(bayesnec_nec4param, resolution = 50)
  parameter <- unname(
    brms::as_draws_df(
      bayesnec_nec4param$fit,
      variable = "b_nec_Intercept"
    )$b_nec_Intercept
  )
  expect_identical(pred$threshold[[1]], parameter)

  result <- nec(pred, draws = TRUE)
  expect_identical(result$metric, "nec")
  expect_identical(result$nec_share, 1)
  expect_identical(result$draws[[1]]$value.draw, parameter)
  expect_equal(
    unlist(
      result[1, c("estimate", "conf.low", "conf.high")],
      use.names = FALSE
    ),
    as.numeric(stats::quantile(parameter, c(0.5, 0.025, 0.975)))
  )
  expect_identical(
    nec(bayesnec_nec4param, resolution = 50)$estimate,
    result$estimate
  )
})

test_that("a single brms threshold equals the quantiles of its nec draws", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_nec4param$fit
  pred <- toxval_predict(fit, x_var = "x", resolution = 50)
  parameter <- unname(
    brms::as_draws_df(fit, variable = "b_nec_Intercept")$b_nec_Intercept
  )
  expect_identical(pred$threshold[[1]], parameter)
  result <- nec(pred, draws = TRUE)
  expect_identical(result$metric, "nec")
  expect_identical(result$nec_share, 1)
  expect_equal(
    unlist(
      result[1, c("estimate", "conf.low", "conf.high")],
      use.names = FALSE
    ),
    as.numeric(stats::quantile(parameter, c(0.5, 0.025, 0.975)))
  )
  expect_identical(
    nec(fit, x_var = "x", resolution = 50)$estimate,
    result$estimate
  )
})

test_that("a hormetic bayesnec threshold takes the decreasing NSEC", {
  skip_if_not_installed("bayesnec")
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "bayesnec_lettuce_nechorme.rds"
  ))$fit
  pred <- toxval_predict(fit, resolution = 100)
  parameter <- brms::as_draws_df(
    fit$fit,
    variable = "b_nec_Intercept"
  )$b_nec_Intercept
  expect_equal(pred$threshold[[1]], exp(parameter) - 0.1)
  result <- nec(pred, draws = TRUE)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "nsec")
  expect_identical(result$nec_share, 0)
  expect_identical(result$draws[[1]]$value.draw, fallback$draws[[1]]$value.draw)
  expect_identical(result$estimate, fallback$estimate)
})

test_that("grouped brms thresholds include each population difference", {
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "brms_plate_grouped.rds"
  ))$fit
  pred <- toxval_predict(
    fit,
    x_var = "log_x",
    group_var = "plateRep",
    resolution = 50
  )
  posterior <- brms::as_draws_df(fit, variable = "^b_nec_", regex = TRUE)
  for (i in seq_along(pred$threshold)) {
    level <- as.character(pred$keys$group[i])
    expected <- posterior$b_nec_Intercept
    difference <- paste0("b_nec_plateRep", level)
    if (difference %in% names(posterior)) {
      expected <- expected + posterior[[difference]]
    }
    expect_identical(pred$threshold[[i]], unname(expected))
  }
  expect_true(all(nec(pred)$nec_share == 0))
})

test_that("a hormetic brms threshold uses its curve NSEC", {
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "brms_plate_single.rds"
  ))$fit
  pred <- toxval_predict(fit, x_var = "log_x", resolution = 50)
  result <- nec(pred, draws = TRUE, xform = exp)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE, xform = exp))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "nsec")
  expect_identical(result$nec_share, 0)
  expect_identical(result$draws[[1]]$value.draw, fallback$draws[[1]]$value.draw)
})

test_that("a drc NEC fit uses e from the same bootstrap vectors", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::NEC.3())
  parms <- toxval:::boot_parms(
    fit,
    50,
    42,
    log_scale = toxval:::drc_log_parms(fit)
  )
  pred <- toxval_predict(fit, n_boot = 50, seed = 42)
  expect_identical(pred$threshold[[1]], unname(parms[, "e:(Intercept)"]))
  expect_identical(
    pred$curves[[1]],
    toxval:::drc_eval_curve(fit, pred$x_vec, parms)
  )
  result <- nec(pred, draws = TRUE)
  expect_identical(result$nec_share, 1)
  expect_equal(result$estimate, unname(stats::median(parms[, "e:(Intercept)"])))
  expect_identical(result$draws[[1]]$value.draw, pred$threshold[[1]])
  expect_equal(
    unlist(
      result[1, c("estimate", "conf.low", "conf.high")],
      use.names = FALSE
    ),
    as.numeric(stats::quantile(parms[, "e:(Intercept)"], c(0.5, 0.025, 0.975)))
  )
  expect_identical(nec(fit, n_boot = 50, seed = 42)$estimate, result$estimate)
})

test_that("a fixed or renamed drc threshold remains aligned", {
  skip_if_not_installed("drc")
  fixed <- drc::drm(
    y ~ x,
    data = bayesnec_nec_data,
    fct = drc::NEC.4(fixed = c(NA, NA, NA, 2))
  )
  fixed_pred <- toxval_predict(fixed, n_boot = 20, seed = 42)
  expect_identical(fixed_pred$threshold[[1]], rep(2, 20))
  renamed <- drc::drm(
    y ~ x,
    data = bayesnec_nec_data,
    fct = drc::NEC.3(names = c("rate", "upper", "threshold"))
  )
  renamed_pred <- toxval_predict(renamed, n_boot = 20, seed = 42)
  parms <- toxval:::boot_parms(
    renamed,
    20,
    42,
    log_scale = toxval:::drc_log_parms(renamed)
  )
  expect_identical(
    renamed_pred$threshold[[1]],
    unname(parms[, "threshold:(Intercept)"])
  )
  for (names in list(c("b", "c", "d", "nec"), c("e", "c", "d", "nec"))) {
    fit <- drc::drm(
      y ~ x,
      data = bayesnec_nec_data,
      fct = drc::NEC.4(names = names)
    )
    pred <- toxval_predict(fit, n_boot = 20, seed = 42)
    parms <- toxval:::boot_parms(
      fit,
      20,
      42,
      log_scale = toxval:::drc_log_parms(fit)
    )
    expect_identical(pred$threshold[[1]], unname(parms[, "nec:(Intercept)"]))
    expect_equal(nec(pred)$estimate, stats::median(parms[, "nec:(Intercept)"]))
  }
})

test_that("a grouped drc NEC fit keeps each curve's e draws", {
  skip_if_not_installed("drc")
  data <- rbind(
    transform(bayesnec_nec_data, group = "A"),
    transform(bayesnec_nec_data, y = y * 0.95, group = "B")
  )
  fit <- drc::drm(y ~ x, curveid = group, data = data, fct = drc::NEC.3())
  pred <- toxval_predict(fit, group_var = "group", n_boot = 20, seed = 42)
  parms <- toxval:::boot_parms(
    fit,
    20,
    42,
    log_scale = toxval:::drc_log_parms(fit)
  )
  expect_equal(length(pred$threshold), 2)
  for (i in seq_along(pred$threshold)) {
    level <- as.character(pred$keys$group[i])
    expect_identical(pred$threshold[[i]], unname(parms[, paste0("e:", level)]))
    expect_identical(nec(pred)$nec_share[i], 1)
  }
})

test_that("a mixed curve uses decreasing NSEC where the threshold is not flat", {
  pred <- compute_pred(
    curves = list(rbind(c(10, 10, 8, 6), c(10, 11, 9, 7), c(9, 9, 9, 9))),
    x_vec = 0:3
  )
  pred$threshold <- list(c(1.5, 1.5, 0.2))
  result <- nec(pred, draws = TRUE)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 2 / 3)
  expect_equal(result$draws[[1]]$value.draw[c(1, 3)], c(1.5, 0.2))
  expect_identical(
    result$draws[[1]]$value.draw[2],
    fallback$draws[[1]]$value.draw[2]
  )
})

test_that("a threshold at a grid point is checked for flatness there", {
  pred <- compute_pred(
    curves = list(rbind(c(10, 9, 8, 7), c(10, 10, 8, 6))),
    x_vec = 0:3
  )
  pred$threshold <- list(c(1, 1.5))
  result <- nec(pred, draws = TRUE)
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 0.5)
  expect_identical(result$draws[[1]]$value.draw[2], 1.5)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(
    result$draws[[1]]$value.draw[1],
    fallback$draws[[1]]$value.draw[1]
  )
})

test_that("a parameter above the range is censored at the upper grid limit", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::NEC.4())
  pred <- toxval_predict(fit, n_boot = 1000, seed = 42)
  outside <- pred$threshold[[1]] > max(pred$x_vec)
  expect_equal(mean(outside), 0.414)
  expect_warning(result <- nec(pred, draws = TRUE), "censored")
  expect_true(result$censored >= mean(outside))
  expect_identical(result$conf.high, max(pred$x_vec))
  expect_true(all(is.infinite(result$draws[[1]]$value.draw[outside])))
})

test_that("an increasing drc NEC fit selects increasing NSEC", {
  skip_if_not_installed("drc")
  x <- rep(seq(0, 6, by = 0.5), each = 3)
  y <- 1 + 2 * (1 - exp(-0.8 * pmax(x - 1, 0))) + 0.001 * sin(seq_along(x))
  fit <- drc::drm(
    y ~ x,
    fct = drc::NEC.4(fixed = c(0.8, 3, 1, NA))
  )
  pred <- toxval_predict(fit, n_boot = 50, seed = 42)
  expect_identical(nec(pred)$direction, "increasing")
  pred$threshold[[1]][1] <- 2
  result <- nec(pred, draws = TRUE)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "increasing", ]
  expect_identical(result$direction, "increasing")
  expect_identical(
    result$draws[[1]]$value.draw[1],
    fallback$draws[[1]]$value.draw[1]
  )
})

test_that("a non-finite control excludes a finite threshold draw", {
  pred <- compute_pred(
    curves = list(rbind(c(10, 10, 8, 6), c(10, 10, 8, 6))),
    x_vec = 0:3
  )
  pred$threshold <- list(c(1.5, 1.5))
  pred$control <- list(c(NA_real_, 10))
  result <- suppressWarnings(nec(pred, draws = TRUE))
  expect_identical(result$excluded, 0.5)
  expect_identical(result$nec_share, 0.5)
  expect_true(is.na(result$draws[[1]]$value.draw[1]))
})

test_that("the stored nechorme fit has a mixed NEC and NSEC share", {
  skip_if_not_installed("bayesnec")
  pred <- toxval_predict(bnec_model_1)
  result <- suppressWarnings(nec(pred, draws = TRUE))
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  bayesnec_result <- suppressWarnings(bayesnec::nsec(bnec_model_1))
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 1 / 400)
  expect_equal(
    sum(
      result$draws[[1]]$value.draw != fallback$draws[[1]]$value.draw,
      na.rm = TRUE
    ),
    1
  )
  expect_identical(result$estimate, fallback$estimate)
  expect_equal(result$estimate, unname(bayesnec_result[1]))
  expect_match(
    paste(capture.output(print(result)), collapse = " "),
    "nec_share"
  )
})

test_that("multivariate threshold fits are refused", {
  fit <- nsec_multi_model_2
  fit$formula$forms[[1]]$pforms$nec <- stats::as.formula("nec ~ 1")
  expect_error(nec(fit, x_var = "dose"), "Multivariate threshold fits")
  pred <- toxval_predict(nsec_multi_model_2, x_var = "dose", resolution = 6)
  expect_error(nec(pred), "Multivariate fits")
})

test_that("non-finite predictions after the threshold do not change flatness", {
  pred <- compute_pred(
    curves = list(rbind(c(10, 10, NA, NA), c(11, 11, 9, 8))),
    x_vec = 0:3
  )
  pred$threshold <- list(c(1.5, 1.5))
  result <- nec(pred, draws = TRUE)
  expect_identical(result$metric, "nec")
  expect_identical(result$nec_share, 1)
  expect_identical(result$draws[[1]]$value.draw, c(1.5, 1.5))
})

test_that("fits without a threshold and model sets are refused", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::LL.4())
  expect_null(toxval_predict(fit, n_boot = 20, seed = 42)$threshold)
  expect_error(nec(fit, n_boot = 20, seed = 42), "use `nsec\\(\\)`")
  expect_error(nec(brms_model_1, x_var = "x"), "use `nsec\\(\\)`")
  expect_error(nec(list(fit)), "single fit only")
  expect_error(
    nec(compute_pred(list(matrix(1:8, nrow = 2)), 0:3)),
    "use `nsec\\(\\)`"
  )
})

test_that("bayesnec model sets and composed classes are reserved", {
  skip_if_not_installed("bayesnec")
  for (fit in list(
    bayesnec_manec_example,
    bayesnec_group_log,
    bayesnec_joint_log,
    bayesnec_hurdle_log
  )) {
    expect_error(nec(fit), "single fit only")
  }
})

test_that("a smooth bayesnec fit has no threshold parameter", {
  skip_if_not_installed("bayesnec")
  pred <- toxval_predict(bayesnec_ecx4param, resolution = 50)
  expect_null(pred$threshold)
  expect_error(nec(pred), "use `nsec\\(\\)`")
})
