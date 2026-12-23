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
  expect_identical(result$metric, "nec")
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
  expect_null(brms_threshold(
    fit,
    responses = brms_responses(nsec_multi_model_2)
  ))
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

test_that("single fits without a threshold are refused", {
  skip_if_not_installed("drc")
  fit <- drc::drm(y ~ x, data = bayesnec_nec_data, fct = drc::LL.4())
  expect_null(toxval_predict(fit, n_boot = 20, seed = 42)$threshold)
  expect_error(nec(fit, n_boot = 20, seed = 42), "use `nsec\\(\\)`")
  expect_error(nec(brms_model_1, x_var = "x"), "use `nsec\\(\\)`")
  expect_error(
    nec(compute_pred(list(matrix(1:8, nrow = 2)), 0:3)),
    "use `nsec\\(\\)`"
  )
})

test_that("smooth grouped and joint fits refuse NEC but a hurdle uses NSECs", {
  skip_if_not_installed("bayesnec")
  for (fit in list(bayesnec_group_log, bayesnec_joint_log)) {
    expect_error(nec(fit, resolution = 20), "Every level.*smooth")
  }
  expect_message(
    result <- nec(bayesnec_hurdle_log, resolution = 30),
    "approximate"
  )
  expect_identical(result$metric, "nsec")
})

test_that("composed predictions explain a missing threshold or component", {
  pred <- compute_pred(
    list(rbind(c(1, 1, 0))),
    0:2,
    source_class = "bayesnecgroupfit"
  )
  expect_error(nec(pred), "Recreate the prediction")
  skip_if_not_installed("bayesnec")
  product <- toxval_predict(bayesnec_hurdle_nec, resolution = 20)
  expect_error(nec(product), "on the fit.*growth.*survival")
})

test_that("a bayesnec set uses the aligned threshold and component NSEC", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_manec_example
  fit$w_draw_index <- list(nec4param = 100:18, ecx4param = 1:17)
  parameter <- brms::as_draws_df(
    fit$mod_fits$nec4param$fit,
    variable = "b_nec_Intercept"
  )$b_nec_Intercept
  expected <- unname(parameter[fit$w_draw_index$nec4param])
  pred <- toxval_predict(fit, resolution = 50)
  expect_identical(pred$threshold[[1]], c(expected, rep(NA_real_, 17)))
  result <- nec(pred, draws = TRUE)
  expect_identical(result$anchor, "component")
  expect_identical(result$nec_share, 83 / 100)
  expect_identical(result$draws[[1]]$value.draw[1:83], expected)
  nsec_result <- nsec(pred, anchor = "component", draws = TRUE)
  nsec_result <- nsec_result[nsec_result$direction == result$direction, ]
  smooth <- pred$meta$draw_model == "ecx4param"
  expect_equal(
    result$draws[[1]]$value.draw[smooth],
    nsec_result$draws[[1]]$value.draw[smooth]
  )
  expect_error(nec(pred, anchor = "model"), "component anchor")
  expect_error(nec(bayesnec_manec_example, seed = 1), "seed.*drc")
})

test_that("a drc set mixes NEC and NSEC with component controls", {
  skip_if_not_installed("drc")
  data <- bayesnec_nec_data[seq(1, nrow(bayesnec_nec_data), by = 2), ]
  fits <- list(
    logistic = drc::drm(y ~ x, data = data, fct = drc::LL.4()),
    weibull = drc::drm(y ~ x, data = data, fct = drc::W1.4()),
    threshold = drc::drm(y ~ x, data = data, fct = drc::NEC.3())
  )
  pred <- toxval_predict(fits, n_boot = 1000, seed = 42)
  source <- pred$meta$draw_model
  expect_true(all(is.na(pred$threshold[[1]][source != "threshold"])))
  expect_true(all(is.finite(pred$threshold[[1]][source == "threshold"])))
  bootstrap <- withr::with_seed(
    42,
    lapply(fits, function(fit) {
      toxval:::boot_parms(
        fit,
        1000,
        log_scale = toxval:::drc_log_parms(fit)
      )
    })
  )
  n_threshold <- sum(source == "threshold")
  expected_e <- unname(bootstrap$threshold[
    seq_len(n_threshold),
    "e:(Intercept)"
  ])
  expect_identical(n_threshold, 266L)
  expect_identical(pred$threshold[[1]][source == "threshold"], expected_e)
  expect_identical(
    pred$curves[[1]][source == "threshold", ],
    toxval:::drc_eval_curve(
      fits$threshold,
      pred$x_vec,
      bootstrap$threshold[seq_len(n_threshold), , drop = FALSE]
    )
  )
  result <- nec(pred, draws = TRUE)
  expect_identical(result$anchor, "component")
  expect_identical(result$nec_share, 266 / 1000)
  expect_identical(result$metric, "n(s)ec")
  expect_identical(
    result$draws[[1]]$value.draw[source == "threshold"],
    expected_e
  )
  smooth <- source != "threshold"
  nsec_result <- nsec(pred, anchor = "component", draws = TRUE)
  nsec_result <- nsec_result[nsec_result$direction == result$direction, ]
  expect_equal(
    result$draws[[1]]$value.draw[smooth],
    nsec_result$draws[[1]]$value.draw[smooth]
  )
  expect_error(nec(fits, anchor = "model"), "component anchor")
  expect_equal(
    nec(fits, n_boot = 1000, seed = 42)$estimate,
    result$estimate
  )
})

set_nec_prediction <- function(n_down, n_up, n_horm) {
  x <- seq(0, 10, by = 0.5)
  down <- matrix(
    rep(ifelse(x <= 4, 1, 1 - 0.8 * (x - 4) / 6), each = n_down),
    nrow = n_down
  )
  up <- matrix(rep(1 + x / 10, each = n_up), nrow = n_up)
  horm <- matrix(
    rep(
      ifelse(x <= 4, 1 + 0.3 * x / 4, 1.3 - 1.1 * (x - 4) / 6),
      each = n_horm
    ),
    nrow = n_horm
  )
  curves <- do.call(
    rbind,
    Filter(function(m) nrow(m) > 0, list(down, up, horm))
  )
  model <- c(
    rep("necdown", n_down),
    rep("ecxup", n_up),
    rep("hormesis", n_horm)
  )
  control <- Filter(
    length,
    list(
      necdown = if (n_down) down[, 1],
      ecxup = if (n_up) up[, 1],
      hormesis = if (n_horm) horm[, 1]
    )
  )
  pred <- compute_pred(list(curves), x, source_class = "drc_set")
  pred$threshold <- list(c(
    rep(4, n_down),
    rep(NA_real_, n_up),
    rep(4, n_horm)
  ))
  pred$meta$draw_model <- model
  pred$meta$model_control <- list(control)
  pred$meta$model_weights <- c(
    necdown = n_down,
    ecxup = n_up,
    hormesis = n_horm
  ) /
    nrow(curves)
  toxval:::validate_toxval_pred(pred)
  pred
}

test_that("a named significance probability preserves component references", {
  pred <- set_nec_prediction(3, 4, 0)
  expect_identical(
    nec(pred, sig_val = c(p = 0.05), draws = TRUE),
    nec(pred, sig_val = 0.05, draws = TRUE)
  )
})

test_that("a model set uses NSEC where a threshold curve rises early", {
  pred <- set_nec_prediction(6, 0, 5)
  result <- suppressWarnings(nec(pred, draws = TRUE))
  fallback <- suppressWarnings(nsec(pred, anchor = "component", draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 6 / 11)
  expect_identical(result$draws[[1]]$value.draw[1:6], rep(4, 6))
  expect_equal(
    result$draws[[1]]$value.draw[7:11],
    fallback$draws[[1]]$value.draw[7:11]
  )
  expect_equal(
    unique(result$draws[[1]]$value.draw[7:11]),
    5.636364,
    tolerance = 1e-6
  )
})

test_that("set direction includes smooth equations with opposing effects", {
  increasing <- nec(set_nec_prediction(5, 7, 0))
  decreasing <- suppressWarnings(nec(set_nec_prediction(6, 5, 0)))
  expect_identical(increasing$direction, "increasing")
  expect_equal(
    c(increasing$estimate, increasing$conf.low, increasing$conf.high),
    c(0, 0, 4)
  )
  expect_identical(increasing$censored, 0)
  expect_identical(increasing$nec_share, 5 / 12)
  expect_identical(decreasing$direction, "decreasing")
  expect_identical(decreasing$censored, 5 / 11)
})

test_that("sets label all threshold and all smooth realisations", {
  threshold <- nec(set_nec_prediction(6, 0, 0))
  smooth <- nec(set_nec_prediction(0, 7, 0))
  expect_identical(threshold$metric, "nec")
  expect_identical(threshold$nec_share, 1)
  expect_identical(smooth$metric, "nsec")
  expect_identical(smooth$nec_share, 0)
})

test_that("an infinite set threshold uses the NSEC, as a single fit does", {
  pred <- set_nec_prediction(6, 0, 0)
  pred$threshold[[1]][1] <- Inf
  result <- suppressWarnings(nec(pred, draws = TRUE))
  fallback <- suppressWarnings(nsec(pred, anchor = "component", draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_true(is.finite(fallback$draws[[1]]$value.draw[1]))
  expect_identical(
    result$draws[[1]]$value.draw[1],
    fallback$draws[[1]]$value.draw[1]
  )
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 5 / 6)
  expect_identical(result$censored, 0)

  single <- compute_pred(list(pred$curves[[1]][1, , drop = FALSE]), pred$x_vec)
  single$threshold <- list(Inf)
  single_result <- suppressWarnings(nec(single, draws = TRUE))
  expect_identical(single_result$metric, "nsec")
  expect_identical(
    single_result$draws[[1]]$value.draw,
    result$draws[[1]]$value.draw[1]
  )
})

test_that("only flat set curves use a threshold above the grid", {
  pred <- set_nec_prediction(6, 0, 0)
  pred$curves[[1]][2, ] <- 1
  pred$threshold[[1]][1:2] <- 11
  expect_warning(result <- nec(pred, draws = TRUE), "censored")
  fallback <- suppressWarnings(nsec(pred, anchor = "component", draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_true(is.finite(fallback$draws[[1]]$value.draw[1]))
  expect_identical(
    result$draws[[1]]$value.draw[1:2],
    c(fallback$draws[[1]]$value.draw[1], Inf)
  )
  expect_identical(result$metric, "n(s)ec")
  expect_identical(result$nec_share, 5 / 6)
  expect_identical(result$censored, 1 / 6)
})

test_that("a set's metric counts only included realisations", {
  pred <- set_nec_prediction(6, 0, 0)
  pred$threshold[[1]][1] <- Inf
  pred$control <- list(c(NA_real_, rep(1, 5)))
  result <- suppressWarnings(nec(pred, draws = TRUE))
  expect_identical(result$excluded, 1 / 6)
  expect_identical(result$metric, "nec")
  expect_identical(result$nec_share, 5 / 6)
  expect_true(is.na(result$draws[[1]]$value.draw[1]))
})

test_that("an undefined component reference excludes only NSEC draws", {
  pred <- set_nec_prediction(6, 1, 0)
  pred$meta$model_control[[1]]$ecxup <- NA_real_
  pred$meta$model_control[[1]]$necdown <- NA_real_
  pred$curves[[1]][1, ] <- 1
  pred$threshold[[1]][1] <- 11
  toxval:::validate_toxval_pred(pred)
  result <- suppressWarnings(nec(pred, draws = TRUE))
  expect_identical(result$excluded, 1 / 7)
  expect_identical(result$censored, 1 / 7)
  expect_identical(result$metric, "nec")
  expect_identical(result$nec_share, 6 / 7)
  expect_identical(result$draws[[1]]$value.draw, c(Inf, rep(4, 5), NA_real_))
})

test_that("a non-finite bayesnec threshold uses the curve's NSEC", {
  pred <- set_nec_prediction(6, 0, 0)
  pred$meta$source_class <- "bayesmanecfit"
  pred$threshold[[1]][1] <- NaN
  result <- nec(pred, draws = TRUE)
  fallback <- suppressWarnings(nsec(pred, anchor = "component", draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$nec_share, 5 / 6)
  expect_identical(
    result$draws[[1]]$value.draw[1],
    fallback$draws[[1]]$value.draw[1]
  )
})

test_that("single and set results give the component anchor", {
  single_pred <- compute_pred(list(rbind(c(1, 1, 0))), 0:2)
  single_pred$threshold <- list(1)
  single <- nec(single_pred, anchor = "component")
  set <- nec(set_nec_prediction(6, 0, 0))
  expect_identical(single$anchor, "component")
  expect_identical(set$anchor, "component")
  expect_identical(
    dplyr::bind_rows(tibble::as_tibble(single), tibble::as_tibble(set))$anchor,
    c("component", "component")
  )
  expect_error(nec(single_pred, anchor = "model"), "component anchor")
})

test_that("all-NA model-set thresholds print as absent", {
  skip_if_not_installed("bayesnec")
  pred <- toxval_predict(bayesnec_ogl_manec, resolution = 30)
  missing <- rep(NA_real_, pred$meta$n_realisation)
  expect_identical(pred$threshold, rep(list(missing), length(pred$curves)))
  expect_output(print(pred), "threshold:    none")
  expect_error(nec(pred), "Observed-level bayesnec model sets")
})

test_that("a set with no selected threshold draws gives an NSEC", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_manec_example
  fit$w_draw_index <- list(nec4param = integer(), ecx4param = 1:100)
  pred <- toxval_predict(fit, resolution = 50)
  expect_identical(pred$threshold, list(rep(NA_real_, 100)))
  expect_identical(nec(pred)$metric, "nsec")
})

test_that("a drc set refuses an NEC threshold with unknown position", {
  skip_if_not_installed("drc")
  data <- bayesnec_nec_data[seq(1, nrow(bayesnec_nec_data), by = 2), ]
  fits <- list(
    logistic = drc::drm(y ~ x, data = data, fct = drc::LL.4()),
    threshold = drc::drm(y ~ x, data = data, fct = drc::NEC.3())
  )
  environment(fits$threshold$fct$fct) <- new.env(
    parent = environment(fits$threshold$fct$fct)
  )
  pred <- toxval_predict(fits, n_boot = 50, seed = 42)
  expect_true(all(is.nan(pred$threshold[[1]][
    pred$meta$draw_model == "threshold"
  ])))
  expect_error(nec(pred), "could not be identified by position")
  expect_error(
    nec(fits, n_boot = 50, seed = 42),
    "could not be identified by position"
  )
})

test_that("a smooth bayesnec fit has no threshold parameter", {
  skip_if_not_installed("bayesnec")
  pred <- toxval_predict(bayesnec_ecx4param, resolution = 50)
  expect_null(pred$threshold)
  expect_error(nec(pred), "use `nsec\\(\\)`")
})

test_that("only flat curves use a threshold above the grid", {
  pred <- compute_pred(
    curves = list(rbind(c(10, 11, 8, 6), c(9, 9, 9, 9))),
    x_vec = 0:3
  )
  pred$threshold <- list(c(4, 4))
  expect_warning(result <- nec(pred, draws = TRUE), "censored")
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  expected <- fallback$draws[[which(
    fallback$direction == "decreasing"
  )]]$value.draw[1]
  expect_true(is.finite(expected))
  expect_equal(result$draws[[1]]$value.draw, c(expected, Inf))
  expect_equal(result$censored, 0.5)
  expect_equal(result$nec_share, 0.5)
})

test_that("a brms threshold cannot vary with concentration", {
  fit <- list(formula = list(pforms = list(nec = nec ~ log(x))))
  expect_null(brms_threshold(fit, x_var = "x", responses = list(names = NULL)))
})
