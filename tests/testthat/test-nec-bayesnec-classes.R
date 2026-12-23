testthat::skip_if_not_installed("bayesnec")

parameter_draws <- function(fit, name = "b_nec_Intercept") {
  as.numeric(brms::as_draws_df(fit$fit, variable = name)[[name]])
}

test_that("two-part thresholds align with both blocks and each selected block", {
  fit <- bayesnec_two_part_nec
  mu <- parameter_draws(fit)
  hu <- parameter_draws(fit, "b_hunec_Intercept")
  pred <- toxval_predict(fit, resolution = 30)
  expect_identical(pred$threshold[[1]], pmin(mu, hu))
  expect_identical(nec(pred)$nec_share, 1)
  for (block in c("mu", "hu")) {
    result <- nec(fit, dpar = block, resolution = 30, draws = TRUE)
    expect_identical(
      result$draws[[1]]$value.draw,
      if (block == "mu") mu else hu
    )
  }
  pred$threshold <- NULL
  expect_error(nec(pred), "recreate the prediction")
})

test_that("smooth two-part fits and smooth selected blocks require nsec", {
  fit <- bayesnec_joint_hurdle_gamma
  error <- "no supported threshold.*use `nsec"
  expect_error(nec(fit, resolution = 30), error)
  for (block in c("mu", "hu")) {
    expect_error(nec(fit, dpar = block, resolution = 30), error)
  }
  smooth <- toxval_predict(fit, resolution = 30)
  expect_null(smooth$threshold)
  expect_error(nec(smooth), error)
  # One threshold makes the combined curve eligible for the NSEC fallback.
  fit$fit$formula$pforms$nec <- stats::as.formula("nec ~ 1")
  smooth$threshold <- bnec_threshold(fit, fit$fit$data, smooth$x_vec, NA)
  expect_true(all(is.na(smooth$threshold[[1]])))
  expect_identical(nec(smooth)$metric, "nsec")
})

test_that("a decreasing fitted predictor reverses the recorded thresholds", {
  fit <- bayesnec_two_part_nec
  fit$bayesnecformula[[3]] <- quote(crf(I(2 - x), model = "nec4param"))
  grid <- bnec_level_grid(fit, seq(0, 2, length.out = 20), "x", FALSE)
  threshold <- bnec_threshold(fit, fit$fit$data, grid, NA)
  expected <- pmax(
    2 - parameter_draws(fit),
    2 - parameter_draws(fit, "b_hunec_Intercept")
  )
  expect_equal(threshold[[1]], expected, tolerance = 1e-14)
  pred <- compute_pred(list(rbind(c(1, 2, 3, 3), c(1, 2, 2, 2))), 0:3)
  attr(pred$x_vec, "fitted_axis") <- list(
    reversed = TRUE,
    values = 0:3,
    inverse = identity
  )
  pred$threshold <- list(c(2, 1))
  expect_identical(nec(pred)$nec_share, 1)
})

test_that("a decreasing predictor censors thresholds below the recorded grid", {
  fit <- bayesnec_two_part_nec
  fit$bayesnecformula[[3]] <- quote(crf(I(2 - x), model = "nec4param"))
  grid <- bnec_level_grid(fit, seq(1.9, 2, length.out = 20), "x", FALSE)
  threshold <- bnec_threshold(fit, fit$fit$data, grid, NA)
  expected <- pmin(
    parameter_draws(fit),
    parameter_draws(fit, "b_hunec_Intercept")
  )
  expect_true(any(expected > 0.1))
  expect_identical(
    threshold[[1]][expected > 0.1],
    rep(-Inf, sum(expected > 0.1))
  )
  pred <- new_toxval_pred(
    list(matrix(1, 3, length(grid))),
    x_vec = grid,
    threshold = list(c(-Inf, 1.8, 1.95))
  )
  expect_warning(result <- nec(pred, draws = TRUE), "lower grid bound")
  expect_identical(result$draws[[1]]$value.draw, c(-Inf, -Inf, 1.95))
  expect_equal(result$estimate, 1.9)
  expect_equal(result$censored, 2 / 3)
  expect_warning(
    reversed <- nec(pred, draws = TRUE, xform = function(x) -x),
    "lower grid bound"
  )
  expect_identical(reversed$draws[[1]]$value.draw, c(Inf, Inf, -1.95))
  expect_equal(reversed$estimate, -1.9)
})

test_that("grouped and joint levels use their own parameter and name the smooth level", {
  for (fit in list(bayesnec_group_nec, bayesnec_joint_nec)) {
    pred <- toxval_predict(fit, resolution = 30)
    expected <- if (inherits(fit, "bayesnecgroupfit")) {
      parameter_draws(fit$fits$a)
    } else {
      parameter_draws(fit, "b_necaLv1_Intercept")
    }
    expect_identical(
      pred$threshold,
      list(expected, rep(NA_real_, length(expected)))
    )
    expect_message(result <- nec(pred, draws = TRUE), "smooth levels b")
    expect_identical(result$draws[[1]]$value.draw, expected)
    expect_true(all(is.na(result$draws[[2]]$value.draw)))
    expect_true(is.na(result$estimate[2]))
    expect_identical(as.character(result$group), c("a", "b"))
  }
})

test_that("each grouped model set keeps all its selected draws", {
  fit <- bayesnec_group_nec
  fit$fits$b <- bayesnec_manec_example
  result <- nec(fit, draws = TRUE, resolution = 30)
  single <- nec(fit$fits$b, draws = TRUE, resolution = 30)
  expect_match(
    pillar::tbl_sum(result)[["Settings"]],
    "40 to 100 posterior draws per level"
  )
  expect_identical(result$draws[[2]], single$draws[[1]])
  expect_identical(result$nec_share[2], single$nec_share)
  expect_identical(result$draws[[1]]$value.draw, parameter_draws(fit$fits$a))
})

test_that("observed curves in a group remain separate", {
  fit <- bayesnec_group_plates
  fit$fits$a <- bayesnec_hurdle_plates$survival
  expect_message(
    expect_message(result <- nec(fit, resolution = 20), "plate=p4"),
    "smooth levels"
  )
  expect_equal(nrow(result), 6)
  expect_true(all(is.finite(result$estimate[1:3])))
  expect_true(all(is.na(result$estimate[4:6])))
})

test_that("hurdle components and their minimum use aligned draws", {
  fit <- bayesnec_hurdle_nec
  for (part in c("growth", "survival")) {
    pred <- toxval_predict(fit, which = part, resolution = 20)
    expected <- parameter_draws(fit[[part]])
    expect_identical(pred$threshold[[1]], expected)
    expect_identical(nec(pred, draws = TRUE)$draws[[1]]$value.draw, expected)
  }
  result <- nec(fit, resolution = 20, draws = TRUE, xform = function(x) -x)
  expect_identical(
    result$draws[[1]]$value.draw,
    -pmin(parameter_draws(fit$growth), parameter_draws(fit$survival))
  )
  expect_identical(result$nec_share, 1)
  expect_true(is.na(result$reference))
})

test_that("a hurdle pair uses the growth mixture in index order up to the shorter posterior", {
  fit <- bayesnec_hurdle_nec
  fit$growth <- bayesnec_manec_example
  fit$growth$w_draw_index <- list(nec4param = 100:81, ecx4param = 1:80)
  pred <- toxval_predict(fit, which = "growth", resolution = 30)
  partial <- unclass(pred)
  partial$meta$resolution <- NULL
  rebuilt <- do.call(new_toxval_pred, partial)
  expect_identical(rebuilt$meta$nec_set, pred$meta$nec_set)
  partial$meta$nec_set$draw_model <- "nec4param"
  expect_error(do.call(new_toxval_pred, partial), "draw_model")
  g <- suppressWarnings(nec(pred, draws = TRUE))$draws[[1]]$value.draw
  s <- parameter_draws(fit$survival)
  idx <- seq_along(s)
  expect_message(
    result <- nec(fit, resolution = 30, draws = TRUE),
    "approximate"
  )
  expect_identical(result$draws[[1]]$value.draw, pmin(g[idx], s))
  expect_identical(result$nec_share, mean(idx <= 20 | s <= g[idx]))
})

test_that("a hurdle minimum ranks censored draws on the fitted scale", {
  for (reversed in c(FALSE, TRUE)) {
    pair <- nec_pair(
      c(Inf, 3, Inf, 2, NA),
      c(2, Inf, Inf, 3, 1),
      c(TRUE, FALSE, TRUE, FALSE, NA),
      c(FALSE, TRUE, TRUE, TRUE, TRUE),
      reversed
    )
    if (reversed) {
      expect_identical(pair$value, c(Inf, Inf, Inf, 3, NA))
      expect_identical(pair$used, c(TRUE, TRUE, TRUE, TRUE, NA))
      expect_identical(nec_pair(-Inf, 1.2, TRUE, FALSE, TRUE)$value, 1.2)
    } else {
      expect_identical(pair$value, c(2, 3, Inf, 2, NA))
      expect_identical(pair$used, c(FALSE, FALSE, TRUE, FALSE, NA))
    }
  }
  expect_warning(
    result <- nec(
      bayesnec_hurdle_nec,
      x_range = c(0, 0.2),
      draws = TRUE,
      resolution = 20
    ),
    "censored"
  )
  expect_identical(result$censored, 1)
  expect_true(all(is.infinite(result$draws[[1]]$value.draw)))
})

test_that("NEC draws match the pinned bayesnec references by level", {
  cases <- readRDS(test_path("fixtures", "bayesnec_nec_reference_draws.rds"))
  for (name in names(cases)) {
    case <- cases[[name]]
    estimator <- if (name == "bayesnec_joint_hurdle_gamma") nsec else nec
    result <- suppressMessages(estimator(
      get(name),
      draws = TRUE,
      resolution = case$resolution
    ))
    if (name == "bayesnec_joint_hurdle_gamma") {
      result <- result[result$direction == "decreasing", ]
    }
    if (name == "bayesnec_hurdle_mixed") {
      expect_identical(result$nec_share, 22 / 40)
      expect_identical(result$metric, "n(s)ec")
    }
    expect_length(result$draws, length(case$draws))
    for (i in seq_along(case$draws)) {
      a <- result$draws[[i]]$value.draw
      b <- case$draws[[i]]
      expect_identical(is.finite(a), is.finite(b), info = name)
      expect_identical(a[!is.finite(a)], b[!is.finite(b)], info = name)
      expect_equal(a, b, tolerance = 1e-14, info = name)
    }
    if (name == "bayesnec_hurdle_plates") {
      expect_identical(result$nec_share, c(3, 1, 3) / 60)
      expect_identical(result$metric, rep("n(s)ec", 3))
    }
  }
})

test_that("numerical inversion preserves thresholds beyond either grid limit", {
  fit <- bayesnec_two_part_nec
  fit$bayesnecformula[[3]] <- quote(crf(I(1 * x), model = "nec4param"))
  for (lower in c(FALSE, TRUE)) {
    limits <- if (lower) c(1, 2) else c(0, 0.2)
    grid <- bnec_level_grid(
      fit,
      seq(limits[1], limits[2], length.out = 20),
      "x",
      FALSE
    )
    threshold <- bnec_threshold(fit, fit$fit$data, grid, NA)
    bound <- if (lower) -Inf else Inf
    expect_identical(threshold[[1]], rep(bound, 50))
    pred <- new_toxval_pred(
      list(matrix(1, 50, length(grid))),
      x_vec = grid,
      threshold = threshold
    )
    expect_warning(result <- nec(pred, draws = TRUE), "censored")
    expect_identical(result$draws[[1]]$value.draw, rep(bound, 50))
    expect_identical(result$nec_share, 1)
    expect_identical(result$censored, 1)
    expect_equal(result$estimate, if (lower) 1 else 0.2)
  }
})

test_that("a grouped two-part level with one threshold uses its combined NSEC", {
  fit <- bayesnec_joint_hurdle_gamma
  smooth <- toxval_predict(fit, resolution = 30)
  one <- smooth
  fit$fit$formula$pforms$hunec <- stats::as.formula("hunec ~ 1")
  one$threshold <- bnec_threshold(fit, fit$fit$data, one$x_vec, NA)
  pred <- assemble_bnec_levels(
    bayesnec_group_nec,
    list(one, smooth),
    "x",
    fit$fit$family$family
  )
  expect_identical(pred$meta$smooth_levels, c(FALSE, TRUE))
  expect_message(result <- nec(pred, draws = TRUE), "smooth levels b")
  expect_identical(result$metric, c("nsec", "nec"))
  expect_identical(result$draws[[1]], nec(one, draws = TRUE)$draws[[1]])
  expect_true(is.na(result$estimate[2]))
  pred$meta$smooth_levels <- TRUE
  expect_error(validate_toxval_pred(pred), "smooth_levels")
})

test_that("a hurdle model set with observed levels cannot give a single NEC", {
  fit <- bayesnec_hurdle_nec
  fit$survival <- bayesnec_ogl_manec
  error <- "Observed-level bayesnec model sets"
  pred <- toxval_predict(fit, which = "survival", resolution = 30)
  expect_error(nec(pred), error)
  expect_error(nec(fit, which = "survival", resolution = 30), error)
  expect_error(nec(fit, resolution = 30), error)

  fit$growth <- bayesnec_hurdle_plates$growth
  fit$survival$mod_fits[[1]]$fit <- bayesnec_hurdle_plates$survival$fit
  growth <- toxval_predict(fit, which = "growth", resolution = 30)
  expect_error(nec(growth), error)
  expect_error(nec(fit, which = "growth", resolution = 30), error)
})
