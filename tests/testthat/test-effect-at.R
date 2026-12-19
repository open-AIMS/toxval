test_that("effect_at direction keeps default rows and their draws across fit classes", {
  skip_if_not_installed("bayesnec")
  drc_fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  glm_fit <- stats::glm(
    rootl ~ conc,
    data = drc::ryegrass,
    family = gaussian()
  )
  cases <- list(
    list(object = brms_model_1, x = 0.9, x_var = "x"),
    list(object = drc_fit, x = 5, n_boot = 4, seed = 42),
    list(object = list(LL = drc_fit), x = 5, n_boot = 4, seed = 42),
    list(object = glm_fit, x = 5, x_var = "conc", n_boot = 4, seed = 42),
    list(object = bnec_model_1, x = 1),
    list(object = bayesnec_group_unequal, x = 1, pool = "mixture"),
    list(object = bayesnec_hurdle_log, x = 1),
    list(
      object = brms_observed_plate,
      x = 1,
      x_var = "x",
      group_var = "treatment"
    )
  )
  for (i in seq_along(cases)) {
    args <- c(cases[[i]], list(resolution = 12, draws = TRUE))
    full <- suppressWarnings(do.call(effect_at, args))
    one <- c("decreasing", "increasing")[(i - 1L) %% 2L + 1L]
    selected <- suppressWarnings(do.call(
      effect_at,
      c(args, list(direction = one))
    ))
    expect_identical(selected, full[full$direction == one, , drop = FALSE])
  }
})

test_that("effect_at returns the same default rows for either pair order", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  full <- effect_at(pred, x = 2, draws = TRUE)
  expect_identical(
    effect_at(
      pred,
      x = 2,
      direction = c("decreasing", "increasing"),
      draws = TRUE
    ),
    full
  )
  expect_identical(
    effect_at(
      pred,
      x = 2,
      direction = c("increasing", "decreasing"),
      draws = TRUE
    ),
    full
  )
  for (one in c("decreasing", "increasing")) {
    expect_identical(
      effect_at(pred, x = 2, direction = one, draws = TRUE),
      full[full$direction == one, , drop = FALSE]
    )
  }
})

test_that("effect_at direction rejects invalid selections", {
  pred <- compute_pred(list(rbind(10 - 0:4, 11 - 0:4)), 0:4)
  for (value in list(
    "sideways",
    c("decreasing", "decreasing"),
    NA_character_,
    character()
  )) {
    expect_error(
      effect_at(pred, x = 2, direction = value),
      "`direction`.*'decreasing'.*'increasing'"
    )
  }
})

test_that("effect_at direction omits asymptote warnings for a left-out row", {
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
  expect_no_warning(effect_at(
    pred,
    1,
    type = "relative",
    direction = "increasing"
  ))
  expect_warning(
    effect_at(pred, 1, type = "relative", direction = "decreasing"),
    "decreasing asymptote"
  )
})

test_that("effect_at keeps supplied order and model realisations", {
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  x <- c(5, 1, 5, 30)
  result <- effect_at(fit, x, n_boot = 12, seed = 42, draws = TRUE)
  expect_equal(result$x, rep(x, each = 2))
  expect_identical(result$draws[[1]], result$draws[[5]])
  pred <- toxval_predict(fit, n_boot = 12, seed = 42)
  control <- pred$curves[[1]][, 1]
  expected <- (control -
    drc_eval_curve(
      fit,
      5,
      boot_parms(fit, 12, seed = 42, log_scale = drc_log_parms(fit))
    )[, 1]) /
    control
  expect_equal(result$draws[[1]]$value.draw, unname(expected))
  expect_true(all(result$estimate[result$direction == "decreasing"] > 0))
})

test_that("effect_at orders each curve by type, x occurrence and direction", {
  pred <- compute_pred(
    list(rbind(c(10, 9, 8), c(11, 10, 9))),
    0:2
  )
  x <- c(2, 1, 2)
  types <- c("range", "absolute")
  out <- effect_at(pred, x, type = types, draws = TRUE)
  expect_equal(out$type, rep(types, each = length(x) * 2L))
  expect_equal(out$x, rep(rep(x, each = 2L), times = length(types)))
  expect_equal(
    out$direction,
    rep(c("decreasing", "increasing"), length(x) * length(types))
  )
  expect_identical(out$draws[[1]], out$draws[[5]])
})

test_that("effect_at inverts ecx for drc and glm draws", {
  drc_fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  data <- data.frame(x = 0:12, y = 20 - 1.2 * (0:12) + sin(0:12))
  glm_fit <- stats::glm(y ~ x, data = data, family = gaussian())
  for (case in list(
    list(fit = drc_fit, args = list(n_boot = 16, seed = 7)),
    list(fit = glm_fit, args = list(x_var = "x", n_boot = 16, seed = 7))
  )) {
    ec <- do.call(
      ecx,
      c(list(object = case$fit, proportion = 0.1, draws = TRUE), case$args)
    )
    concentrations <- ec$draws[[1]]$value.draw
    valid <- which(is.finite(concentrations))
    valid <- utils::head(valid, 8)
    at <- do.call(
      effect_at,
      c(
        list(object = case$fit, x = concentrations[valid], draws = TRUE),
        case$args
      )
    )
    for (j in seq_along(valid)) {
      expect_equal(
        at$draws[[2 * j - 1]]$value.draw[valid[j]],
        0.1,
        tolerance = 0.015
      )
    }
  }
})

test_that("effect_at uses each type and handles concentrations outside the grid", {
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  types <- c("absolute", "relative_deviation", "relative", "range")
  result <- suppressWarnings(effect_at(
    fit,
    c(-1, 5, 100),
    type = types,
    n_boot = 10,
    seed = 17,
    draws = TRUE
  ))
  expect_equal(unique(result$type), types)
  expect_true(all(is.na(result$estimate[result$x == -1])))
  expect_true(all(is.na(result$estimate[result$x == 100])))
  expect_error(effect_at(fit, NA_real_), "finite")
  expect_error(effect_at(fit, Inf), "finite")
  expect_error(effect_at(fit, 1, type = "direct"), "direct")

  pred <- toxval_predict(fit, n_boot = 10, seed = 17)
  interpolated <- effect_at(pred, 5, draws = TRUE)
  expect_equal(
    interpolated$estimate[1],
    result$estimate[
      result$x == 5 &
        result$type == "absolute" &
        result$direction == "decreasing"
    ],
    tolerance = 0.005
  )
  expect_warning(
    outside <- effect_at(pred, 100),
    "1 supplied concentration\\(s\\) exceed an evaluated range and return NA"
  )
  expect_true(all(is.na(outside$estimate)))
})

test_that("effect_at aligns grouped and model averaged frequentist draws", {
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  grouped <- effect_at(
    fit,
    5,
    group_var = "Herbicide",
    n_boot = 12,
    seed = 91,
    draws = TRUE
  )
  expect_equal(
    length(unique(grouped$group)),
    length(unique(drc::S.alba$Herbicide))
  )
  expect_equal(grouped$draws[[1]]$.draw, seq_len(12))

  fit2 <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.3())
  fit1 <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  fits <- list(four = fit1, three = fit2)
  ec <- ecx(fits, n_boot = 12, seed = 91, draws = TRUE)
  at <- effect_at(
    fits,
    ec$draws[[1]]$value.draw[1],
    n_boot = 12,
    seed = 91,
    draws = TRUE
  )
  expect_equal(at$draws[[1]]$value.draw[1], 0.1, tolerance = 0.015)
})

test_that("effect_at aligns bayesnec posterior draws, including binomial", {
  skip_if_not_installed("bayesnec")
  for (fit in list(
    bayesnec_ecx4param,
    bayesnec_binomial,
    bayesnec_manec_example
  )) {
    ec <- suppressWarnings(ecx(fit, draws = TRUE, resolution = 100))
    concentrations <- ec$draws[[1]]$value.draw
    valid <- utils::head(which(is.finite(concentrations)), 4)
    at <- suppressWarnings(effect_at(
      fit,
      concentrations[valid],
      draws = TRUE,
      resolution = 100
    ))
    for (j in seq_along(valid)) {
      expect_equal(
        at$draws[[2 * j - 1]]$value.draw[valid[j]],
        0.1,
        tolerance = 0.02
      )
    }
  }
})

test_that("effect_at aligns brms posterior draws", {
  ec <- suppressWarnings(ecx(
    brms_model_1,
    x_var = "x",
    draws = TRUE,
    resolution = 100
  ))
  concentration <- ec$draws[[1]]$value.draw[1]
  at <- effect_at(
    brms_model_1,
    concentration,
    x_var = "x",
    draws = TRUE,
    resolution = 100
  )
  expect_equal(at$draws[[1]]$value.draw[1], 0.1, tolerance = 0.02)
})

test_that("effect_at excludes a missing or zero span", {
  x_vec <- 0:2
  pred <- compute_pred(list(rbind(c(0, 0, 0), c(10, 9, 8))), x_vec)
  result <- effect_at(pred, 1, draws = TRUE)
  ec <- suppressWarnings(ecx(pred, proportion = 0.5))
  expect_true(is.na(result$draws[[1]]$value.draw[1]))
  expect_equal(result$censored[1], 0)
  expect_equal(result$excluded[1], 0.5)
  expect_equal(result$excluded[1], ec$excluded[ec$direction == "decreasing"])
  expect_equal(result$draws[[1]]$value.draw[2], 0.1)
})

test_that("increasing absolute effect uses extra risk for binomial fits", {
  data <- data.frame(x = 0:6, y = c(1, 2, 3, 5, 6, 8, 9), n = 10)
  fit <- stats::glm(cbind(y, n - y) ~ x, data = data, family = binomial())
  result <- effect_at(
    fit,
    3,
    x_var = "x",
    type = c("absolute", "relative_deviation"),
    seed = 23,
    n_boot = 12,
    draws = TRUE
  )
  pred <- toxval_predict(fit, x_var = "x", seed = 23, n_boot = 12)
  exact <- with_effect_at_x(
    3,
    toxval_predict(
      fit,
      x_var = "x",
      seed = 23,
      n_boot = 12
    )
  )
  control <- pred$curves[[1]][, 1]
  response <- exact$curves[[1]][, match(3, exact$x_vec)]
  expect_equal(
    result$draws[[2]]$value.draw,
    (response - control) / (1 - control)
  )
  expect_equal(result$draws[[4]]$value.draw, (response - control) / control)
})

test_that("inline transformed bayesnec fits evaluate the supplied concentration", {
  skip_if_not_installed("bayesnec")
  result <- effect_at(bayesnec_logx, 1, draws = TRUE, resolution = 40)
  expect_equal(result$x, c(1, 1))
  base <- toxval_predict(bayesnec_logx, resolution = 40)
  direct <- toxval_predict(
    bayesnec_logx,
    resolution = 2,
    x_range = c(base$x_vec[1], 1)
  )
  expected <- (base$curves[[1]][, 1] - direct$curves[[1]][, 2]) /
    base$curves[[1]][, 1]
  expect_equal(
    result$draws[[1]]$value.draw,
    unname(expected),
    tolerance = 1e-12
  )
})

test_that("every span and direction uses the recorded per-draw response", {
  curve <- rbind(c(10, 8, 6), c(10, 12, 14))
  pred <- compute_pred(
    list(curve),
    0:2,
    asymptote = list(list(
      decreasing = c(2, 2),
      increasing = c(18, 18)
    ))
  )
  types <- c("absolute", "relative_deviation", "relative", "range")
  out <- suppressWarnings(effect_at(pred, 1, type = types, draws = TRUE))
  expected <- list(
    c(0.2, -0.2),
    c(-0.2, 0.2),
    c(0.2, -0.2),
    c(-0.2, 0.2),
    c(0.25, -0.25),
    c(-0.25, 0.25),
    c(0.5, 0),
    c(0, 0.5)
  )
  expect_equal(out$type, rep(types, each = 2))
  for (i in seq_along(expected)) {
    expect_equal(out$draws[[i]]$value.draw, expected[[i]])
  }
  expect_equal(out$censored, c(rep(0, 6), 0.5, 0.5))
})

test_that("a zero range span gives zero effect and a censored share", {
  pred <- compute_pred(
    list(rbind(c(10, 9, 8), c(10, 11, 12), c(10, 8, 6))),
    0:2
  )
  ec <- suppressWarnings(ecx(
    pred,
    type = "range",
    proportion = 0.5,
    draws = TRUE
  ))
  out <- effect_at(pred, 1, type = "range", draws = TRUE)
  expect_true(is.infinite(ec$draws[[1]]$value.draw[2]))
  expect_equal(out$draws[[1]]$value.draw, c(0.5, 0, 0.5))
  expect_equal(out$censored[1], 1 / 3)
  expect_equal(out$excluded[1], 0)
  expect_equal(out$estimate[1], 0.5)
})

test_that("unseeded drc and glm draws align and advance RNG once", {
  drc_fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  data <- data.frame(x = 0:12, y = 20 - 1.2 * (0:12) + sin(0:12))
  glm_fit <- stats::glm(y ~ x, data = data, family = gaussian())
  for (case in list(
    list(fit = drc_fit, args = list(n_boot = 12)),
    list(fit = glm_fit, args = list(x_var = "x", n_boot = 12))
  )) {
    set.seed(79)
    ec <- do.call(
      ecx,
      c(
        list(object = case$fit, proportion = 0.1, draws = TRUE),
        case$args
      )
    )
    after_ecx <- .Random.seed
    concentration <- ec$draws[[1]]$value.draw[1]
    set.seed(79)
    at <- do.call(
      effect_at,
      c(
        list(object = case$fit, x = concentration, draws = TRUE),
        case$args
      )
    )
    expect_identical(.Random.seed, after_ecx)
    expect_equal(at$draws[[1]]$value.draw[1], 0.1, tolerance = 0.015)
  }
})

test_that("fitted effects use the direct response at x", {
  skip_if_not_installed("bayesnec")
  cases <- list(
    list(fit = bayesnec_ecx4param, x = 1.2345, args = list()),
    list(fit = brms_model_1, x = 0.9, args = list(x_var = "x")),
    list(fit = bayesnec_logx, x = 1, args = list())
  )
  for (case in cases) {
    base <- do.call(
      toxval_predict,
      c(
        list(object = case$fit, resolution = 40),
        case$args
      )
    )
    direct <- do.call(
      toxval_predict,
      c(
        list(
          object = case$fit,
          resolution = 2,
          x_range = c(base$x_vec[1], case$x)
        ),
        case$args
      )
    )
    augmented <- with_effect_at_x(
      case$x,
      do.call(
        toxval_predict,
        c(list(object = case$fit, resolution = 40), case$args)
      )
    )
    expect_equal(
      augmented$curves[[1]][, match(case$x, augmented$x_vec)],
      direct$curves[[1]][, 2],
      tolerance = 1e-12
    )
    result <- do.call(
      effect_at,
      c(
        list(object = case$fit, x = case$x, resolution = 40, draws = TRUE),
        case$args
      )
    )
    expected <- (base$curves[[1]][, 1] - direct$curves[[1]][, 2]) /
      base$curves[[1]][, 1]
    valid <- is.finite(result$draws[[1]]$value.draw)
    expect_equal(
      result$draws[[1]]$value.draw[valid],
      unname(expected)[valid],
      tolerance = 1e-12
    )
  }
})

test_that("an external method interpolates and replays the RNG state", {
  method <- function(
    object,
    ...,
    x_var = NULL,
    group_var = NULL,
    resolution = 11,
    x_range = NULL,
    x_control = "own",
    extrapolate = FALSE,
    n_boot = 8,
    seed = NULL
  ) {
    if (!is.null(seed)) {
      withr::local_seed(seed)
    }
    grid <- seq(0, 10, length.out = resolution)
    control <- stats::rnorm(n_boot, mean = 10, sd = 0.5)
    new_toxval_pred(
      curves = list(outer(control, grid, function(a, b) a - b)),
      keys = data.frame(row.names = 1L),
      x_vec = grid,
      meta = list(
        source_class = "effect_at_external",
        x_var = "x",
        group_var = NULL,
        multi_var = NULL,
        resolution = resolution,
        x_range = range(grid),
        x_control = 0,
        family = "gaussian",
        realisation = "bootstrap",
        n_realisation = n_boot,
        seed = seed
      )
    )
  }
  registerS3method(
    "toxval_predict",
    "effect_at_external",
    method,
    envir = asNamespace("toxval")
  )
  object <- structure(list(), class = "effect_at_external")
  set.seed(27)
  pred <- toxval_predict(object, n_boot = 8, resolution = 11)
  set.seed(27)
  ecx(object, n_boot = 8, resolution = 11)
  after_ecx <- .Random.seed
  set.seed(27)
  messages <- character()
  out <- withCallingHandlers(
    effect_at(object, c(0, 4.5), n_boot = 8, resolution = 11, draws = TRUE),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(.Random.seed, after_ecx)
  expect_equal(out$draws[[1]]$value.draw, rep(0, 8))
  expect_equal(out$draws[[3]]$value.draw, 4.5 / pred$curves[[1]][, 1])
  expect_length(messages, 1)
  expect_match(messages[1], "effect_at_external")
  expect_match(messages[1], "interpolated on a grid of 11 points")
})

test_that("observed levels use the ECx default mixture", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_hurdle_plates
  ec <- suppressWarnings(ecx(fit, resolution = 50, draws = TRUE))
  k <- which(is.finite(ec$draws[[1]]$value.draw))[1]
  at <- suppressWarnings(effect_at(
    fit,
    ec$draws[[1]]$value.draw[k],
    resolution = 50,
    draws = TRUE
  ))
  expect_equal(at$group, ec$group)
  expect_equal(at$pool, ec$pool)
  expect_equal(at$draws[[1]]$.draw, ec$draws[[1]]$.draw)
  expect_equal(at$draws[[1]]$value.draw[k], 0.1, tolerance = 0.02)
})

test_that("observed-level mean curves correspond to ECx", {
  fit <- brms_observed_plate
  ec <- suppressWarnings(ecx(
    fit,
    x_var = "x",
    pool = "mean_curve",
    resolution = 50,
    draws = TRUE
  ))
  k <- which(is.finite(ec$draws[[1]]$value.draw))[1]
  at <- suppressWarnings(effect_at(
    fit,
    ec$draws[[1]]$value.draw[k],
    x_var = "x",
    pool = "mean_curve",
    resolution = 50,
    draws = TRUE
  ))
  expect_equal(at$group, ec$group)
  expect_equal(at$draws[[1]]$.draw, ec$draws[[1]]$.draw)
  expect_equal(at$draws[[1]]$value.draw[k], 0.1, tolerance = 0.02)
})

test_that("unequal bayesnec level posteriors retain their full lengths", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_group_unequal
  ec <- suppressWarnings(ecx(
    fit,
    pool = "none",
    resolution = 50,
    draws = TRUE
  ))
  at <- suppressWarnings(effect_at(
    fit,
    1,
    pool = "none",
    resolution = 50,
    draws = TRUE
  ))
  expect_equal(at$group, ec$group)
  expect_equal(
    vapply(at$draws, nrow, integer(1)),
    vapply(ec$draws, nrow, integer(1))
  )
  expect_equal(vapply(at$draws, nrow, integer(1)), c(40L, 40L, 32L, 32L))
})

test_that("extrapolation limits the evaluated concentrations", {
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  expect_warning(
    closed <- effect_at(fit, c(5, 50), n_boot = 8, seed = 5),
    "1 supplied concentration"
  )
  expect_true(all(is.na(closed$estimate[closed$x == 50])))
  numeric_limit <- effect_at(
    fit,
    c(5, 50),
    extrapolate = 60,
    n_boot = 8,
    seed = 5
  )
  expect_true(all(is.finite(numeric_limit$estimate[numeric_limit$x == 50])))
  automatic <- effect_at(
    fit,
    c(5, 50),
    extrapolate = TRUE,
    n_boot = 8,
    seed = 5
  )
  expect_equal(automatic$estimate, numeric_limit$estimate, tolerance = 0.001)
  expect_warning(
    short <- effect_at(
      fit,
      50,
      extrapolate = 40,
      n_boot = 8,
      seed = 5
    ),
    "1 supplied concentration"
  )
  expect_true(all(is.na(short$estimate)))
  pred <- toxval_predict(fit, n_boot = 8, seed = 5)
  expect_warning(
    outside_pred <- effect_at(pred, 50),
    "1 supplied concentration"
  )
  expect_true(all(is.na(outside_pred$estimate)))
  skip_if_not_installed("bayesnec")
  expect_warning(
    outside <- effect_at(bayesnec_logx, 4, resolution = 40),
    "1 supplied concentration"
  )
  expect_true(all(is.na(outside$estimate)))
  extended <- effect_at(
    bayesnec_logx,
    4,
    extrapolate = 5,
    resolution = 40
  )
  expect_true(any(is.finite(extended$estimate)))
})

test_that("a zero span outside the range type is excluded, as in ecx", {
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  ec <- suppressWarnings(ecx(fit, type = "relative", n_boot = 20, seed = 1))
  out <- suppressWarnings(
    effect_at(fit, 5, type = "relative", n_boot = 20, seed = 1)
  )
  increasing <- out$direction == "increasing"
  expect_equal(
    out$excluded[increasing],
    ec$excluded[ec$direction == "increasing"]
  )
  expect_equal(out$censored[increasing], 0)
})

test_that("mean_curve pooling evaluates x when the group grids differ", {
  data <- drc::S.alba[
    !(drc::S.alba$Herbicide == "Glyphosate" & drc::S.alba$Dose == 0),
  ]
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = data,
    fct = drc::LL.4()
  )
  ec <- suppressWarnings(ecx(
    fit,
    group_var = "Herbicide",
    pool = "mean_curve",
    proportion = 0.5,
    n_boot = 30,
    seed = 3,
    draws = TRUE
  ))
  value <- ec$draws[[which(ec$direction == "decreasing")]]$value.draw
  keep <- which(is.finite(value))
  out <- suppressWarnings(effect_at(
    fit,
    value[keep],
    group_var = "Herbicide",
    pool = "mean_curve",
    n_boot = 30,
    seed = 3,
    draws = TRUE
  ))
  decreasing <- out[out$direction == "decreasing", ]
  effect <- vapply(
    seq_along(keep),
    function(j) decreasing$draws[[j]]$value.draw[keep[j]],
    numeric(1)
  )
  # The ECx is read on the pooled grid, so the round trip holds to its spacing.
  expect_lt(max(abs(effect - 0.5)), 5e-3)
})

test_that("effect_at counts each concentration beyond any grid once", {
  pred <- new_toxval_pred(
    list(rbind(4:2, 5:3), rbind(5:2, 6:3)),
    keys = data.frame(group = factor(c("A", "B"))),
    x_vec = list(0:2, 0:3),
    meta = list(group_var = "site")
  )
  expect_warning(
    result <- effect_at(pred, c(2, 3, 4), direction = "decreasing"),
    "2 supplied concentration"
  )
  expect_equal(sum(is.na(result$estimate[result$x == 3])), 1L)
  expect_true(all(is.na(result$estimate[result$x == 4])))
})
