test_that("a recorded grid appends nodes and records its original range", {
  skip_if_not_installed("drc")
  fit <- nsec_drc_1
  base <- toxval_predict(fit, resolution = 20, n_boot = 20, seed = 42)
  upper <- max(base$x_vec) + 2 * diff(base$x_vec)[1]
  extended <- toxval_predict(
    fit,
    resolution = 20,
    n_boot = 20,
    seed = 42,
    extrapolate = upper
  )

  expect_identical(extended$x_vec[seq_along(base$x_vec)], base$x_vec)
  expect_identical(tail(extended$x_vec, 1), upper)
  expect_identical(extended$meta$x_original_range, range(base$x_vec))
  expect_identical(extended$meta$x_original_resolution, 20L)
  expect_null(attr(extended$x_vec, "original_range"))
  expect_identical(
    extended$curves[[1]][, seq_along(base$x_vec)],
    base$curves[[1]]
  )
  expect_identical(extended$meta$x_range, range(extended$x_vec))
  expect_identical(extended$meta$resolution, length(extended$x_vec))
  expect_silent(toxval:::validate_toxval_pred(extended))

  bad <- extended
  bad$meta$x_original_range <- c(0, upper)
  expect_error(toxval:::validate_toxval_pred(bad), "x_original_range")
})

test_that("lower limits below control are reported and ignored", {
  skip_if_not_installed("drc")
  fit <- nsec_drc_1
  base <- toxval_predict(fit, resolution = 20, n_boot = 10, seed = 42)
  upper <- max(base$x_vec) + 1
  pair <- NULL
  expect_message(
    pair <- toxval_predict(
      fit,
      resolution = 20,
      n_boot = 10,
      seed = 42,
      extrapolate = c(min(base$x_vec) - 1, upper)
    ),
    "lower `extrapolate` limit has no effect"
  )
  single <- toxval_predict(
    fit,
    resolution = 20,
    n_boot = 10,
    seed = 42,
    extrapolate = upper
  )
  expect_identical(pair, single)
  expect_identical(pair$x_vec[1], base$x_vec[1])
})

test_that("invalid and excessive limits are refused", {
  skip_if_not_installed("drc")
  fit <- nsec_drc_1
  upper <- max(fit$data$x)
  expect_error(toxval_predict(fit, extrapolate = TRUE), "finite upper limit")
  expect_error(toxval_predict(fit, extrapolate = Inf), "finite upper limit")
  expect_error(toxval_predict(fit, extrapolate = c(1, 1)), "lower limit below")
  equal <- toxval_predict(fit, n_boot = 10, seed = 42, extrapolate = upper)
  base <- toxval_predict(fit, n_boot = 10, seed = 42)
  expect_identical(equal, base)
  expect_null(equal$meta$x_original_range)
  expect_error(
    toxval_predict(fit, extrapolate = upper - 1),
    "inside the evaluated range"
  )
  expect_error(
    toxval_predict(fit, extrapolate = c(min(fit$data$x) + 0.01, upper + 1)),
    "lower limit above the control"
  )
  expect_error(
    toxval_predict(fit, resolution = 100, extrapolate = upper + 10000),
    "more than 20,000"
  )
  pred <- toxval_predict(fit, n_boot = 10, seed = 42)
  expect_error(ecx(pred, extrapolate = upper + 1), "grid is already built")
  expect_error(nsec(pred, extrapolate = upper + 1), "grid is already built")
})

test_that("an equal limit leaves bayesnec predictions and estimates unchanged", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_ecx4param
  lower <- min(fit$fit$data$x)
  upper <- max(fit$fit$data$x)
  base <- toxval_predict(fit, resolution = 50)
  expect_identical(
    toxval_predict(fit, resolution = 50, extrapolate = upper),
    base
  )
  expect_identical(
    toxval_predict(fit, resolution = 50, extrapolate = c(lower, upper)),
    base
  )
  for (fun in list(ecx, nsec)) {
    unextended <- suppressWarnings(fun(fit, resolution = 50, draws = TRUE))
    expect_identical(
      suppressWarnings(fun(
        fit,
        resolution = 50,
        extrapolate = upper,
        draws = TRUE
      )),
      unextended
    )
  }
})

test_that("inline limits must be finite on the fitted scale", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_logx
  expect_error(
    ecx(fit, extrapolate = c(0, 4.5)),
    "finite on the fitted predictor scale"
  )
  expect_error(
    nsec(fit, extrapolate = c(0, 4.5)),
    "finite on the fitted predictor scale"
  )
})

test_that("NSEC counts a lower span towards the node cap", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_ecx4param
  expect_error(
    nsec(fit, resolution = 200, extrapolate = c(-1000, 4.5)),
    "more than 20,000"
  )
  expect_s3_class(
    suppressMessages(suppressWarnings(ecx(
      fit,
      resolution = 200,
      extrapolate = c(-1000, 4.5)
    ))),
    "toxval"
  )
  control <- min(bayesnec_logx$fit$data$x)
  expect_error(
    nsec(
      bayesnec_logx,
      resolution = 200,
      x_range = c(control, 0.3),
      extrapolate = c(1e-100, 1.5)
    ),
    "more than 20,000"
  )
})

test_that("the header and warning name an active extrapolation", {
  fit <- brms_model_3
  result <- suppressWarnings(ecx(
    fit,
    x_var = "x",
    resolution = 500,
    extrapolate = 4
  ))
  expect_identical(
    pillar::tbl_sum(result)[["Settings"]],
    "resolution 500 | extrapolate 4 | 1000 posterior draws"
  )
  base <- suppressWarnings(ecx(fit, x_var = "x", resolution = 50))
  expect_identical(
    pillar::tbl_sum(base)[["Settings"]],
    "resolution 50 | 1000 posterior draws"
  )
  warnings <- character()
  withCallingHandlers(
    ecx(
      fit,
      x_var = "x",
      resolution = 100,
      x_range = c(min(fit$data$x), 0.6),
      extrapolate = 1.5
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(warnings, "extrapolation range boundary", fixed = TRUE)
  expect_match(warnings, "higher `extrapolate` limit", fixed = TRUE)
  expect_false(any(grepl("wider `x_range`", warnings, fixed = TRUE)))
})

test_that("glm, drc sets, grouped brms and model averages extend their grids", {
  skip_if_not_installed("drc")
  skip_if_not_installed("bayesnec")
  seep <- oa_seep_cover
  seep$om_deficit <- 3.5 - seep$OmAr.mean
  glm_fit <- stats::glm(
    ACROPORA / 100 ~ om_deficit,
    data = seep,
    family = quasibinomial
  )
  drc_set <- list(
    LL.4 = drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4()),
    W1.4 = drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::W1.4())
  )
  fits <- list(
    glm = list(
      fit = glm_fit,
      args = list(x_var = "om_deficit", x_control = 0, n_boot = 20, seed = 42)
    ),
    drc_set = list(fit = drc_set, args = list(n_boot = 20, seed = 42)),
    grouped_brms = list(
      fit = brms_model_2,
      args = list(x_var = "x", group_var = "z", x_control = "shared")
    ),
    manec = list(fit = bayesnec_manec_example, args = list()),
    control = list(
      fit = nsec_drc_1,
      args = list(x_control = 0.5, n_boot = 20, seed = 42)
    )
  )
  for (name in names(fits)) {
    one <- fits[[name]]
    args <- c(list(one$fit, resolution = 20), one$args)
    base <- suppressWarnings(do.call(toxval_predict, args))
    upper <- max(base$x_vec) + 1
    extended <- suppressWarnings(do.call(
      toxval_predict,
      c(args, list(extrapolate = upper))
    ))
    expect_identical(
      extended$x_vec[seq_along(base$x_vec)],
      base$x_vec,
      info = name
    )
    expect_identical(tail(extended$x_vec, 1), upper, info = name)
    expect_identical(
      extended$meta$x_original_range,
      range(base$x_vec),
      info = name
    )
    expect_identical(extended$meta$x_original_resolution, 20L, info = name)
    expect_null(attr(extended$x_vec, "original_range"), info = name)
    for (i in seq_along(base$curves)) {
      expect_identical(
        extended$curves[[i]][, seq_along(base$x_vec), drop = FALSE],
        base$curves[[i]],
        info = name
      )
    }
  }
})

test_that("a limit resolves some draws and censors the rest at its end", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_ecx4param
  control <- min(fit$fit$data$x)
  args <- list(x_range = c(control, 0.6), resolution = 100, draws = TRUE)
  base_ecx <- suppressWarnings(do.call(ecx, c(list(fit), args)))
  limited_ecx <- suppressWarnings(do.call(
    ecx,
    c(list(fit, extrapolate = 0.9), args)
  ))
  long_ecx <- suppressWarnings(do.call(
    ecx,
    c(list(fit, extrapolate = 1.5), args)
  ))
  base_draw <- base_ecx$draws[[1]]$value.draw
  limited_draw <- limited_ecx$draws[[1]]$value.draw
  expect_gt(sum(is.finite(limited_draw)), sum(is.finite(base_draw)))
  expect_gt(sum(is.infinite(limited_draw)), 0)
  expect_gt(
    sum(is.finite(long_ecx$draws[[1]]$value.draw)),
    sum(is.finite(limited_draw))
  )
  expect_identical(limited_ecx$estimate[1], 0.9)
  expect_identical(limited_ecx$conf.high[1], 0.9)

  base_nsec <- suppressWarnings(do.call(nsec, c(list(fit), args)))
  limited_nsec <- suppressWarnings(do.call(
    nsec,
    c(list(fit, extrapolate = 0.9), args)
  ))
  expect_gt(
    sum(is.finite(limited_nsec$draws[[1]]$value.draw)),
    sum(is.finite(base_nsec$draws[[1]]$value.draw))
  )
  expect_gt(limited_nsec$censored[1], 0)
  expect_identical(limited_nsec$conf.high[1], 0.9)

  transformed <- suppressWarnings(do.call(
    nsec,
    c(list(fit, extrapolate = 0.9, xform = function(x) 5 - x), args)
  ))
  expect_identical(transformed$conf.low[1], 4.1)
  expect_true(any(transformed$draws[[1]]$value.draw == -Inf))
})

test_that("drc, brms and bnec resolve censored realisations under a limit", {
  skip_if_not_installed("drc")
  skip_if_not_installed("bayesnec")
  fits <- list(
    drc = list(
      fit = nsec_drc_1,
      args = list(n_boot = 100, seed = 42),
      limit = 1.5
    ),
    brms = list(fit = brms_model_3, args = list(x_var = "x"), limit = 1.5),
    bnec = list(fit = bayesnec_ecx4param, args = list(), limit = 0.9)
  )
  for (name in names(fits)) {
    one <- fits[[name]]
    data <- if (name == "bnec") one$fit$fit$data else one$fit$data
    args <- c(
      list(
        one$fit,
        x_range = c(min(data$x), 0.6),
        resolution = 100,
        draws = TRUE
      ),
      one$args
    )
    for (fun in list(ecx, nsec)) {
      base <- suppressWarnings(do.call(fun, args))
      extended <- suppressWarnings(do.call(
        fun,
        c(args, list(extrapolate = one$limit))
      ))
      base_draw <- base$draws[[1]]$value.draw
      extended_draw <- extended$draws[[1]]$value.draw
      expect_gt(
        sum(is.finite(extended_draw)),
        sum(is.finite(base_draw))
      )
      if (identical(fun, ecx)) {
        expect_gt(sum(is.infinite(extended_draw)), 0)
        expect_identical(extended$conf.high[1], one$limit, info = name)
      }
    }
  }
})

test_that("finite crossings inside the original range stay identical", {
  skip_if_not_installed("drc")
  skip_if_not_installed("bayesnec")
  fits <- list(
    drc = list(
      fit = nsec_drc_1,
      args = list(x_var = "x", n_boot = 100, seed = 42)
    ),
    brms = list(fit = brms_model_3, args = list(x_var = "x")),
    bnec = list(fit = bayesnec_ecx4param, args = list())
  )
  for (name in names(fits)) {
    one <- fits[[name]]
    args <- c(list(one$fit, resolution = 100, draws = TRUE), one$args)
    base <- suppressWarnings(do.call(nsec, args))
    upper <- max(
      if (name == "bnec") {
        one$fit$fit$data$x
      } else if (name == "drc") {
        one$fit$data$x
      } else {
        one$fit$data$x
      }
    ) +
      1
    extended <- suppressWarnings(do.call(
      nsec,
      c(args, list(extrapolate = upper))
    ))
    a <- base$draws[[1]]$value.draw
    b <- extended$draws[[1]]$value.draw
    inside <- is.finite(a)
    expect_identical(b[inside], a[inside], info = name)
  }
})

test_that("the range response floor stays on the original grid", {
  skip_if_not_installed("drc")
  skip_if_not_installed("bayesnec")
  fits <- list(
    drc = list(fit = nsec_drc_1, args = list(n_boot = 100, seed = 42)),
    brms = list(fit = brms_model_3, args = list(x_var = "x")),
    bnec = list(fit = bayesnec_ecx4param, args = list())
  )
  for (name in names(fits)) {
    one <- fits[[name]]
    args <- c(
      list(one$fit, type = "range", resolution = 100, draws = TRUE),
      one$args
    )
    base <- suppressWarnings(do.call(ecx, args))
    extended <- suppressWarnings(do.call(ecx, c(args, list(extrapolate = 4.5))))
    expect_identical(extended$reference, base$reference, info = name)
    expect_identical(extended$estimate, base$estimate, info = name)
    expect_identical(
      extended$draws[[1]]$value.draw,
      base$draws[[1]]$value.draw,
      info = name
    )
  }
  base_nsec <- suppressWarnings(nsec(
    bayesnec_ecx4param,
    type = "range",
    resolution = 100,
    draws = TRUE
  ))
  extended_nsec <- suppressWarnings(nsec(
    bayesnec_ecx4param,
    type = "range",
    resolution = 100,
    extrapolate = 4.5,
    draws = TRUE
  ))
  expect_identical(extended_nsec$ecnsec, base_nsec$ecnsec)
  expect_identical(
    extended_nsec$draws[[1]]$ecnsec.draw,
    base_nsec$draws[[1]]$ecnsec.draw
  )
})

test_that("an inline grid extends on the fitted scale", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_logx
  base <- toxval_predict(fit, resolution = 50)
  extended <- toxval_predict(fit, resolution = 50, extrapolate = 4.5)
  axis <- attr(extended$x_vec, "fitted_axis")
  expect_identical(extended$meta$x_axis, "fitted")
  expect_identical(
    as.numeric(extended$x_vec[seq_along(base$x_vec)]),
    as.numeric(base$x_vec)
  )
  expect_identical(
    axis$values[seq_along(base$x_vec)],
    attr(base$x_vec, "fitted_axis")$values
  )
  added_steps <- diff(axis$values)[seq.int(
    length(base$x_vec),
    length(axis$values) - 2L
  )]
  expect_equal(
    added_steps,
    rep(diff(axis$values)[1], length(added_steps)),
    tolerance = 1e-12
  )
  expect_identical(tail(extended$x_vec, 1), 4.5)
  expect_silent(toxval:::validate_toxval_pred(extended))
})

test_that("explicit FALSE is identical to an omitted argument for every fit class", {
  skip_if_not_installed("drc")
  skip_if_not_installed("bayesnec")
  seep <- oa_seep_cover
  seep$om_deficit <- 3.5 - seep$OmAr.mean
  glm_fit <- stats::glm(
    ACROPORA / 100 ~ om_deficit,
    data = seep,
    family = quasibinomial
  )
  fits <- list(
    brms = list(fit = brms_model_3, args = list(x_var = "x")),
    drc = list(fit = nsec_drc_1, args = list(n_boot = 30, seed = 42)),
    drc_set = list(fit = list(nsec_drc_1), args = list(n_boot = 30, seed = 42)),
    glm = list(
      fit = glm_fit,
      args = list(x_var = "om_deficit", x_control = 0, n_boot = 30, seed = 42)
    ),
    bnec = list(fit = bayesnec_ecx4param, args = list()),
    manec = list(fit = bayesnec_manec_example, args = list()),
    inline = list(fit = bayesnec_logx, args = list())
  )
  for (name in names(fits)) {
    one <- fits[[name]]
    args <- c(list(one$fit, resolution = 50), one$args)
    for (fun in list(toxval_predict, ecx, nsec)) {
      omitted <- suppressWarnings(do.call(fun, args))
      explicit <- suppressWarnings(do.call(
        fun,
        c(args, list(extrapolate = FALSE))
      ))
      expect_identical(explicit, omitted, info = name)
    }
  }
})
