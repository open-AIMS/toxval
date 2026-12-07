test_that("spanning brms levels use their own deviations", {
  fit <- brms_observed_plate
  pred <- toxval_predict(fit, x_var = "x", group_var = "plate", resolution = 25)
  expect_equal(as.character(pred$keys$group), paste0("plate=", letters[1:4]))
  expect_true(isTRUE(pred$meta$observed_levels))
  expect_equal(unname(pred$meta$group_counts), rep(8, 4))

  newdata <- data.frame(
    x = toxval:::curve_grid(pred, 1),
    plate = factor("a", levels = levels(fit$data$plate)),
    treatment = factor("A", levels = levels(fit$data$treatment))
  )
  expected <- brms::posterior_epred(
    fit,
    newdata = newdata,
    re_formula = stats::as.formula("~ (1 | plate)")
  )
  expect_equal(pred$curves[[1]], unname(expected))
  expect_false(identical(pred$curves[[1]], pred$curves[[2]]))
  zero <- pred
  zero$curves <- list(unname(brms::posterior_epred(
    fit,
    newdata = newdata,
    re_formula = NA
  )))
  zero$keys <- pred$keys[1, , drop = FALSE]
  zero$keys$group <- droplevels(zero$keys$group)
  zero$x_vec <- toxval:::curve_grid(pred, 1)
  zero$asymptote <- pred$asymptote[1]
  zero$meta <- toxval:::curve_meta(pred$meta, 1)
  zero$meta$group_counts <- c("plate=a" = 8)
  zero$meta$observed_levels <- FALSE
  zero$meta$population_group <- NULL
  expect_silent(toxval:::validate_toxval_pred(zero))
  level_ecx <- ecx(pred, pool = "none", draws = TRUE)
  zero_ecx <- ecx(zero, draws = TRUE)
  expect_equal(
    level_ecx$draws[[1]]$value.draw,
    zero_ecx$draws[[1]]$value.draw,
    tolerance = 1e-6
  )
  expect_equal(
    level_ecx$draws[[3]]$value.draw,
    zero_ecx$draws[[1]]$value.draw,
    tolerance = 1e-6
  )
  level_nsec <- nsec(pred, pool = "none")
  zero_nsec <- suppressWarnings(nsec(zero))
  expect_gt(zero_nsec$estimate[1], max(level_nsec$estimate[c(1, 3)]))
  separate <- ecx(
    fit,
    x_var = "x",
    group_var = "plate",
    pool = "none",
    resolution = 25
  )
  expect_equal(nrow(separate), 8)
  contrast <- group_contrast(
    fit,
    groups = c("plate=a", "plate=b"),
    x_var = "x",
    group_var = "plate",
    resolution = 25
  )
  expect_s3_class(contrast, "toxval")
})

test_that("a population group mixes only its own observed levels", {
  fit <- brms_observed_plate
  pred <- toxval_predict(
    fit,
    x_var = "x",
    group_var = "treatment",
    resolution = 25
  )
  expect_equal(pred$meta$population_group, c("A", "A", "B", "B"))
  result <- ecx(fit, x_var = "x", group_var = "treatment", resolution = 25)
  expect_equal(as.character(result$group), c("A", "A", "B", "B"))
  expect_true(all(result$pool == "none"))
  expect_equal(
    nrow(nsec(fit, x_var = "x", group_var = "treatment", resolution = 25)),
    4
  )
})

test_that("population mixtures keep their own tested bounds", {
  fit <- brms_observed_plate
  fit$data <- fit$data[fit$data$treatment != "A" | fit$data$x < 2, ]
  pred <- toxval_predict(
    fit,
    x_var = "x",
    group_var = "treatment",
    resolution = 25
  )
  capture <- new.env(parent = emptyenv())
  withr::with_options(
    list(toxval.exceedance_capture = capture),
    ecx(pred, draws = TRUE)
  )
  expect_equal(vapply(capture$bounds, max, numeric(1)), c(1, 1, 2, 2))
})

test_that("nested group levels stay at zero and have no individual curve", {
  fit <- brms_nested_cell
  pred <- toxval_predict(fit, x_var = "x", resolution = 25)
  expect_length(pred$curves, 1)
  expected <- brms::posterior_epred(
    fit,
    newdata = data.frame(x = pred$x_vec),
    re_formula = NA
  )
  expect_equal(pred$curves[[1]], unname(expected))
  expect_error(
    toxval_predict(fit, x_var = "x", group_var = "cell"),
    "nested within concentration"
  )
})

test_that("a level observed at one concentration is named and excluded", {
  fit <- brms_observed_plate
  fit$data <- fit$data[fit$data$plate != "d" | fit$data$x == 0, ]
  expect_message(
    pred <- toxval_predict(fit, x_var = "x", resolution = 20),
    "plate=d.*one concentration"
  )
  expect_equal(as.character(pred$keys$group), paste0("plate=", letters[1:3]))
})

test_that("a spanning random slope remains in the prediction formula", {
  fit <- brms_observed_plate
  fit$formula$formula <- y ~ x * treatment + (1 + x | plate)
  spec <- toxval:::observed_level_spec(fit, fit$data, "x")
  expect_match(deparse1(spec$re_formula), "1 \\+ x \\| plate")
})

test_that("grouped drc controls use own, shared and numeric concentrations", {
  skip_if_not_installed("drc")
  data <- drc::S.alba
  common <- data[data$Dose <= 320, ]
  fit_common <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = common,
    fct = drc::LL.4()
  )
  own_common <- toxval_predict(
    fit_common,
    group_var = "Herbicide",
    resolution = 30,
    n_boot = 20,
    seed = 1
  )
  shared_common <- toxval_predict(
    fit_common,
    group_var = "Herbicide",
    x_control = "shared",
    resolution = 30,
    n_boot = 20,
    seed = 1
  )
  expect_equal(own_common$curves, shared_common$curves)
  expect_equal(own_common$x_vec, shared_common$x_vec)
  data <- data[!(data$Herbicide == "Glyphosate" & data$Dose == 0), ]
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = data,
    fct = drc::LL.4()
  )
  own <- toxval_predict(
    fit,
    group_var = "Herbicide",
    resolution = 30,
    n_boot = 20,
    seed = 1
  )
  expect_equal(own$meta$x_control, c(0, 10))
  expect_equal(vapply(own$x_vec, `[`, numeric(1), 1L), c(0, 10))
  expect_warning(
    shared <- toxval_predict(
      fit,
      group_var = "Herbicide",
      x_control = "shared",
      resolution = 30,
      n_boot = 20,
      seed = 1
    ),
    "Glyphosate"
  )
  expect_equal(shared$meta$x_control, 0)
  expect_warning(
    number <- toxval_predict(
      fit,
      group_var = "Herbicide",
      x_control = 0,
      resolution = 30,
      n_boot = 20,
      seed = 1
    ),
    "Glyphosate"
  )
  expect_equal(number$x_vec, shared$x_vec)
  outside_warnings <- character()
  withCallingHandlers(
    toxval_predict(
      fit,
      group_var = "Herbicide",
      x_control = 700,
      x_range = c(700, 900),
      resolution = 10,
      n_boot = 5,
      seed = 1
    ),
    warning = function(w) {
      outside_warnings <<- c(outside_warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Glyphosate", outside_warnings)))
  expect_true(any(grepl("range of the data", outside_warnings)))
  expect_false(isTRUE(all.equal(ecx(own)$estimate, ecx(shared)$estimate)))
  expect_s3_class(exceedance(own, threshold = 10, estimate = "ecx"), "toxval")
  expect_output(print(own), "control")
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_s3_class(ggplot2::autoplot(own), "ggplot")
  }
  withr::local_pdf(tempfile(fileext = ".pdf"))
  expect_invisible(plot(own))
  extended <- toxval_predict(
    fit,
    group_var = "Herbicide",
    resolution = 30,
    n_boot = 20,
    seed = 1,
    extrapolate = 1000
  )
  expect_length(extended$meta$x_original_range, 2)
  expect_s3_class(nsec(extended), "toxval")
})

test_that("stored single-grid predictions remain valid for estimators", {
  pred <- compute_pred(
    curves = list(matrix(c(10, 9, 8, 10, 8, 6), nrow = 2, byrow = TRUE)),
    x_vec = c(0, 1, 2)
  )
  expect_silent(toxval:::validate_toxval_pred(pred))
  expect_s3_class(ecx(pred), "toxval")
  expect_s3_class(suppressWarnings(nsec(pred)), "toxval")
  expect_s3_class(
    suppressWarnings(exceedance(pred, threshold = 1, estimate = "ecx")),
    "toxval"
  )
})

test_that("observed-level defaults agree for fits and stored predictions", {
  fit <- brms_observed_plate
  pred <- toxval_predict(fit, x_var = "x", group_var = "plate", resolution = 20)
  for (metric in list(ecx, nsec)) {
    from_fit <- suppressWarnings(metric(
      fit,
      x_var = "x",
      group_var = "plate",
      resolution = 20
    ))
    from_pred <- suppressWarnings(metric(pred))
    expect_identical(from_fit$pool, rep("mixture", 2))
    expect_equal(from_fit$estimate, from_pred$estimate)
    expect_equal(nrow(metric(pred, pool = "none")), 8)
  }
})

test_that("observed-level assignment follows the recorded bayesnec sequence", {
  # The expected sequence was read once from bayesnec 3.0.0 at 32b3f0ec.
  expect_identical(
    toxval:::observed_mixture_owner(rep(8, 4), 20),
    c(
      2L,
      1L,
      1L,
      4L,
      3L,
      4L,
      1L,
      2L,
      4L,
      3L,
      2L,
      3L,
      4L,
      4L,
      3L,
      1L,
      2L,
      3L,
      2L,
      1L
    )
  )
})

test_that("own-control pooling censors below the highest level control", {
  fit <- brms_observed_plate
  fit$data <- fit$data[!(fit$data$plate == "d" & fit$data$x == 0), ]
  pooled <- suppressWarnings(ecx(
    fit,
    x_var = "x",
    resolution = 20,
    draws = TRUE
  ))
  decreasing <- pooled[pooled$direction == "decreasing", ]
  expect_equal(decreasing$estimate, 0.5)
  expect_equal(decreasing$censored, 0.8)
  expect_equal(sum(is.infinite(decreasing$draws[[1]]$value.draw)), 40)
  averaged <- suppressWarnings(ecx(
    fit,
    x_var = "x",
    resolution = 20,
    pool = "mean_estimate",
    draws = TRUE
  ))
  expect_equal(averaged$censored[1], 1)
  expect_true(all(is.infinite(averaged$draws[[1]]$value.draw)))
  expect_warning(
    toxval_predict(fit, x_var = "x", x_control = "shared", resolution = 20),
    "plate=d"
  )
})

test_that("disjoint observed ranges explain unavailable pooled values", {
  messages <- character()
  ecx_result <- withCallingHandlers(
    ecx(brms_model_6, x_var = "x", resolution = 30),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("no overlapping tested predictor ranges", messages)))
  expect_true(all(is.na(ecx_result$estimate)))
  messages <- character()
  nsec_result <- withCallingHandlers(
    nsec(brms_model_6, x_var = "x", resolution = 30),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("no overlapping tested predictor ranges", messages)))
  expect_true(all(is.na(nsec_result$estimate)))
  expect_error(
    ecx(brms_model_6, x_var = "x", resolution = 30, pool = "mean_curve"),
    "no overlapping tested predictor ranges"
  )
})

test_that("population groups are mixed before an outer pool is applied", {
  fit <- brms_observed_plate
  pred <- toxval_predict(
    fit,
    x_var = "x",
    group_var = "treatment",
    resolution = 20
  )
  expect_identical(pred$meta$population_owner$A[1:6], c(2L, 2L, 2L, 2L, 2L, 1L))
  expect_identical(pred$meta$population_owner$B[1:6], c(1L, 1L, 2L, 2L, 1L, 2L))
  separate <- ecx(fit, x_var = "x", group_var = "treatment", resolution = 20)
  expect_identical(as.character(separate$group), c("A", "A", "B", "B"))
  for (pool in c("mixture", "mean_estimate", "mean_curve")) {
    out <- suppressWarnings(ecx(
      fit,
      x_var = "x",
      group_var = "treatment",
      pool = pool,
      resolution = 20
    ))
    expect_identical(as.character(out$group), c("pooled", "pooled"))
    expect_identical(out$pool, rep(pool, 2))
  }
  nsec_pooled <- suppressWarnings(nsec(
    fit,
    x_var = "x",
    group_var = "treatment",
    pool = "mixture",
    resolution = 20
  ))
  expect_identical(as.character(nsec_pooled$group), c("pooled", "pooled"))
})

test_that("spanning asymptotes retain their fitted group deviation", {
  fit <- bayesnec_ogl_identity$fit
  pred <- toxval_predict(
    fit,
    x_var = "x",
    asymptote = c(decreasing = "ogl"),
    resolution = 20
  )
  level <- as.character(fit$data$g[1])
  newdata <- data.frame(
    x = pred$x_vec[[1]][1],
    g = factor(level, levels = levels(fit$data$g))
  )
  expected <- brms::posterior_linpred(
    fit,
    newdata = newdata,
    nlpar = "ogl",
    re_formula = stats::as.formula("~ (1 | g)")
  )[, 1]
  expect_equal(pred$asymptote[[1]]$decreasing, unname(expected))
})

test_that("group terms in every response are classified", {
  formula <- brms::bf(y1 ~ x + (1 | plate)) +
    brms::bf(y2 ~ x + (1 | plate)) +
    brms::set_rescor(FALSE)
  data <- expand.grid(x = c(0, 1, 2), plate = c("a", "b"))
  data$y1 <- data$y2 <- 1
  fit <- list(formula = formula)
  expect_length(toxval:::fitted_group_terms(fit), 1)
  expect_false(is.null(toxval:::observed_level_spec(fit, data, "x")))
  fitted <- brms_model_7
  fitted$data$plate <- factor(rep(c("a", "b"), length.out = nrow(fitted$data)))
  fitted$formula$forms[[1]]$formula <- update(
    fitted$formula$forms[[1]]$formula,
    . ~ . + (1 | plate)
  )
  expect_error(
    toxval_predict(fitted, x_var = "x"),
    "multivariate.*spanning concentrations"
  )
})

test_that("nested terms stay out of the observed-level prediction formula", {
  data <- expand.grid(x = c(0, 1, 2), plate = c("a", "b"), rep = 1:2)
  data$cell <- paste(data$plate, data$x, data$rep)
  data$y <- 1
  fit <- list(formula = brms::bf(y ~ x + (1 | plate) + (1 | cell)))
  spec <- toxval:::observed_level_spec(fit, data, "x")
  expect_match(deparse1(spec$re_formula), "plate")
  expect_false(grepl("cell", deparse1(spec$re_formula), fixed = TRUE))
  nonlinear <- list(
    formula = brms::bf(
      y ~ top * exp(-b * x),
      top ~ 1 + (1 | plate),
      b ~ 1 + (1 | plate),
      nl = TRUE
    )
  )
  terms <- deparse1(
    toxval:::observed_level_spec(nonlinear, data, "x")$re_formula
  )
  expect_equal(
    lengths(regmatches(terms, gregexpr("\\(1 \\| plate\\)", terms))),
    1L
  )
})

test_that("nonlinear population covariates enter the group-var check", {
  formula <- brms::bf(
    y ~ top * exp(-b * x),
    top ~ 1 + treatment,
    b ~ 1,
    nl = TRUE
  )
  expect_true(
    "treatment" %in% toxval:::brms_population_vars(list(formula = formula))
  )
  fit <- brms_observed_plate
  fit$data$outside <- factor(rep(c("a", "b"), length.out = nrow(fit$data)))
  expect_error(
    toxval_predict(fit, x_var = "x", group_var = "outside"),
    "not in a population-level or group-level term"
  )
  bnec_fit <- bayesnec_ogl_identity
  bnec_fit$fit$data$outside <- factor(rep(
    c("a", "b"),
    length.out = nrow(bnec_fit$fit$data)
  ))
  expect_error(
    toxval_predict(bnec_fit, group_var = "outside"),
    "not in a population-level or group-level term"
  )
})

test_that("a recorded bnec control is shared with observed levels", {
  fit <- bayesnec_ogl_identity
  fit$x_control <- min(fit$fit$data$x) / 2
  own <- suppressWarnings(toxval_predict(
    fit,
    x_control = "own",
    resolution = 20
  ))
  shared <- suppressWarnings(toxval_predict(
    fit,
    x_control = "shared",
    resolution = 20
  ))
  expect_equal(unique(shared$meta$x_control), fit$x_control)
  expect_equal(shared$meta$x_control, own$meta$x_control)
  single <- bayesnec_ecx4param
  single$x_control <- min(single$fit$data$x) / 2
  expect_equal(
    suppressWarnings(toxval_predict(
      single,
      x_control = "shared",
      resolution = 20
    ))$meta$x_control,
    single$x_control
  )
})

test_that("pool on a single-curve bnec fit names its missing levels", {
  expect_error(
    ecx(bayesnec_ecx4param, pool = "mixture"),
    "requires observed levels"
  )
  expect_error(
    nsec(bayesnec_ecx4param, pool = "mixture"),
    "requires observed levels"
  )
})

test_that("full S.alba population grids retain the shared upper end", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  own <- toxval_predict(
    fit,
    group_var = "Herbicide",
    resolution = 30,
    n_boot = 20,
    seed = 1
  )
  shared <- toxval_predict(
    fit,
    group_var = "Herbicide",
    x_control = "shared",
    resolution = 30,
    n_boot = 20,
    seed = 1
  )
  expect_equal(own$x_vec, shared$x_vec)
  expect_false(is.list(own$x_vec))
  expect_equal(max(own$x_vec), 640)
  expect_equal(ecx(own)$estimate, ecx(shared)$estimate)
})

test_that("plots accept estimates from the same per-curve prediction", {
  fit <- brms_observed_plate
  fit$data <- fit$data[!(fit$data$plate == "d" & fit$data$x == 0), ]
  pred <- toxval_predict(fit, x_var = "x", resolution = 20)
  estimates <- suppressWarnings(ecx(pred))
  withr::local_pdf(tempfile(fileext = ".pdf"))
  expect_warning(plot(pred, estimates = estimates), NA)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_warning(ggplot2::autoplot(pred, estimates = estimates), NA)
  }
})

test_that("an outside bnec control warns once for all observed levels", {
  fit <- bayesnec_ogl_identity
  messages <- character()
  withCallingHandlers(
    toxval_predict(fit, x_control = 0, resolution = 20),
    warning = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(sum(grepl("outside the range of the data", messages)), 1L)
})
