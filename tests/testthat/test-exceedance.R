test_that("censoring gives exact probabilities inside the range and bounds beyond it", {
  draws <- tibble::tibble(
    value.draw = c(2, 4, 6, 8, 9, Inf, Inf, -Inf, NA_real_)
  )
  censored <- c(rep(FALSE, 5), TRUE, TRUE, TRUE, FALSE)

  inside <- toxval:::exceedance_row(draws, censored, 5, 1, 10)
  expect_equal(inside$prob, 5 / 8)
  expect_equal(inside$prob_lower, inside$prob_upper)
  expect_equal(c(inside$n_above, inside$n_below, inside$n_draws), c(2, 1, 8))
  expect_equal(toxval:::exceedance_row(draws, censored, 4, 1, 10)$prob, 5 / 8)
  expect_equal(toxval:::exceedance_row(draws, censored, 1, 1, 10)$prob, 7 / 8)

  at_upper <- toxval:::exceedance_row(draws, censored, 10, 1, 10)
  expect_true(is.na(at_upper$prob))
  expect_equal(c(at_upper$prob_lower, at_upper$prob_upper), c(0, 2 / 8))
  beyond_upper <- toxval:::exceedance_row(draws, censored, 12, 1, 10)
  expect_equal(
    beyond_upper[c("prob_lower", "prob_upper")],
    at_upper[c("prob_lower", "prob_upper")]
  )

  below <- toxval:::exceedance_row(draws, censored, 0.5, 1, 10)
  expect_true(is.na(below$prob))
  expect_equal(c(below$prob_lower, below$prob_upper), c(7 / 8, 1))
})

test_that("ECx and NSEC compare the estimator's own draws in both directions", {
  x <- 0:10
  pred <- compute_pred(list(rbind(10 - x, 10 - 2 * x)), x)
  for (estimate in c("ecx", "nsec")) {
    result <- exceedance(pred, 1, estimate = estimate)
    source <- suppressWarnings(
      if (estimate == "ecx") {
        ecx(pred, draws = TRUE)
      } else {
        nsec(pred, draws = TRUE)
      }
    )
    expect_s3_class(result, "toxval")
    expect_identical(result$direction, source$direction)
    expect_identical(result$estimate_type, rep(estimate, nrow(result)))
    expect_identical(attr(result, "settings")$realisation, "draws")
    for (i in seq_len(nrow(result))) {
      values <- source$draws[[i]]$value.draw
      kept <- !is.na(values)
      expected <- mean(values[kept] > 1)
      expect_equal(result$prob[i], expected)
      expect_equal(result$prob_lower[i], expected)
      expect_equal(result$prob_upper[i], expected)
      expect_equal(result$n_above[i], sum(values == Inf, na.rm = TRUE))
      expect_equal(result$n_below[i], 0L)
      expect_equal(result$n_draws[i], sum(kept))
    }
  }
})

test_that("a single-curve brmsfit compares ECx and NSEC posterior draws", {
  inside <- 0.9
  beyond <- 1.06
  expect_true(min(brms_model_1$data$x) < inside)
  expect_true(inside < max(brms_model_1$data$x))
  expect_gt(beyond, max(brms_model_1$data$x))

  for (estimate in c("ecx", "nsec")) {
    source <- suppressWarnings(
      if (estimate == "ecx") {
        ecx(brms_model_1, x_var = "x", resolution = 40, draws = TRUE)
      } else {
        nsec(brms_model_1, x_var = "x", resolution = 40, draws = TRUE)
      }
    )
    result <- exceedance(
      brms_model_1,
      inside,
      estimate = estimate,
      x_var = "x",
      resolution = 40
    )
    header <- pillar::tbl_sum(result)[["Settings"]]
    expect_match(header, "1000 posterior draws", fixed = TRUE)
    expect_false(grepl("bootstrap", header, fixed = TRUE))
    expect_identical(result$direction, source$direction)

    for (i in seq_len(nrow(result))) {
      values <- source$draws[[i]]$value.draw
      kept <- !is.na(values)
      expected <- mean(values[kept] > inside)
      expect_equal(result$prob[i], expected)
      expect_equal(result$prob_lower[i], expected)
      expect_equal(result$prob_upper[i], expected)
      expect_equal(result$n_above[i], sum(values == Inf, na.rm = TRUE))
      expect_equal(result$n_below[i], sum(values == -Inf, na.rm = TRUE))
      expect_equal(result$n_draws[i], sum(kept))
    }

    outside <- suppressWarnings(exceedance(
      brms_model_1,
      beyond,
      estimate = estimate,
      x_var = "x",
      resolution = 40
    ))
    expect_true(any(outside$n_above > 0))
    for (i in seq_len(nrow(outside))) {
      values <- source$draws[[i]]$value.draw
      n <- sum(!is.na(values))
      upper <- sum(values == Inf, na.rm = TRUE) / n
      expect_true(is.na(outside$prob[i]))
      expect_equal(outside$prob_lower[i], 0)
      expect_equal(outside$prob_upper[i], upper)
      expect_equal(outside$n_above[i], sum(values == Inf, na.rm = TRUE))
      expect_equal(outside$n_below[i], 0L)
      expect_equal(outside$n_draws[i], n)
    }
  }
})

test_that("a multivariate brmsfit compares each response's own NSEC draws", {
  threshold <- 0.7
  source <- suppressWarnings(nsec(
    nsec_multi_model_2,
    x_var = "dose",
    resolution = 40,
    draws = TRUE
  ))
  result <- exceedance(
    nsec_multi_model_2,
    threshold,
    estimate = "nsec",
    x_var = "dose",
    resolution = 40
  )

  expect_equal(nrow(result), 4L)
  expect_identical(result$response, source$response)
  expect_identical(
    as.character(result$response),
    rep(c("spsurvival", "spgrowth"), each = 2)
  )
  expect_identical(result$direction, rep(c("decreasing", "increasing"), 2))
  for (i in seq_len(nrow(result))) {
    values <- source$draws[[i]]$value.draw
    kept <- !is.na(values)
    expected <- mean(values[kept] > threshold)
    expect_equal(result$prob[i], expected)
    expect_equal(result$prob_lower[i], expected)
    expect_equal(result$prob_upper[i], expected)
    expect_equal(result$n_above[i], sum(values == Inf, na.rm = TRUE))
    expect_equal(result$n_below[i], sum(values == -Inf, na.rm = TRUE))
    expect_equal(result$n_draws[i], sum(kept))
  }
  expect_gt(abs(result$prob[1] - result$prob[3]), 0.5)
})

test_that("a decreasing xform reverses the censored end", {
  x <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x)), x)
  neg <- function(x) -x
  inside <- exceedance(
    pred,
    -5,
    estimate = "ecx",
    proportion = 0.5,
    xform = neg
  )
  decreasing <- inside[inside$direction == "decreasing", ]
  expect_equal(decreasing$prob, 4 / 11)
  expect_equal(decreasing$prob_lower, decreasing$prob_upper)
  expect_equal(decreasing$n_below, 3)

  at_bound <- exceedance(
    pred,
    -10,
    estimate = "ecx",
    proportion = 0.5,
    xform = neg
  )
  expect_equal(at_bound$prob[1], 8 / 11)
  expect_equal(at_bound$prob_lower[1], at_bound$prob_upper[1])

  result <- suppressWarnings(exceedance(
    pred,
    -12,
    estimate = "ecx",
    proportion = 0.5,
    xform = neg
  ))
  decreasing <- result[result$direction == "decreasing", ]
  expect_equal(decreasing$n_below, 3)
  expect_equal(decreasing$n_above, 0)
  expect_true(is.na(decreasing$prob))
  expect_equal(decreasing$prob_upper - decreasing$prob_lower, 3 / 11)
})

test_that("grouped curves give one row per group and direction", {
  x <- 0:10
  curves <- list(rbind(10 - x, 10 - 2 * x), rbind(10 - x, 10 - 2 * x))
  pred <- compute_pred(
    curves,
    x,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "site"
  )
  result <- exceedance(pred, 1, estimate = "ecx")
  expect_equal(nrow(result), 4L)
  expect_identical(as.character(result$group), c("A", "A", "B", "B"))
  expect_equal(result$prob[c(1, 3)], c(0, 0))
})

test_that("only an undecided probability warns, once for all affected rows", {
  x <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x)), x)
  expect_warning(ecx(pred, proportion = 0.5), "`censored` column")
  expect_no_warning(exceedance(pred, 5, estimate = "ecx", proportion = 0.5))

  warnings <- character()
  out <- withCallingHandlers(
    exceedance(pred, 12, estimate = "ecx", proportion = 0.5),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "2 rows have an undecided exceedance probability")
  expect_match(warnings, "`x_range` or use `extrapolate`")
  expect_false(grepl("`censored` column", warnings, fixed = TRUE))
  expect_true(all(is.na(out$prob)))
})

test_that("an exceedance result cannot bind with a concentration result", {
  x <- 0:10
  pred <- compute_pred(list(rbind(10 - x, 10 - 2 * x)), x)
  concentration <- ecx(pred)
  probability <- exceedance(pred, 2, estimate = "ecx")
  expect_true(isTRUE(attr(probability, "settings")$exceedance))
  expect_error(
    dplyr::bind_rows(concentration, probability),
    "run settings differ"
  )
})

test_that("public estimator draws retain their plain tibble structure", {
  x <- 0:10
  pred <- compute_pred(list(rbind(10 - x, 10 - x / 20)), x)
  for (result in list(
    suppressWarnings(ecx(pred, draws = TRUE)),
    suppressWarnings(nsec(pred, draws = TRUE))
  )) {
    draws <- result$draws[[1]]
    expect_identical(
      names(attributes(draws)),
      names(attributes(tibble::tibble(.draw = 1:2)))
    )
    expect_null(attr(dplyr::filter(draws, .draw == 1), "censored"))
  }
})

test_that("every ECx and NSEC type compares its own realisations", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  pred <- toxval_predict(fit, n_boot = 30, resolution = 50, seed = 42)
  for (type in c("absolute", "relative", "range")) {
    for (estimate in c("ecx", "nsec")) {
      result <- suppressWarnings(exceedance(
        pred,
        2,
        estimate = estimate,
        type = type
      ))
      source <- suppressWarnings(
        if (estimate == "ecx") {
          ecx(pred, type = type, draws = TRUE)
        } else {
          nsec(pred, type = type, draws = TRUE)
        }
      )
      expect_identical(result$type, source$type)
      for (i in seq_len(nrow(result))) {
        value <- source$draws[[i]]$value.draw
        if (all(is.na(value))) {
          expect_true(is.na(result$prob[i]))
        } else {
          expect_equal(result$prob[i], mean(value[!is.na(value)] > 2))
        }
      }
    }
  }
  direct <- suppressWarnings(exceedance(
    pred,
    2,
    estimate = "ecx",
    type = "direct",
    reference = 4
  ))
  source <- suppressWarnings(ecx(
    pred,
    type = "direct",
    reference = 4,
    draws = TRUE
  ))
  expect_identical(direct$type, source$type)
  expect_equal(direct$prob[1], mean(source$draws[[1]]$value.draw > 2))
})

test_that("frequentist fits identify bootstrap realisations in the header", {
  skip_if_not_installed("drc")
  fit_drc <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  drc_result <- suppressWarnings(exceedance(
    fit_drc,
    2,
    estimate = "ecx",
    n_boot = 30,
    resolution = 50,
    seed = 42,
    x_range = c(0, 5)
  ))
  expect_identical(attr(drc_result, "settings")$realisation, "bootstrap")
  expect_match(
    pillar::tbl_sum(drc_result)[["Settings"]],
    "bootstrap realisations"
  )

  fit_glm <- stats::glm(am ~ wt, data = mtcars, family = binomial())
  glm_result <- suppressWarnings(exceedance(
    fit_glm,
    3,
    estimate = "nsec",
    x_var = "wt",
    n_boot = 30,
    resolution = 50,
    seed = 42
  ))
  expect_identical(attr(glm_result, "settings")$realisation, "bootstrap")
  expect_equal(glm_result$n_draws, c(30L, 30L))

  set <- list(
    LL.4 = fit_drc,
    W1.4 = drc::drm(
      rootl ~ conc,
      data = drc::ryegrass,
      fct = drc::W1.4()
    )
  )
  set_result <- suppressWarnings(exceedance(
    set,
    2,
    estimate = "ecx",
    n_boot = 30,
    resolution = 50,
    seed = 42
  ))
  expect_identical(attr(set_result, "settings")$realisation, "bootstrap")
  expect_equal(set_result$n_draws, c(30L, 30L))
})

test_that("extrapolate extends the bound used in a comparison", {
  skip_if_not_installed("drc")
  fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
  base <- suppressWarnings(exceedance(
    fit,
    15,
    estimate = "ecx",
    n_boot = 30,
    resolution = 50,
    seed = 42,
    x_range = c(0, 5)
  ))
  extended <- suppressWarnings(exceedance(
    fit,
    15,
    estimate = "ecx",
    n_boot = 30,
    resolution = 50,
    seed = 42,
    x_range = c(0, 5),
    extrapolate = 20
  ))
  expect_true(is.na(base$prob[2]))
  expect_equal(c(base$prob_lower[2], base$prob_upper[2]), c(0, 1))
  expect_equal(extended$prob[2], 1)
  expect_equal(extended$prob_lower[2], extended$prob_upper[2])
})

test_that("invalid thresholds and unsupported estimates are refused", {
  pred <- compute_pred(list(rbind(10 - 0:10, 10 - 2 * (0:10))), 0:10)
  expect_error(exceedance(pred, "5"), "threshold")
  expect_error(exceedance(pred, NA_real_), "threshold")
  expect_error(exceedance(pred, Inf), "finite")
  expect_error(exceedance(pred, c(1, 2)), "threshold")
  expect_error(
    exceedance(pred, 5, estimate = "nec"),
    "does not support `estimate"
  )
  expect_error(exceedance(pred, 5, estimate = "ec50"), "arg")
  expect_error(exceedance(pred, 5, draws = FALSE), "draws")
})

test_that("exceedance passes pool to the estimator", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  pred <- toxval_predict(fit, group_var = "Herbicide", n_boot = 50, seed = 1)
  for (method in c("mixture", "mean_estimate", "mean_curve")) {
    result <- suppressWarnings(exceedance(
      pred,
      threshold = 50,
      estimate = "ecx",
      proportion = 0.5,
      pool = method
    ))
    estimates <- suppressWarnings(ecx(
      pred,
      proportion = 0.5,
      pool = method,
      draws = TRUE
    ))
    decreasing <- estimates$direction == "decreasing"
    draws <- estimates$draws[[which(decreasing)]]$value.draw
    expect_equal(
      result$prob[result$direction == "decreasing"],
      mean(draws > 50, na.rm = TRUE),
      info = method
    )
  }
})
test_that("exceedance inherits the bayesnec NSEC reference", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_ecx4param
  record <- attr(fit, "bnec_expand_args")
  record$sig_val <- 0.05
  attr(fit, "bnec_expand_args") <- record
  inherited <- suppressWarnings(exceedance(fit, 1, resolution = 30))
  explicit <- suppressWarnings(exceedance(
    fit,
    1,
    sig_val = 0.05,
    resolution = 30
  ))
  from_prediction <- suppressWarnings(exceedance(
    toxval_predict(fit, resolution = 30),
    1
  ))
  expect_identical(inherited, explicit)
  expect_identical(inherited, from_prediction)
  expect_true(all(inherited$sig_val == 0.05))
})
