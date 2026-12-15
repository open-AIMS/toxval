contrast_pred <- function(a, b) {
  pred <- compute_pred(
    list(a, b),
    0:10,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "group"
  )
  pred$meta$group_counts <- c(A = 1, B = 1)
  pred
}

contrast_row <- function(x, contrast, direction = "decreasing") {
  x[x$direction == direction & x$contrast == contrast, ]
}

test_that("paired contrasts preserve draw positions and group order", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 8), x)
  b <- 10 - outer(5 / c(1, 2, 3, 4), x)
  pred <- contrast_pred(a, b)
  out <- group_contrast(
    pred,
    c("A", "B"),
    type = "direct",
    reference = 5
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_s3_class(out, "toxval")
  expect_identical(
    out$contrast,
    c("ratio", "difference", "ratio", "difference")
  )
  expect_identical(ratio$group_numerator, "A")
  expect_identical(ratio$group_denominator, "B")
  expect_equal(ratio$draws[[1]]$value.draw, rep(2, 4))
  expect_equal(difference$draws[[1]]$value.draw, 1:4)
  expect_equal(ratio$estimate, 2)
  expect_equal(ratio$conf.low, 2)
  expect_equal(ratio$conf.high, 2)
  expect_equal(difference$estimate, 2.5)
  expect_equal(difference$conf.low, 1.075)
  expect_equal(difference$conf.high, 3.925)
  reverse <- group_contrast(
    pred,
    c("B", "A"),
    type = "direct",
    reference = 5
  )
  expect_equal(
    contrast_row(reverse, "ratio")$draws[[1]]$value.draw,
    rep(0.5, 4)
  )
  expect_equal(
    contrast_row(reverse, "difference")$draws[[1]]$value.draw,
    -(1:4)
  )
})

test_that("xform precedes each paired arithmetic operation", {
  x <- 0:10
  pred <- contrast_pred(
    matrix(rep(10 - 5 * x / 2, each = 4), nrow = 4),
    matrix(rep(10 - 5 * x, each = 4), nrow = 4)
  )
  transformed <- group_contrast(
    pred,
    c("A", "B"),
    type = "direct",
    reference = 5,
    xform = log1p
  )
  expect_equal(contrast_row(transformed, "ratio")$estimate, log1p(2) / log1p(1))
  expect_equal(
    contrast_row(transformed, "difference")$estimate,
    log1p(2) - log1p(1)
  )
  source <- ecx(
    pred,
    type = "direct",
    reference = 5,
    draws = TRUE,
    xform = log1p
  )
  expect_identical(group_contrast(source, c("A", "B")), transformed)
  decreasing <- group_contrast(
    pred,
    c("A", "B"),
    type = "direct",
    reference = 5,
    xform = function(value) -value
  )
  expect_equal(contrast_row(decreasing, "ratio")$estimate, 2)
  expect_equal(contrast_row(decreasing, "difference")$estimate, -1)
})

test_that("censored pairs rank above finite contrasts and warn at a limit", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 12.5), x)
  b <- 10 - outer(5 / c(1, 2, 3, 4), x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "25% of paired realisations per row\\); see the `censored` column"
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_equal(ratio$censored, 0.25)
  expect_equal(difference$censored, 0.25)
  expect_equal(ratio$estimate, 2)
  expect_true(is.infinite(ratio$conf.high))
  expect_true(is.infinite(difference$conf.high))
  expect_true(is.infinite(ratio$draws[[1]]$value.draw[4]))
  expect_true(is.infinite(difference$draws[[1]]$value.draw[4]))
})

test_that("one censored contrast limit gives its single share", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 12.5), x)
  b <- rbind(10 - 5 * x, 10 - 5 * x / 2, 10 - 5 * x / 3, 4 - x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  expect_warning(
    group_contrast(source, c("A", "B")),
    "1 row has a reported interval limit among censored contrasts \\(25% of paired realisations\\)"
  )
})

test_that("a censored denominator supplies lower contrast bounds", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 12.5), x)
  b <- 10 - outer(5 / c(1, 2, 3, 4), x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  expect_warning(
    out <- group_contrast(source, c("B", "A")),
    "`censored` column"
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_equal(ratio$draws[[1]]$value.draw, c(0.5, 0.5, 0.5, 0))
  expect_equal(difference$draws[[1]]$value.draw[1:3], -1:-3)
  expect_identical(difference$draws[[1]]$value.draw[4], -Inf)
  expect_equal(ratio$conf.low, 0)
  expect_equal(ratio$conf.high, 0.5)
  expect_identical(difference$conf.low, -Inf)
  expect_equal(ratio$censored, 0.25)
  expect_equal(difference$censored, 0.25)
})

test_that("a decreasing xform reverses the censored difference tail", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 12.5), x)
  b <- 10 - outer(5 / c(1, 2, 3, 4), x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE,
    xform = function(value) -value
  ))
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "`censored` column"
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_identical(ratio$draws[[1]]$value.draw[4], Inf)
  expect_identical(difference$draws[[1]]$value.draw[4], -Inf)
  expect_identical(difference$conf.low, -Inf)
  expect_equal(difference$conf.high, -1)
})

test_that("two censored terms are excluded from both contrasts", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 12.5), x)
  b <- 10 - outer(5 / c(1, 2, 3, 11), x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "25% per row\\); see the `excluded` column"
  )
  for (contrast in c("ratio", "difference")) {
    row <- contrast_row(out, contrast)
    expect_equal(row$excluded, 0.25)
    expect_equal(row$censored, 0)
    expect_true(is.na(row$draws[[1]]$value.draw[4]))
  }
})

test_that("zero denominators exclude ratios without discarding differences", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 8), x)
  b <- rbind(10 - 5 * x, 10 - 5 * x / 2, 10 - 5 * x / 3, 4 - x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  source <- source[source$direction == "decreasing", ]
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "1 row has excluded paired realisations \\(25%\\); see the `excluded` column"
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_equal(ratio$excluded, 0.25)
  expect_equal(ratio$censored, 0)
  expect_true(is.na(ratio$draws[[1]]$value.draw[4]))
  expect_equal(difference$excluded, 0)
  expect_equal(difference$censored, 0)
  expect_equal(difference$draws[[1]]$value.draw[4], 8)

  a[4, ] <- 4 - x
  pair_zero <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  both <- suppressWarnings(group_contrast(pair_zero, c("A", "B")))
  expect_true(is.na(contrast_row(both, "ratio")$draws[[1]]$value.draw[4]))
  expect_equal(contrast_row(both, "difference")$draws[[1]]$value.draw[4], 0)
})

test_that("log of a control-placed zero is not source censoring", {
  x <- 0:10
  a <- 10 - outer(5 / c(2, 4, 6, 8), x)
  b <- rbind(10 - 5 * x, 10 - 5 * x / 2, 10 - 5 * x / 3, 4 - x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    type = "direct",
    reference = 5,
    draws = TRUE,
    xform = log
  ))
  out <- suppressWarnings(group_contrast(source, c("B", "A")))
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_identical(ratio$draws[[1]]$value.draw[4], -Inf)
  expect_identical(difference$draws[[1]]$value.draw[4], -Inf)
  expect_equal(ratio$censored, 0)
  expect_equal(difference$censored, 0)
})

test_that("an excluded source takes precedence over a censored source", {
  x <- 0:10
  a <- rbind(10 - x, 10 - x, 10 - x, 10 - 0.4 * x)
  b <- rbind(10 - x, 10 - x, 10 - x, -x)
  source <- suppressWarnings(ecx(
    contrast_pred(a, b),
    proportion = 0.5,
    draws = TRUE
  ))
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "`excluded` column"
  )
  for (contrast in c("ratio", "difference")) {
    row <- contrast_row(out, contrast)
    expect_equal(row$excluded, 0.25)
    expect_equal(row$censored, 0)
    expect_true(is.na(row$draws[[1]]$value.draw[4]))
  }
})

test_that("missing paired values are excluded and reported", {
  x <- 0:10
  a <- rbind(10 - x, 10 - x, 10 - x, -x)
  b <- matrix(rep(10 - x, each = 4), nrow = 4)
  source <- suppressWarnings(ecx(contrast_pred(a, b), draws = TRUE))
  expect_warning(
    out <- group_contrast(source, c("A", "B")),
    "`excluded` column"
  )
  ratio <- contrast_row(out, "ratio")
  difference <- contrast_row(out, "difference")
  expect_equal(ratio$excluded, 0.25)
  expect_equal(difference$excluded, 0.25)
  expect_true(is.na(ratio$draws[[1]]$value.draw[4]))
  expect_true(is.na(difference$draws[[1]]$value.draw[4]))
})

test_that("daphnids EC50 agrees with EDcomp within method and Monte Carlo error", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    no / total ~ dose,
    curveid = time,
    weights = total,
    data = drc::daphnids,
    fct = drc::LL.2(),
    type = "binomial"
  )
  args <- list(
    object = fit,
    groups = c("24h", "48h"),
    group_var = "time",
    proportion = 0.5,
    x_control = 0,
    seed = 42,
    n_boot = 1000
  )
  from_fit <- suppressWarnings(do.call(group_contrast, args))
  source <- suppressWarnings(ecx(
    fit,
    group_var = "time",
    proportion = 0.5,
    x_control = 0,
    seed = 42,
    n_boot = 1000,
    draws = TRUE
  ))
  from_result <- suppressWarnings(group_contrast(source, c("24h", "48h")))
  expect_identical(from_fit, from_result)
  expect_identical(
    names(from_fit)[1:6],
    c("metric", "direction", "contrast", "estimate", "conf.low", "conf.high")
  )
  ratio <- contrast_row(from_fit, "ratio", direction = "increasing")
  invisible(capture.output(
    delta <- drc::EDcomp(fit, c(50, 50), interval = "delta")
  ))
  # The median differs only by bootstrap Monte Carlo error from the delta estimate.
  expect_equal(ratio$estimate, unname(delta[1, "Estimate"]), tolerance = 0.03)
  # The percentile interval is asymmetric, while the delta interval is symmetric.
  expect_equal(ratio$conf.low, unname(delta[1, "Lower"]), tolerance = 0.25)
  expect_equal(ratio$conf.high, unname(delta[1, "Upper"]), tolerance = 0.25)
  expect_gt(ratio$censored, 0)
  expect_lt(ratio$censored, 0.01)
})

test_that("grouped brms draws support ECx and NSEC contrasts", {
  ec <- suppressWarnings(group_contrast(
    brms_model_2,
    c("1", "2"),
    x_var = "x",
    group_var = "z",
    proportion = c(0.1, 0.5),
    resolution = 40
  ))
  expect_s3_class(ec, "toxval")
  expect_equal(nrow(ec), 8)
  expect_identical(sort(unique(ec$proportion)), c(0.1, 0.5))
  ns <- suppressWarnings(group_contrast(
    brms_model_2,
    c("1", "2"),
    metric = "nsec",
    x_var = "x",
    group_var = "z",
    resolution = 40
  ))
  expect_s3_class(ns, "toxval")
  expect_equal(nrow(ns), 4)
  expect_identical(unique(ns$metric), "nsec")
})

test_that("multivariate grouped brms draws match within each response", {
  source <- suppressWarnings(ecx(
    brms_model_8,
    x_var = "x",
    group_var = "group",
    proportion = 0.1,
    resolution = 80,
    draws = TRUE
  ))
  out <- suppressWarnings(group_contrast(source, c("A", "B")))
  from_fit <- suppressWarnings(group_contrast(
    brms_model_8,
    c("A", "B"),
    x_var = "x",
    group_var = "group",
    proportion = 0.1,
    resolution = 80
  ))
  expect_identical(out, from_fit)
  expect_equal(nrow(out), 8)
  expect_setequal(as.character(unique(out$response)), c("growth", "survival"))
  for (response in c("growth", "survival")) {
    for (direction in c("decreasing", "increasing")) {
      first <- source[
        source$response == response &
          source$direction == direction &
          source$group == "A",
      ]$draws[[1]]
      second <- source[
        source$response == response &
          source$direction == direction &
          source$group == "B",
      ]$draws[[1]]
      for (contrast in c("ratio", "difference")) {
        row <- out[
          out$response == response &
            out$direction == direction &
            out$contrast == contrast,
        ]
        expected <- if (contrast == "ratio") {
          first$value.draw / second$value.draw
        } else {
          first$value.draw - second$value.draw
        }
        if (contrast == "ratio") {
          expected[second$value.draw == 0] <- NA_real_
        }
        expected[is.nan(expected)] <- NA_real_
        expect_equal(nrow(row), 1)
        expect_identical(first$.draw, second$.draw)
        expect_identical(row$draws[[1]]$.draw, first$.draw)
        expect_equal(row$draws[[1]]$value.draw, expected)
      }
    }
  }
  growth <- out[
    out$response == "growth" &
      out$direction == "decreasing" &
      out$contrast == "ratio",
  ]$draws[[1]]$value.draw
  survival <- out[
    out$response == "survival" &
      out$direction == "decreasing" &
      out$contrast == "ratio",
  ]$draws[[1]]$value.draw
  expect_false(isTRUE(all.equal(growth, survival)))

  nsec_source <- suppressWarnings(nsec(
    brms_model_8,
    x_var = "x",
    group_var = "group",
    resolution = 60,
    draws = TRUE
  ))
  nsec_out <- suppressWarnings(group_contrast(nsec_source, c("A", "B")))
  expect_equal(nrow(nsec_out), 8)
  expect_setequal(
    as.character(unique(nsec_out$response)),
    c("growth", "survival")
  )
  for (response in c("growth", "survival")) {
    first <- nsec_source[
      nsec_source$response == response &
        nsec_source$direction == "decreasing" &
        nsec_source$group == "A",
    ]$draws[[1]]$value.draw
    second <- nsec_source[
      nsec_source$response == response &
        nsec_source$direction == "decreasing" &
        nsec_source$group == "B",
    ]$draws[[1]]$value.draw
    ratio <- nsec_out[
      nsec_out$response == response &
        nsec_out$direction == "decreasing" &
        nsec_out$contrast == "ratio",
    ]$draws[[1]]$value.draw
    difference <- nsec_out[
      nsec_out$response == response &
        nsec_out$direction == "decreasing" &
        nsec_out$contrast == "difference",
    ]$draws[[1]]$value.draw
    expected_ratio <- first / second
    expected_ratio[second == 0] <- NA_real_
    expect_equal(ratio, expected_ratio)
    expect_equal(difference, first - second)
  }
})

test_that("grouped glm and drc fit sets support contrasts", {
  x <- rep(0:5, 2)
  group <- factor(rep(c("A", "B"), each = 6))
  y <- c(10, 9, 8, 7, 6, 5, 20, 18, 16, 14, 12, 10) + rep(c(0, 0.2), 6)
  fit <- stats::glm(y ~ x * group, data = data.frame(x, y, group))
  glm_out <- suppressWarnings(group_contrast(
    fit,
    c("A", "B"),
    x_var = "x",
    group_var = "group",
    n_boot = 30,
    seed = 4
  ))
  expect_equal(nrow(glm_out), 4)
  skip_if_not_installed("drc")
  fit_a <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  fit_b <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::W1.4()
  )
  set_out <- suppressWarnings(group_contrast(
    list(LL = fit_a, W1 = fit_b),
    c("Bentazone", "Glyphosate"),
    group_var = "Herbicide",
    n_boot = 30,
    seed = 4
  ))
  expect_equal(nrow(set_out), 4)
  expect_identical(attr(set_out, "settings")$source_class, "drc_set")
})

test_that("invalid groups, ungrouped fits and pooled results are refused", {
  x <- 0:10
  pred <- contrast_pred(rbind(10 - x, 10 - x), rbind(20 - x, 20 - x))
  expect_error(group_contrast(pred, c("A", "A")), "distinct")
  expect_error(group_contrast(pred, c("A", "C")), "groups in the fit")
  ungrouped <- compute_pred(list(rbind(10 - x, 10 - x)), x)
  expect_error(group_contrast(ungrouped, c("A", "B")), "grouped curves")
  source <- ecx(pred, draws = TRUE)
  expect_error(group_contrast(ecx(pred), c("A", "B")), "draws = TRUE")
  expect_error(group_contrast(source, c("A", "B"), xform = log1p), "xform")
  expect_error(group_contrast(source, c("A", "B"), metric = "nsec"), "metric")
  pooled <- ecx(pred, pool = "mixture", draws = TRUE)
  expect_error(group_contrast(pooled, c("A", "B")), "pooled")
  expect_error(
    dplyr::bind_rows(source, group_contrast(source, c("A", "B"))),
    "run settings differ"
  )
})
test_that("group contrast inherits and checks the fitted NSEC reference", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_group_unequal
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- 0.05
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  groups <- fit$levels[1:2]
  inherited <- suppressWarnings(group_contrast(
    fit,
    groups,
    metric = "nsec",
    resolution = 30
  ))
  explicit <- suppressWarnings(group_contrast(
    fit,
    groups,
    metric = "nsec",
    sig_val = 0.05,
    resolution = 30
  ))
  source <- suppressWarnings(nsec(fit, resolution = 30, draws = TRUE))
  from_result <- suppressWarnings(group_contrast(source, groups))
  from_prediction <- suppressWarnings(group_contrast(
    toxval_predict(fit, resolution = 30),
    groups,
    metric = "nsec"
  ))
  expect_identical(inherited, explicit)
  expect_identical(inherited, from_result)
  expect_identical(inherited, from_prediction)
  expect_true(all(inherited$sig_val == 0.05))
  record <- attr(fit$fits[[2]], "bnec_expand_args")
  record$sig_val <- 0.1
  attr(fit$fits[[2]], "bnec_expand_args") <- record
  expect_error(
    suppressWarnings(group_contrast(
      fit,
      groups,
      metric = "nsec",
      resolution = 30
    )),
    "recompute a `toxval` result"
  )
  mixed_source <- suppressWarnings(nsec(fit, resolution = 30, draws = TRUE))
  expect_error(
    group_contrast(mixed_source, groups),
    "recompute a `toxval` result"
  )
})

test_that("a grouped hurdle fit gives an NSEC contrast", {
  skip_if_not_installed("bayesnec")
  fit <- bayesnec_hurdle_plates
  for (part in c("growth", "survival")) {
    record <- attr(fit[[part]], "bnec_expand_args")
    record$sig_val <- 0.05
    attr(fit[[part]], "bnec_expand_args") <- record
  }
  source <- suppressWarnings(nsec(
    fit,
    pool = "none",
    resolution = 30,
    draws = TRUE
  ))
  groups <- as.character(unique(source$group))[1:2]
  from_fit <- suppressWarnings(group_contrast(
    fit,
    groups,
    metric = "nsec",
    resolution = 30
  ))
  from_result <- suppressWarnings(group_contrast(source, groups))
  expect_identical(from_fit, from_result)
  expect_true(all(from_fit$sig_val == 0.05))
  ecx_source <- suppressWarnings(ecx(
    fit,
    pool = "none",
    resolution = 30,
    draws = TRUE
  ))
  ecx_fit <- suppressWarnings(group_contrast(
    fit,
    groups,
    metric = "ecx",
    resolution = 30
  ))
  expect_identical(
    ecx_fit,
    suppressWarnings(group_contrast(ecx_source, groups))
  )
})
