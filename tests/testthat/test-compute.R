# compute_ecx ------------------------------------------------------------------

test_that("compute_ecx returns one row per direction for an ungrouped fit", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- toxval:::compute_ecx(pred)

  expect_s3_class(result, "tbl_df")
  expect_named(
    result,
    c(
      "direction",
      "proportion",
      "type",
      "control",
      "reference",
      "asymptote",
      "no_span",
      "draws"
    )
  )
  expect_identical(result$direction, c("decreasing", "increasing"))
  expect_identical(result$proportion, c(0.10, 0.10))
  expect_identical(result$type, c("absolute", "absolute"))
})

test_that("compute_ecx builds the absolute reference from each realisation's control", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 8 - x_vec)), x_vec)

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_equal(result$control[[1]], c(10, 8))
  expect_equal(result$reference[[1]], c(9, 7.2))
  expect_equal(result$draws[[1]], c(1, 0.8))
})

test_that("compute_ecx returns NA for a direction with no crossing", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_equal(result$draws[[1]], c(1, 0.5))
  expect_identical(result$draws[[2]], c(NA_real_, NA_real_))
})

test_that("compute_ecx takes the increasing absolute reference towards 1 for a proportion", {
  x_vec <- 0:10
  y <- 0.1 + 0.08 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec, family = "beta")

  result <- toxval:::compute_ecx(pred, proportion = 0.50)

  expect_equal(result$reference[[2]], c(0.55, 0.55))
  expect_equal(result$draws[[2]], c(5.625, 5.625))
  expect_identical(result$draws[[1]], c(NA_real_, NA_real_))
})

test_that("compute_ecx takes the increasing absolute reference as a percentage of the control for an unbounded response", {
  # relative deviation, the mirror of the decreasing form
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(20 + x_vec, 10 + x_vec)), x_vec)

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_equal(result$reference[[2]], c(22, 11))
  expect_equal(result$draws[[2]], c(2, 1))
})

test_that("compute_ecx treats a binomial drc fit as a proportion", {
  x_vec <- 0:10
  y <- 0.1 + 0.08 * x_vec
  pred <- compute_pred(
    list(rbind(y, y)),
    x_vec,
    family = "binomial",
    source_class = "drc"
  )

  result <- toxval:::compute_ecx(pred, proportion = 0.50)

  expect_equal(result$reference[[2]], c(0.55, 0.55))
})

test_that("compute_ecx treats a binomial brmsfit as a proportion", {
  x_vec <- 0:10
  y <- 0.2 + 0.05 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec, family = "binomial")

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_equal(result$reference[[2]], c(0.28, 0.28))
  expect_equal(result$reference[[1]], c(0.18, 0.18))
})

test_that("relative deviation uses the control span in both directions", {
  x_vec <- 0:10
  y <- 0.2 + 0.05 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec, family = "beta_binomial")

  result <- toxval:::compute_ecx(
    pred,
    proportion = 0.1,
    type = "relative_deviation"
  )

  expect_equal(result$reference[[1]], c(0.18, 0.18))
  expect_equal(result$reference[[2]], c(0.22, 0.22))
  expect_equal(result$draws[[2]], c(0.4, 0.4))
})

test_that("relative deviation agrees with absolute for an unbounded family", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(20 + x_vec, 10 + x_vec)), x_vec)

  absolute <- toxval:::compute_ecx(pred, type = "absolute")
  relative_deviation <- toxval:::compute_ecx(
    pred,
    type = "relative_deviation"
  )

  expect_identical(relative_deviation$reference, absolute$reference)
  expect_identical(relative_deviation$draws, absolute$draws)
})

test_that("relative deviation excludes a non-positive control in both directions", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(-0.1 + 0.05 * x_vec, 0 + 0.05 * x_vec, 0.2 + 0.05 * x_vec)),
    x_vec,
    family = "beta"
  )

  result <- toxval:::compute_ecx(
    pred,
    proportion = 0.1,
    type = "relative_deviation"
  )

  expect_equal(result$reference[[1]], c(NA, NA, 0.18))
  expect_equal(result$reference[[2]], c(NA, NA, 0.22))
})

test_that("relative deviation can have an increasing reference above one", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.9 + 0.01 * x_vec, 0.9 + 0.01 * x_vec)),
    x_vec,
    family = "beta"
  )

  result <- toxval:::compute_ecx(
    pred,
    proportion = 0.5,
    type = "relative_deviation"
  )

  expect_equal(result$reference[[2]], c(1.35, 1.35))
  expect_identical(result$draws[[2]], c(NA_real_, NA_real_))

  summary <- suppressWarnings(ecx(
    pred,
    proportion = 0.5,
    type = "relative_deviation"
  ))
  expect_equal(summary$censored[2], 1)
  expect_equal(summary$excluded[2], 0)
})

test_that("relative deviation accepts a proportion above one", {
  x_vec <- 0:10
  y <- 0.2 + 0.05 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec, family = "beta")

  result <- toxval:::compute_ecx(
    pred,
    proportion = 1.5,
    type = "relative_deviation"
  )

  expect_equal(result$reference[[2]], c(0.5, 0.5))
  expect_equal(result$draws[[2]], c(6, 6))
})

test_that("compute_ecx takes the upper bound from the family of each response", {
  x_vec <- 0:10
  y <- 0.2 + 0.05 * x_vec
  pred <- compute_pred(
    list(rbind(y, y), rbind(y, y)),
    x_vec,
    keys = data.frame(
      response = factor(
        c("survival", "growth"),
        levels = c("survival", "growth")
      )
    ),
    multi_var = c("survival", "growth"),
    family = c(survival = "bernoulli", growth = "gaussian")
  )

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  # the curves are identical, so the references differ only through the family:
  # extra risk for the bernoulli response, 0.2 + (1 - 0.2) * 0.1, and relative
  # deviation for the gaussian one, 0.2 + 0.2 * 0.1
  expect_equal(result$reference[[2]], c(0.28, 0.28))
  expect_equal(result$reference[[4]], c(0.22, 0.22))
})

test_that("compute_ecx returns an NA absolute reference where the control is at or below 0", {
  # a span of zero or less gives no proportion, in either direction
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(-1 - 0.1 * x_vec, 0 - 0.1 * x_vec, 2 - 0.1 * x_vec)),
    x_vec
  )

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_equal(result$reference[[1]], c(NA, NA, 1.8))
  expect_equal(result$reference[[2]], c(NA, NA, 2.2))
  expect_equal(result$draws[[1]], c(NA, NA, 2))
})

test_that("compute_ecx accepts an absolute proportion above 100 for a response that goes negative", {
  x_vec <- 0:10
  y <- 10 - 2 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  result <- toxval:::compute_ecx(pred, proportion = 1.50)

  expect_equal(result$reference[[1]], c(-5, -5))
  expect_equal(result$draws[[1]], c(7.5, 7.5))
})

test_that("compute_ecx measures the range reference down to the minimum of the curve", {
  x_vec <- 0:10
  y <- 10 - 0.5 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  range <- toxval:::compute_ecx(pred, proportion = 0.10, type = "range")
  absolute <- toxval:::compute_ecx(pred, proportion = 0.10, type = "absolute")

  expect_equal(range$reference[[1]], c(9.5, 9.5))
  expect_equal(range$draws[[1]], c(1, 1))
  expect_equal(absolute$draws[[1]], c(2, 2))
})

test_that("compute_ecx measures the range reference up to the maximum of the curve", {
  x_vec <- 0:10
  y <- 2 + 0.5 * x_vec
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  result <- toxval:::compute_ecx(pred, proportion = 0.20, type = "range")

  expect_equal(result$reference[[2]], c(3, 3))
  expect_equal(result$draws[[2]], c(2, 2))
  # the curve never falls below its control, so there is no span downwards
  expect_identical(result$reference[[1]], c(NA_real_, NA_real_))
  expect_identical(result$draws[[1]], c(NA_real_, NA_real_))
})

test_that("compute_ecx uses proportion as the reference in both directions under direct", {
  x_vec <- 0:4
  y <- c(6, 8, 10, 8, 6)
  pred <- compute_pred(list(rbind(y, y)), x_vec)

  result <- toxval:::compute_ecx(pred, reference = 7, type = "direct")

  expect_equal(result$reference[[1]], c(7, 7))
  expect_equal(result$reference[[2]], c(7, 7))
  expect_equal(result$draws[[1]], c(3.5, 3.5))
  expect_equal(result$draws[[2]], c(0.5, 0.5))
})

test_that("compute_ecx returns rows for each group in the order of keys", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec), rbind(5 - x_vec, 5 - x_vec)),
    x_vec,
    keys = data.frame(group = factor(c("B", "A"), levels = c("B", "A"))),
    group_var = "site"
  )

  result <- toxval:::compute_ecx(pred, proportion = 0.10)

  expect_identical(result$group, factor(c("B", "B", "A", "A"), c("B", "A")))
  expect_identical(result$direction, rep(c("decreasing", "increasing"), 2))
  expect_equal(result$draws[[1]], c(1, 1))
  expect_equal(result$draws[[3]], c(0.5, 0.5))
})

test_that("compute_ecx returns rows for each group and response", {
  x_vec <- 0:10
  y <- rbind(10 - x_vec, 10 - x_vec)
  pred <- compute_pred(
    list(y, y, y, y),
    x_vec,
    keys = data.frame(
      group = factor(c("A", "A", "B", "B")),
      response = factor(c("growth", "survival", "growth", "survival"))
    ),
    group_var = "site",
    multi_var = c("growth", "survival")
  )

  result <- toxval:::compute_ecx(pred)

  expect_identical(nrow(result), 8L)
  expect_identical(
    as.character(result$response),
    rep(c("growth", "growth", "survival", "survival"), 2)
  )
})

test_that("compute_ecx errors when pred is not a toxval_pred", {
  expect_error(
    toxval:::compute_ecx(matrix(1:4, 2)),
    "`pred` must inherit from S3 class 'toxval_pred'"
  )
})

test_that("compute_ecx errors on the relative type without an asymptote", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec)), x_vec)

  expect_error(
    toxval:::compute_ecx(pred, type = "relative"),
    "`type` must not be 'relative' when `object` supplies no asymptote"
  )
})

test_that("a span of zero up to rounding error is excluded", {
  # the increasing asymptote equals the control up to rounding error, above it
  # in some realisations and below it in others
  x_vec <- 0:10
  curve <- 1 - x_vec / 20
  pred <- compute_pred(
    list(rbind(curve, curve, curve, curve)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0.5, 0.5, 0.5, 0.5),
      increasing = 1 + c(1e-15, -1e-15, 1e-15, 0)
    ))
  )

  output <- suppressWarnings(nsec(pred, type = "relative"))
  expect_identical(output$ecnsec[[2]], NA_real_)

  expect_no_warning(ec <- ecx(pred, type = "relative"))
  expect_equal(ec$excluded, c(0, 1))
  expect_true(is.finite(ec$estimate[1]))
})

# compute_nsec -----------------------------------------------------------------

test_that("compute_nsec returns one row per direction for an ungrouped fit", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec)), x_vec)

  result <- toxval:::compute_nsec(pred)

  expect_s3_class(result, "tbl_df")
  expect_named(
    result,
    c(
      "direction",
      "sig_val",
      "type",
      "anchor",
      "reference",
      "control",
      "asymptote",
      "first_change_away",
      "on_no_effect_side",
      "draws",
      "ecnsec"
    )
  )
  expect_identical(result$direction, c("decreasing", "increasing"))
  expect_identical(result$sig_val, c(0.01, 0.01))
  expect_identical(result$type, c("absolute", "absolute"))
})

test_that("the first change and the no-effect side are found for each realisation (#74)", {
  # Reference 5. The first changes by round-off and then falls, the second is
  # flat, the third rises above the reference, and the fourth falls across a
  # missing value.
  curve <- rbind(
    c(4, 4 + 1e-12, rep(3, 9)),
    rep(4, 11),
    c(4, rep(6, 10)),
    c(4, NA, rep(3, 9))
  )

  expect_identical(
    toxval:::first_change_away_by_row(curve, "decreasing"),
    c(FALSE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    toxval:::first_change_away_by_row(curve, "increasing"),
    c(TRUE, TRUE, FALSE, TRUE)
  )
  expect_identical(
    toxval:::on_no_effect_side_by_row(curve, 5, "decreasing"),
    c(FALSE, FALSE, TRUE, FALSE)
  )
  expect_identical(
    toxval:::on_no_effect_side_by_row(curve, 5, "increasing"),
    c(TRUE, TRUE, TRUE, TRUE)
  )
})

test_that("compute_nsec takes the reference from quantiles of the control realisations", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(result$control[[1]], c(9, 10, 11))
  expect_equal(result$reference, c(9.5, 10.5))
})

test_that("compute_nsec takes the component reference within each model", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec, 12 - x_vec)),
    x_vec
  )
  pred$meta$draw_model <- c("a", "a", "b", "b")

  result <- toxval:::compute_nsec(pred, anchor = "component")

  expect_identical(result$anchor, c("component", "component"))
  expect_equal(result$reference[[1]], c(9.01, 9.01, 11.01, 11.01))
  expect_equal(result$reference[[2]], c(9.99, 9.99, 11.99, 11.99))
  # each realisation crosses its own model's reference
  expect_equal(result$draws[[1]][c(2, 4)], c(0.99, 0.99))
})

test_that("compute_nsec takes the component reference over every draw of each model", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec, 12 - x_vec)),
    x_vec
  )
  pred$meta$draw_model <- c("a", "a", "b", "b")
  # each model has a lower control in a draw left out of the average
  pred$meta$model_control <- list(list(a = c(8, 9, 10), b = c(10, 11, 12)))

  result <- toxval:::compute_nsec(pred, anchor = "component")

  expect_equal(result$reference[[1]], c(8.02, 8.02, 10.02, 10.02))
  expect_equal(result$reference[[2]], c(9.98, 9.98, 11.98, 11.98))
  expect_equal(result$draws[[1]], c(0.98, 1.98, 0.98, 1.98))
})

test_that("compute_nsec pools the model reference over every model", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec, 12 - x_vec)),
    x_vec
  )
  pred$meta$draw_model <- c("a", "a", "b", "b")

  result <- toxval:::compute_nsec(pred)

  expect_identical(result$anchor, c("model", "model"))
  expect_equal(result$reference, c(9.03, 11.97))
  expect_equal(result$draws[[1]][c(2, 4)], c(0.97, 2.97))
})

test_that("the compute functions name a model with no asymptote under relative", {
  x_vec <- 0:10
  curve <- 10 - x_vec / 2
  pred <- compute_pred(
    list(rbind(curve, curve, curve)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0, 0, NA),
      increasing = rep(NA_real_, 3)
    ))
  )
  pred$meta$draw_model <- c("a", "a", "b")

  for (compute in list(toxval:::compute_ecx, toxval:::compute_nsec)) {
    warnings <- character()
    withCallingHandlers(
      compute(pred, type = "relative"),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    # no model has an increasing asymptote, so none is named for it
    expect_identical(
      warnings,
      paste0(
        "Under `type = \"relative\"` the decreasing asymptote is undefined ",
        "for 'b', so its realisations are excluded and the other models are ",
        "averaged."
      )
    )
  }
})

test_that("compute_nsec finds the decreasing crossing of each realisation", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  # the first realisation starts below the reference, so never crosses it
  expect_equal(result$draws[[1]], c(NA, 0.5, 1.5))
  expect_identical(result$draws[[2]], c(NA_real_, NA_real_, NA_real_))
})

test_that("compute_nsec finds the increasing crossing of each realisation", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.1 + 0.05 * x_vec, 0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(result$reference, c(0.15, 0.25))
  expect_equal(result$draws[[2]], c(3, 1, NA))
  expect_identical(result$draws[[1]], c(NA_real_, NA_real_, NA_real_))
})

test_that("compute_nsec computes the absolute ecnsec against 0 when decreasing", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(result$ecnsec[[1]], c(-0.0556, 0.05, 0.13636), tolerance = 0.001)
})

test_that("compute_nsec computes the absolute ecnsec against 1 when increasing for a proportion", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.1 + 0.05 * x_vec, 0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec)),
    x_vec,
    family = "beta"
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(
    result$ecnsec[[2]],
    c(0.16667, 0.0625, -0.07143),
    tolerance = 0.001
  )
})

test_that("relative deviation ecnsec is the inverse of its ECx reference", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.1 + 0.05 * x_vec, 0.2 + 0.05 * x_vec, 0.3 + 0.05 * x_vec)),
    x_vec,
    family = "beta"
  )

  nsec_rows <- toxval:::compute_nsec(
    pred,
    sig_val = 0.25,
    type = "relative_deviation"
  )
  expect_equal(nsec_rows$ecnsec[[2]], c(1.5, 0.25, -1 / 6))
  expect_equal(nsec_rows$ecnsec[[1]], c(-0.5, 0.25, 0.5))

  references <- toxval:::ecx_reference(
    pred$curves[[1]],
    nsec_rows$ecnsec[[2]][2],
    "relative_deviation",
    upper = 1
  )
  expect_equal(references$increasing[2], nsec_rows$reference[2])
})

test_that("compute_nsec computes the absolute ecnsec against the control when increasing for an unbounded response", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(
    result$ecnsec[[2]],
    c(0.16667, 0.05, -0.04545),
    tolerance = 0.001
  )
})

# A span of zero or less gives no proportion, so `ecnsec` is NA rather than
# Inf or NaN (#62)
test_that("compute_nsec returns an NA ecnsec only for the draws of a proportion whose control is at or above 1 when increasing", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(0.5 + 0.1 * x_vec, 1 + 0.1 * x_vec, 2 + 0.1 * x_vec)),
    x_vec,
    family = "beta"
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(result$reference[2], 1.5)
  expect_equal(result$ecnsec[[2]], c(2, NA, NA))
})

# A span of zero or less gives no proportion (#62)
test_that("compute_nsec returns an NA ecnsec when the control is at or below 0 when decreasing", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(-1 - 0.1 * x_vec, 0 - 0.1 * x_vec, 2 - 0.1 * x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_equal(result$reference[1], -0.5)
  expect_equal(result$ecnsec[[1]], c(NA, NA, 1.25))
})

test_that("compute_nsec computes the range ecnsec against the minimum of the curve", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25, type = "range")

  expect_equal(result$ecnsec[[1]], c(-0.05, 0.05, 0.15))
})

# A span of zero or less gives no proportion (#62)
test_that("compute_nsec returns an NA range ecnsec when the curve has no span in that direction", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)),
    x_vec
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25, type = "range")

  # each curve is decreasing, so its maximum is its control
  expect_identical(result$ecnsec[[2]], c(NA_real_, NA_real_, NA_real_))
})

test_that("compute_nsec errors on the direct type", {
  # its ecnsec would be the reference itself, already reported
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(9 - x_vec, 10 - x_vec)), x_vec)

  expect_error(
    toxval:::compute_nsec(pred, type = "direct"),
    "`type` must not be 'direct' for an NSEC"
  )
})

test_that("compute_nsec takes a separate reference for each group", {
  x_vec <- 0:10
  y <- rbind(9 - x_vec, 10 - x_vec, 11 - x_vec)
  pred <- compute_pred(
    list(y, y / 2),
    x_vec,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "site"
  )

  result <- toxval:::compute_nsec(pred, sig_val = 0.25)

  expect_identical(result$group, factor(c("A", "A", "B", "B")))
  expect_equal(result$reference, c(9.5, 10.5, 4.75, 5.25))
  expect_equal(result$draws[[3]], c(NA, 0.5, 1.5))
})

# 0.5 and above would put the decreasing reference at or above the increasing
# one (#62)
test_that("compute_nsec errors when sig_val is not below 0.5", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec)), x_vec)

  expect_error(
    toxval:::compute_nsec(pred, sig_val = 0.5),
    "`sig_val` must be less than 0.5, not 0.5."
  )
})
