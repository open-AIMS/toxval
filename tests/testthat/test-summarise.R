# The hand-built curves below are chosen so each crossing is known exactly.
# `prob_vals = c(0.5, 0, 1)` reports the median and the extremes of two
# realisations, so every expected value can be read off the curves.
all_quantiles <- c(0.5, 0, 1)

# columns --------------------------------------------------------------------

test_that("summarise_metric returns a toxval tibble with the ecx columns", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(compute_ecx(pred), pred, "ecx")

  expect_s3_class(result, "toxval")
  expect_named(
    result,
    c(
      "metric",
      "direction",
      "estimate",
      "conf.low",
      "conf.high",
      "proportion",
      "type",
      "control",
      "reference",
      "asymptote",
      "censored",
      "excluded"
    )
  )
  expect_identical(result$metric, c("ecx", "ecx"))
  expect_identical(result$direction, c("decreasing", "increasing"))
})

test_that("summarise_metric returns the nsec columns, with the ecnsec summary", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(compute_nsec(pred), pred, "nsec")

  expect_named(
    result,
    c(
      "metric",
      "direction",
      "estimate",
      "conf.low",
      "conf.high",
      "sig_val",
      "type",
      "anchor",
      "control",
      "reference",
      "asymptote",
      "ecnsec",
      "ecnsec.low",
      "ecnsec.high",
      "censored",
      "excluded"
    )
  )
  expect_identical(result$metric, c("nsec", "nsec"))
})

test_that("summarise_metric puts the key columns after direction", {
  x_vec <- 0:10
  curve <- rbind(10 - x_vec, 10 - 2 * x_vec)

  pred <- compute_pred(
    list(curve, curve, curve, curve),
    x_vec,
    keys = data.frame(
      group = factor(c("A", "A", "B", "B")),
      response = factor(c("growth", "survival", "growth", "survival"))
    ),
    group_var = "site",
    multi_var = c("growth", "survival")
  )

  result <- summarise_metric(compute_ecx(pred), pred, "ecx")

  expect_identical(
    names(result)[1:4],
    c("metric", "direction", "group", "response")
  )
  expect_identical(result$group, factor(rep(c("A", "B"), each = 4)))
  expect_identical(
    result$response,
    factor(rep(rep(c("growth", "survival"), each = 2), times = 2))
  )
})

# the summary ----------------------------------------------------------------

test_that("summarise_metric takes quantiles of the crossings", {
  x_vec <- 0:10
  # EC10 references 9 for both; crossings at 1 and 0.5
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    prob_vals = all_quantiles
  )

  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 0.75, conf.low = 0.5, conf.high = 1)
  )
})

test_that("censored quantiles use observed order statistics", {
  n <- 100L
  row <- dplyr::tibble(
    direction = "decreasing",
    type = "absolute",
    draws = list(c(1:9, rep(NA_real_, n - 9L))),
    control = list(rep(10, n)),
    reference = list(rep(5, n)),
    asymptote = list(rep(NA_real_, n))
  )

  result <- toxval:::summarise_row(
    row,
    x_control = 0,
    x_max = 10,
    prob_vals = c(0.5, 0.025, 0.975),
    xform = identity,
    censored_at = Inf
  )

  expect_equal(result$estimates$conf.low, 3)
  expect_equal(result$estimates$estimate, 10)
  expect_true(result$censored)
  expect_identical(result$n_censored, 91L)
})

test_that("summarise_metric reports the central control and reference", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 8 - x_vec)), x_vec)

  result <- summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    prob_vals = all_quantiles
  )

  expect_equal(result$control, c(9, 9))
  expect_equal(result$reference[1], median(c(9, 7.2)))
})

test_that("summarise_metric returns NA where no realisation crosses", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  expect_no_warning(
    result <- summarise_metric(compute_ecx(pred), pred, "ecx")
  )

  expect_identical(
    unlist(result[2, c("estimate", "conf.low", "conf.high")]),
    c(estimate = NA_real_, conf.low = NA_real_, conf.high = NA_real_)
  )
})

test_that("summarise_metric returns NA where no realisation crosses, including one past the reference at the control", {
  x_vec <- 0:10
  # The increasing NSEC reference is the 99% quantile of the controls, 9.98.
  # The first control, 10, already lies above it, but that realisation falls,
  # away from the increasing effect, and below the reference, so it is
  # censored (#74). The other two never rise and are censored. None crosses.
  pred <- compute_pred(list(rbind(10 - x_vec, 9 - x_vec, 8 - x_vec)), x_vec)

  expect_no_warning(
    result <- summarise_metric(compute_nsec(pred), pred, "nsec", draws = TRUE)
  )

  expect_identical(result$draws[[2]]$value.draw, c(Inf, Inf, Inf))
  expect_identical(
    unlist(result[2, c("estimate", "conf.low", "conf.high")]),
    c(estimate = NA_real_, conf.low = NA_real_, conf.high = NA_real_)
  )
})

test_that("summarise_metric places a realisation already past the reference at x_control", {
  x_vec <- 1:10
  # `direct` reference 5: the first crosses at 5, the second starts at 3.9
  pred <- compute_pred(list(rbind(10 - x_vec, 4 - x_vec / 10)), x_vec)

  result <- summarise_metric(
    compute_ecx(pred, reference = 5, type = "direct"),
    pred,
    "ecx",
    prob_vals = all_quantiles
  )

  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 3, conf.low = 1, conf.high = 5)
  )
})

# Ten realisations that start at 4, past a decreasing NSEC reference of 5 at the
# control, and 29 that start at 6 and cross 5 at 2. With `sig_val = 0.25` the
# reference, the 0.25 quantile of the 39 controls, is 0.5 * 4 + 0.5 * 6 = 5.
# Decreasing, towards the effect is falling and the no-effect side is above 5.
# The mirror image about 5 gives the increasing cases, against the 0.75
# quantile, which is also 5. Each row is named for its case; the first two
# cross in the direction sought, at 2.5 and 3.5.
past_at_control <- function(x_vec) {
  rbind(
    crosses = c(4, 6, 6, rep(4, 8)),
    dips_then_crosses = c(4, 3.5, 6, 6, rep(4, 7)),
    towards = 4 - x_vec / 10,
    flat_then_towards = c(4, 4, 4, rep(3, 8)),
    round_off_away_then_towards = c(4, 4 + 1e-12, rep(3, 9)),
    hormetic = c(4, 4.5, 4.8, 4.5, 3, 2, 1, 0, 0, 0, 0),
    away_never_leaves = c(4, rep(4.5, 10)),
    towards_then_leaves = c(4, rep(3, 8), 6, 6),
    round_off_away_then_towards_leaves = c(4, 4 + 1e-12, rep(3, 7), 6, 6),
    away_leaves = c(4, rep(6, 10)),
    matrix(6 - x_vec / 2, nrow = 29, ncol = length(x_vec), byrow = TRUE)
  )
}
past_at_control_expected <- c(2.5, 3.5, rep(0, 7), Inf, rep(2, 29))

test_that("nsec effects use the assigned concentration in both directions and all types", {
  x_vec <- 0:10
  curves <- past_at_control(x_vec)
  n <- nrow(curves)
  cases <- list(
    decreasing = curves,
    increasing = 10 - curves
  )

  for (direction in names(cases)) {
    pred <- compute_pred(
      list(cases[[direction]]),
      x_vec,
      asymptote = list(list(decreasing = rep(0, n), increasing = rep(10, n)))
    )
    for (type in c("absolute", "relative", "range")) {
      rows <- compute_nsec(pred, sig_val = 0.25, type = type)
      result <- suppressWarnings(nsec(
        pred,
        sig_val = 0.25,
        type = type,
        draws = TRUE
      ))
      i <- match(direction, result$direction)
      values <- result$draws[[i]]$value.draw
      effects <- result$draws[[i]]$ecnsec.draw

      expect_equal(values, past_at_control_expected)
      expect_identical(effects[3:9], rep(0, 7))
      expect_equal(effects[2], rows$ecnsec[[i]][2])
      expect_lt(effects[2], 0)
      if (type == "range") {
        expect_identical(effects[10], Inf)
      } else {
        expect_equal(effects[10], rows$ecnsec[[i]][10])
        expect_lt(effects[10], 0)
      }
      expect_equal(result$reference[i], 5)
      expect_equal(result$censored[i], 1 / 39)
      expect_equal(result$excluded[i], 0)
      expect_equal(result$ecnsec[i], stats::median(effects, na.rm = TRUE))
    }
  }
})

test_that("range effects censor no crossing and no span in both directions", {
  x_vec <- 0:10
  curves <- rbind(
    rep(4, 11),
    5 - 0.1 * x_vec,
    6 - 0.05 * x_vec,
    rep(7, 11)
  )
  for (direction in c("decreasing", "increasing")) {
    pred <- compute_pred(
      list(if (direction == "decreasing") curves else 10 - curves),
      x_vec,
      asymptote = list(list(decreasing = rep(0, 4), increasing = rep(10, 4)))
    )
    for (type in c("absolute", "relative", "range")) {
      raw <- compute_nsec(pred, sig_val = 0.25, type = type)
      result <- suppressWarnings(nsec(
        pred,
        sig_val = 0.25,
        type = type,
        prob_vals = c(0.5, 0, 1),
        draws = TRUE
      ))
      i <- match(direction, result$direction)
      expect_equal(result$draws[[i]]$value.draw, c(0, 2.5, Inf, Inf))
      effect <- result$draws[[i]]$ecnsec.draw
      expect_identical(effect[1], 0)
      if (type == "range") {
        expect_equal(raw$ecnsec[[i]][3], 2.5)
        expect_true(is.na(raw$ecnsec[[i]][4]))
        expect_equal(effect[2], 0.25)
        expect_identical(effect[3:4], c(Inf, Inf))
        expect_equal(result$ecnsec[i], 0.25)
        expect_identical(result$ecnsec.high[i], 1)
      } else {
        expect_equal(effect[3:4], raw$ecnsec[[i]][3:4])
        expect_true(all(is.finite(effect[3:4])))
      }
    }
  }
})

test_that("a range effect above one is censored without changing its NSEC", {
  for (direction in c("decreasing", "increasing")) {
    row <- dplyr::tibble(
      direction = direction,
      type = "range",
      draws = list(c(1, 2, 3)),
      control = list(c(4, 5, 6)),
      reference = list(4.75),
      asymptote = list(rep(NA_real_, 3)),
      first_change_away = list(rep(FALSE, 3)),
      on_no_effect_side = list(rep(FALSE, 3)),
      ecnsec = list(c(0, 0.25, 2.5))
    )
    result <- toxval:::summarise_row(
      row,
      x_control = 0,
      x_max = 10,
      prob_vals = c(0.5, 0, 1),
      xform = identity,
      censored_at = Inf
    )

    expect_identical(result$draws$value.draw, c(1, 2, 3))
    expect_identical(result$draws$ecnsec.draw, c(0, 0.25, Inf))
    expect_equal(
      unlist(result$descriptors[c("ecnsec", "ecnsec.low", "ecnsec.high")]),
      c(ecnsec = 0.25, ecnsec.low = 0, ecnsec.high = 1)
    )
    expect_identical(result$n_censored, 0L)
  }
})

test_that("summarise_metric censors a decreasing NSEC realisation past the reference that changes away and leaves (#74)", {
  x_vec <- 0:10
  pred <- compute_pred(list(past_at_control(x_vec)), x_vec)

  expect_warning(
    result <- summarise_metric(
      compute_nsec(pred, sig_val = 0.25),
      pred,
      "nsec",
      prob_vals = all_quantiles,
      draws = TRUE
    ),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )

  expect_equal(result$reference[1], 5)
  expect_equal(result$draws[[1]]$value.draw, past_at_control_expected)
  expect_equal(result$censored[1], 1 / 39)
})

test_that("summarise_metric censors an increasing NSEC realisation past the reference that changes away and leaves (#74)", {
  x_vec <- 0:10
  pred <- compute_pred(list(10 - past_at_control(x_vec)), x_vec)

  expect_warning(
    result <- summarise_metric(
      compute_nsec(pred, sig_val = 0.25),
      pred,
      "nsec",
      prob_vals = all_quantiles,
      draws = TRUE
    ),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )

  expect_equal(result$reference[2], 5)
  expect_equal(result$draws[[2]]$value.draw, past_at_control_expected)
  expect_equal(result$censored[2], 1 / 39)
})

test_that("summarise_metric places an ECx realisation past the reference at x_control for every type (#74)", {
  x_vec <- 0:10
  curves <- past_at_control(x_vec)
  n <- nrow(curves)
  asymptote <- list(list(decreasing = rep(0, n), increasing = rep(20, n)))
  pred <- compute_pred(
    list(curves),
    x_vec,
    asymptote = asymptote
  )
  mirror <- compute_pred(
    list(10 - curves),
    x_vec,
    asymptote = asymptote
  )

  # Under `direct` every realisation past 5 at the control without a crossing
  # takes x_control, including the one the NSEC censors.
  for (case in list(list(pred, 1), list(mirror, 2))) {
    result <- suppressWarnings(summarise_metric(
      compute_ecx(case[[1]], reference = 5, type = "direct"),
      case[[1]],
      "ecx",
      draws = TRUE
    ))
    expect_equal(
      result$draws[[case[[2]]]]$value.draw,
      c(2.5, 3.5, rep(0, 8), rep(2, 29))
    )
  }

  # Under the other types no control is past its own reference, so every
  # realisation takes its crossing or is censored.
  for (type in c("absolute", "relative", "range")) {
    rows <- compute_ecx(pred, type = type)
    result <- suppressWarnings(
      summarise_metric(rows, pred, "ecx", draws = TRUE)
    )
    for (i in 1:2) {
      crossings <- rows$draws[[i]]
      crossings[is.na(crossings)] <- Inf
      expect_identical(result$draws[[i]]$value.draw, crossings)
    }
  }
})

test_that("summarise_metric reports a censored upper quantile at the highest concentration", {
  x_vec <- 0:10
  # the second realisation reaches its EC10 reference of 9 only at x = 20
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec / 20)), x_vec)

  expect_warning(
    result <- summarise_metric(
      compute_ecx(pred),
      pred,
      "ecx",
      prob_vals = all_quantiles
    ),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )

  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 1, conf.low = 1, conf.high = 10)
  )
  expect_equal(result$censored[1], 0.5)
})

test_that("summarise_metric does not warn when no reported quantile is censored", {
  x_vec <- 0:10
  # 1 of 80 realisations is censored, beyond the reported 2.5% to 97.5%
  slopes <- seq(0.2, 2, length.out = 79)
  curves <- rbind(
    t(vapply(slopes, function(a) 10 - a * x_vec, numeric(11))),
    10 - x_vec / 20
  )
  pred <- compute_pred(list(curves), x_vec)
  rows <- compute_ecx(pred)

  expect_no_warning(
    result <- summarise_metric(rows[1, ], pred, "ecx")
  )
  expect_lt(result$conf.high, 10)
  expect_equal(result$censored, 1 / 80)
  expect_equal(result$excluded, 0)
})

test_that("summarise_metric excludes a realisation with no reference and warns", {
  x_vec <- 0:10
  # the second control is negative, so its absolute reference is NA
  pred <- compute_pred(list(rbind(10 - x_vec, rep(-1, 11))), x_vec)

  expect_warning(
    result <- summarise_metric(
      compute_ecx(pred),
      pred,
      "ecx",
      prob_vals = all_quantiles
    ),
    regexp = "2 rows have excluded realisations \\(50% per row\\)"
  )

  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 1, conf.low = 1, conf.high = 1)
  )
  expect_equal(result$excluded, c(0.5, 0.5))
})

test_that("summarise_metric counts affected rows in the warning", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec), rbind(10 - x_vec, 10 - x_vec / 20)),
    x_vec,
    keys = data.frame(group = factor(c("A", "B"))),
    group_var = "site"
  )

  expect_warning(
    summarise_metric(
      compute_ecx(pred),
      pred,
      "ecx",
      prob_vals = all_quantiles
    ),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )
})

test_that("shares match the censored and excluded draws for every row", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec / 20, rep(-1, 11))),
    x_vec
  )
  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred, proportion = c(0.1, 0.5)),
    pred,
    "ecx",
    draws = TRUE
  ))

  expect_equal(
    result$censored,
    vapply(result$draws, function(d) mean(is.infinite(d$value.draw)), 0.0)
  )
  expect_equal(
    result$excluded,
    vapply(result$draws, function(d) mean(is.na(d$value.draw)), 0.0)
  )
  expect_identical(result$proportion, c(0.1, 0.1, 0.5, 0.5))
})

test_that("a wholly excluded direction is silent only when its pair has an estimate", {
  x_vec <- 0:10
  falling <- compute_pred(
    list(rbind(10 - x_vec, 10 - 2 * x_vec)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0, 0),
      increasing = c(NA_real_, NA_real_)
    ))
  )
  expect_no_warning(
    one_way <- summarise_metric(
      compute_ecx(falling, type = "relative", proportion = c(0.1, 0.5)),
      falling,
      "ecx"
    )
  )
  expect_equal(one_way$excluded, c(0, 1, 0, 1))
  expect_true(all(is.na(one_way$estimate[c(2, 4)])))

  no_reference <- compute_pred(list(rbind(rep(-1, 11), rep(-2, 11))), x_vec)
  warnings <- character()
  both <- withCallingHandlers(
    summarise_metric(compute_ecx(no_reference), no_reference, "ecx"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(both$excluded, c(1, 1))
  expect_length(warnings, 1)
  expect_match(
    warnings,
    "2 rows have excluded realisations \\(100% per row\\)"
  )
  expect_match(warnings, "`excluded` column")
  expect_false(grepl("x_range", warnings, fixed = TRUE))
})

test_that("partial exclusion warns in one line per kind", {
  x_vec <- 0:10
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - x_vec / 20, rep(-1, 11))),
    x_vec
  )
  warnings <- character()
  result <- withCallingHandlers(
    summarise_metric(compute_ecx(pred), pred, "ecx", draws = TRUE),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(warnings, 1)
  lines <- strsplit(warnings, "\n", fixed = TRUE)[[1]]
  expect_length(lines, 2)
  expect_match(
    lines[1],
    "1 row has a reported interval limit at the evaluated range boundary"
  )
  expect_match(lines[1], "33.3% of its realisations", fixed = TRUE)
  expect_match(lines[1], "see the `censored` column", fixed = TRUE)
  expect_match(
    lines[2],
    "2 rows have excluded realisations \\(33.3% per row\\).*`excluded` column"
  )
  expect_match(
    lines[2],
    "because their controls were non-finite or their references were undefined",
    fixed = TRUE
  )
  expect_match(lines[1], "wider `x_range`", fixed = TRUE)
  expect_false(grepl("x_range", lines[2], fixed = TRUE))
  expect_equal(result$excluded, c(1 / 3, 1 / 3))
})

test_that("censored warning share range covers only flagged rows", {
  result <- data.frame(
    metric = rep("ecx", 3),
    censored = c(0.2, 0.3, 0.9),
    excluded = c(0, 0, 0)
  )
  summaries <- list(
    list(censored = TRUE),
    list(censored = TRUE),
    list(censored = FALSE)
  )
  expect_warning(
    warn_censored(result, "metric", summaries),
    "2 rows have.*20% to 30% of realisations per row"
  )
  expect_identical(format_share_range(c(0.5, 0.5)), "50%")
  expect_identical(format_share(0), "0%")
  expect_identical(format_share(1), "100%")
  expect_identical(format_share(0.00001), "<0.1%")
  expect_identical(format_share(0.99999), ">99.9%")
})

test_that("excluded warning share range covers only flagged rows", {
  result <- data.frame(
    metric = rep("nsec", 3),
    censored = c(0, 0, 0),
    excluded = c(0.00001, 0.99999, 0)
  )
  summaries <- rep(list(list(censored = FALSE)), 3)
  expect_warning(
    warn_censored(result, "metric", summaries),
    "2 rows have excluded realisations \\(<0.1% to >99.9% per row\\)"
  )
})

test_that("one-row excluded warning gives its single share", {
  result <- data.frame(
    metric = rep("nsec", 2),
    censored = c(0, 0),
    excluded = c(0.25, 0)
  )
  summaries <- rep(list(list(censored = FALSE)), 2)
  expect_warning(
    warn_censored(result, "metric", summaries),
    "1 row has excluded realisations \\(25%\\) because their controls were non-finite"
  )
})

test_that("summarise_metric summarises control over the realisations not excluded", {
  x_vec <- 0:10
  # under `relative` the first realisation has no increasing asymptote and the
  # second no decreasing one, so each row excludes a different realisation
  pred <- compute_pred(
    list(rbind(10 - x_vec, 8 + x_vec)),
    x_vec,
    asymptote = list(list(decreasing = c(0, NA), increasing = c(NA, 20)))
  )

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred, type = "relative"),
    pred,
    "ecx"
  ))

  expect_identical(result$direction, c("decreasing", "increasing"))
  expect_equal(result$control, c(10, 8))
})

test_that("summarise_metric gives NA control where every realisation is excluded", {
  x_vec <- 0:10
  # under `relative` no realisation has an increasing asymptote
  pred <- compute_pred(
    list(rbind(10 - x_vec, 10 - 2 * x_vec)),
    x_vec,
    asymptote = list(list(
      decreasing = c(0, 0),
      increasing = c(NA_real_, NA_real_)
    ))
  )

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred, type = "relative"),
    pred,
    "ecx"
  ))

  expect_identical(result$control[2], NA_real_)
  expect_identical(result$reference[2], NA_real_)
  expect_identical(result$estimate[2], NA_real_)
  expect_equal(result$excluded, c(0, 1))
})

test_that("summarise_metric censors a realisation with no span under range", {
  x_vec <- 0:10
  # the second realisation is flat, so it never falls below its control
  pred <- compute_pred(list(rbind(10 - x_vec, rep(10, 11))), x_vec)

  warnings <- character()
  result <- withCallingHandlers(
    summarise_metric(
      compute_ecx(pred, type = "range"),
      pred,
      "ecx",
      draws = TRUE
    ),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_identical(result$draws[[1]]$value.draw[[2]], Inf)
  expect_equal(result$reference[[1]], 9)
  expect_match(
    warnings,
    "1 row has a reported interval limit at the evaluated range boundary",
    all = FALSE
  )
  expect_no_match(warnings, "`excluded` column")
})

test_that("summarise_metric keeps excluding a span of zero outside range", {
  x_vec <- 0:10
  # under `absolute` a control of 0 has no decreasing span
  pred <- compute_pred(list(rbind(10 - x_vec, 0 - x_vec)), x_vec)

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    draws = TRUE
  ))

  expect_identical(result$draws[[1]]$value.draw[[2]], NA_real_)
})

test_that("summarise_metric sets control to NA under direct", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(
    compute_ecx(pred, reference = 5, type = "direct"),
    pred,
    "ecx"
  )

  expect_identical(result$control, c(NA_real_, NA_real_))
  expect_identical(result$reference, c(5, 5))
})

# xform ----------------------------------------------------------------------

test_that("summarise_metric applies xform before summarising", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    prob_vals = all_quantiles,
    xform = function(x) x^2
  )

  # the median of 1 and 0.25, not the square of the median of 1 and 0.5
  expect_equal(result$estimate[1], 0.625)
})

test_that("summarise_metric reports a censored quantile as xform of the highest concentration", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec / 20)), x_vec)

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    prob_vals = all_quantiles,
    xform = function(x) x * 10
  ))

  expect_equal(result$conf.high[1], 100)
})

test_that("summarise_metric ranks a censored ECx realisation lowest under a decreasing xform (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x_vec)), x_vec)
  rows <- compute_ecx(pred, reference = 5, type = "direct")
  cols <- c("estimate", "conf.low", "conf.high")

  ident <- suppressWarnings(summarise_metric(rows, pred, "ecx"))
  expect_warning(
    neg <- summarise_metric(rows, pred, "ecx", xform = function(x) -x),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )

  expect_equal(
    unlist(ident[1, cols]),
    c(estimate = 6, conf.low = 1, conf.high = 10)
  )
  expect_equal(
    unlist(neg[1, cols]),
    c(estimate = -6, conf.low = -10, conf.high = -1)
  )
  expect_equal(neg$censored[1], 3 / 11)
})

test_that("summarise_metric ranks a censored NSEC realisation lowest under a decreasing xform (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_nsec_curves(x_vec)), x_vec)
  rows <- compute_nsec(pred)
  cols <- c("estimate", "conf.low", "conf.high")

  ident <- suppressWarnings(summarise_metric(rows, pred, "nsec"))
  expect_warning(
    neg <- summarise_metric(rows, pred, "nsec", xform = function(d) 3.5 - d),
    regexp = "1 row has a reported interval limit at the evaluated range boundary"
  )

  # the first realisation takes x_control, 0
  expect_equal(
    unlist(ident[1, cols]),
    c(estimate = 5, conf.low = 0, conf.high = 10)
  )
  expect_equal(
    unlist(neg[1, cols]),
    c(estimate = -1.5, conf.low = -6.5, conf.high = 3.5)
  )
  expect_equal(neg$censored[1], 3 / 11)
  expect_equal(neg$ecnsec, ident$ecnsec)
})

test_that("summarise_metric keeps the order under an increasing nonlinear xform (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(censored_ecx_curves(x_vec)), x_vec)

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred, reference = 5, type = "direct"),
    pred,
    "ecx",
    xform = exp,
    draws = TRUE
  ))

  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = exp(6), conf.low = exp(1), conf.high = exp(10))
  )
  expect_identical(result$draws[[1]]$value.draw[9:11], rep(Inf, 3))
})

test_that("summarise_metric does not censor a quantile that xform maps to an infinite value (#69)", {
  x_vec <- 0:10
  # The first two realisations start below the `direct` reference of 5, so
  # they take x_control, 0, which log() maps to -Inf.
  curves <- rbind(
    4 - x_vec / 10,
    4 - x_vec / 10,
    censored_ecx_curves(x_vec)[-(1:2), ]
  )
  pred <- compute_pred(list(curves), x_vec)
  rows <- compute_ecx(pred, reference = 5, type = "direct")
  cols <- c("estimate", "conf.low", "conf.high")

  up <- suppressWarnings(summarise_metric(rows, pred, "ecx", xform = log))
  down <- suppressWarnings(summarise_metric(
    rows,
    pred,
    "ecx",
    xform = function(x) -log(x),
    draws = TRUE
  ))

  expect_equal(
    unlist(up[1, cols]),
    c(estimate = log(6), conf.low = -Inf, conf.high = log(10))
  )
  expect_equal(
    unlist(down[1, cols]),
    c(estimate = -log(6), conf.low = -log(10), conf.high = Inf)
  )
  expect_identical(
    down$draws[[1]]$value.draw[c(1:2, 9:11)],
    c(Inf, Inf, -Inf, -Inf, -Inf)
  )
})

test_that("xform_decreasing reads the direction of xform inside the grid", {
  x_vec <- 0:10

  expect_false(xform_decreasing(identity, x_vec))
  expect_false(xform_decreasing(exp, x_vec))
  expect_true(xform_decreasing(function(x) -x, x_vec))
  # infinite at the lower end of the grid
  expect_false(xform_decreasing(log, x_vec))
  expect_true(xform_decreasing(function(x) -log(x), x_vec))
  # NaN at the lower end, so only the points inside the grid give an answer
  expect_true(xform_decreasing(function(x) -sqrt(x), -1:10))
  # equal at the points inside the grid, so the ends decide
  expect_true(xform_decreasing(function(x) -floor(x / 10), x_vec))
})

# draws ----------------------------------------------------------------------

test_that("summarise_metric adds a draws list column when draws = TRUE", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec / 20)), x_vec)

  result <- suppressWarnings(
    summarise_metric(compute_ecx(pred), pred, "ecx", draws = TRUE)
  )

  expect_identical(names(result)[ncol(result)], "draws")
  expect_identical(
    result$draws[[1]],
    dplyr::tibble(.draw = 1:2, value.draw = c(1, Inf))
  )
  expect_null(attr(result$draws[[1]], "censored"))
  expect_null(attr(result$draws[[1]], "bounds"))
})

test_that("summarise_metric gives a censored realisation -Inf in draws under a decreasing xform (#69)", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - x_vec / 20)), x_vec)

  result <- suppressWarnings(summarise_metric(
    compute_ecx(pred),
    pred,
    "ecx",
    xform = function(x) -x,
    draws = TRUE
  ))

  expect_identical(
    result$draws[[1]],
    dplyr::tibble(.draw = 1:2, value.draw = c(-1, -Inf))
  )
  expect_null(attr(result$draws[[1]], "censored"))
  expect_null(attr(result$draws[[1]], "bounds"))
})

test_that("summarise_metric has no draws column by default", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(compute_ecx(pred), pred, "ecx")

  expect_false("draws" %in% names(result))
})

test_that("summarise_metric pairs ecnsec with the nsec realisations in draws", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)
  rows <- compute_nsec(pred)

  result <- summarise_metric(rows, pred, "nsec", draws = TRUE)

  expect_named(result$draws[[1]], c(".draw", "value.draw", "ecnsec.draw"))
  expect_identical(result$draws[[1]]$ecnsec.draw, rows$ecnsec[[1]])
})

test_that("summarise_metric draws unnest alongside the summary columns", {
  skip_if_not_installed("tidyr")
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  result <- summarise_metric(compute_nsec(pred), pred, "nsec", draws = TRUE)
  long <- tidyr::unnest(result, draws)

  expect_equal(nrow(long), 4L)
  expect_true(all(
    c("ecnsec", ".draw", "value.draw", "ecnsec.draw") %in% names(long)
  ))
})

# argument checks ------------------------------------------------------------

test_that("summarise_metric errors on prob_vals out of order", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  expect_error(
    summarise_metric(
      compute_ecx(pred),
      pred,
      "ecx",
      prob_vals = c(0.025, 0.5, 0.975)
    ),
    regexp = "`prob_vals` must be the central, lower and upper quantiles"
  )
})

test_that("summarise_metric errors when xform is not a function", {
  x_vec <- 0:10
  pred <- compute_pred(list(rbind(10 - x_vec, 10 - 2 * x_vec)), x_vec)

  expect_error(
    summarise_metric(compute_ecx(pred), pred, "ecx", xform = "log"),
    regexp = "`xform` must be a function"
  )
})

# fitted models --------------------------------------------------------------

test_that("summarise_metric gives the decreasing EC10 on brms_model_1, less the excluded draws", {
  pred <- toxval_predict(brms_model_1, x_var = "x", resolution = 500)

  # the increasing direction is censored, and 8 of 1000 controls are negative
  result <- suppressWarnings(
    summarise_metric(compute_ecx(pred), pred, "ecx")
  )

  # Eight draws with a negative control are excluded. The remaining censored
  # draws make the summary use observed order statistics.
  expect_equal(
    unlist(result[1, c("estimate", "conf.low", "conf.high")]),
    c(estimate = 0.8322456, conf.low = 0.8195841, conf.high = 1.05),
    tolerance = 1e-6
  )
})

test_that("summarise_metric reports an absolute reference of 0.9 times the control on brms_model_1", {
  pred <- toxval_predict(brms_model_1, x_var = "x", resolution = 500)

  # 8 of 1000 controls are negative and excluded from the row
  result <- suppressWarnings(
    summarise_metric(compute_ecx(pred), pred, "ecx")
  )

  expect_equal(result$reference[1], 0.9 * result$control[1])
})

test_that("summarise_metric warns for the censored increasing EC10 on brms_model_1", {
  pred <- toxval_predict(brms_model_1, x_var = "x", resolution = 500)

  expect_warning(
    summarise_metric(compute_ecx(pred), pred, "ecx"),
    regexp = "2 rows have a reported interval limit at the evaluated range boundary"
  )
})

test_that("summarise_metric summarises a drc NSEC from bootstrap realisations", {
  skip_if_not_installed("drc")
  pred <- toxval_predict(
    nsec_drc_1,
    resolution = 200,
    n_boot = 200,
    seed = 42
  )

  result <- summarise_metric(compute_nsec(pred), pred, "nsec")

  expect_s3_class(result, "toxval")
  expect_true(is.finite(result$estimate[1]))
  expect_true(result$conf.low[1] <= result$estimate[1])
  expect_true(result$estimate[1] <= result$conf.high[1])
})
