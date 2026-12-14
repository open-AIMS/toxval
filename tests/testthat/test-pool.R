grouped_pool_pred <- function(
  a,
  b = NULL,
  counts = c(A = 1, B = 1),
  x_vec = 0:10
) {
  curves <- if (is.null(b)) list(a) else list(a, b)
  groups <- names(counts)
  pred <- compute_pred(
    curves,
    x_vec,
    keys = data.frame(group = factor(groups, levels = groups)),
    group_var = "group"
  )
  pred$meta$group_counts <- counts
  pred
}

test_that("pool none keeps the original result exactly", {
  pred <- grouped_pool_pred(
    rbind(10 - 0:10, 11 - 0:10),
    rbind(12 - 0:10, 13 - 0:10)
  )
  expect_identical(ecx(pred), ecx(pred, pool = "none"))
  expect_identical(nsec(pred), nsec(pred, pool = "none"))
  expect_identical(ecx(pred)$pool, rep("none", 4))
  expect_identical(nsec(pred)$pool, rep("none", 4))
  printed <- capture.output(print(nsec(pred), width = 80))
  expect_true(any(grepl("pool", printed, fixed = TRUE)))
  expect_lte(max(nchar(printed, type = "width")), 80)
})

test_that("pool accepts only complete method names", {
  x <- 0:10
  pred <- grouped_pool_pred(rbind(10 - x, 11 - x), counts = c(A = 2))
  expect_error(ecx(pred, pool = "mix"), "pool")
  expect_error(ecx(pred, pool = NA_character_), "pool")
  expect_error(ecx(pred, pool = c("mixture", "mean_curve")), "pool")
})

test_that("group observation counts are checked when predictions are built", {
  x <- 0:10
  pred <- grouped_pool_pred(rbind(10 - x, 11 - x), rbind(12 - x, 13 - x))
  rebuild <- function(counts) {
    pred$meta$group_counts <- counts
    do.call(new_toxval_pred, unclass(pred))
  }
  expect_s3_class(rebuild(c(A = 0, B = 2)), "toxval_pred")
  for (counts in list(
    c(A = -1, B = "z"),
    c(A = -1, B = 2),
    c(A = 1.5, B = 2),
    c(A = 1, B = NA_real_),
    c(A = 1, C = 2),
    c(A = 1),
    c(A = 1, A = 2)
  )) {
    expect_error(rebuild(counts), "group_counts")
  }
})

test_that("groups are matched within each response before estimates are pooled", {
  x <- 0:10
  crossings <- c(2, 4, 6, 8)
  curves <- lapply(crossings, function(at) {
    matrix(rep(10 - 5 * x / at, each = 4), nrow = 4)
  })
  keys <- data.frame(
    response = factor(c("y1", "y1", "y2", "y2"), levels = c("y1", "y2")),
    group = factor(c("A", "B", "A", "B"), levels = c("A", "B"))
  )
  pred <- compute_pred(
    curves,
    x,
    keys = keys,
    group_var = "group",
    multi_var = c("y1", "y2")
  )
  pred$meta$group_counts <- c(A = 2, B = 2)
  out <- ecx(pred, pool = "mean_estimate", type = "direct", reference = 5)
  decreasing <- out[out$direction == "decreasing", ]
  expect_identical(as.character(decreasing$response), c("y1", "y2"))
  expect_equal(decreasing$estimate, c(3, 7))
})

test_that("mixture preserves positions and allocates by observation counts", {
  x <- 0:10
  a <- matrix(rep(10 - x, each = 20), nrow = 20)
  b <- matrix(rep(10 - x * 5 / 8, each = 20), nrow = 20)
  balanced <- grouped_pool_pred(a, b, c(A = 1, B = 1))
  unbalanced <- grouped_pool_pred(a, b, c(A = 1, B = 3))

  one <- ecx(
    balanced,
    pool = "mixture",
    type = "direct",
    reference = 5,
    draws = TRUE
  )
  three <- ecx(
    unbalanced,
    pool = "mixture",
    type = "direct",
    reference = 5,
    draws = TRUE
  )
  expect_equal(as.integer(table(one$draws[[1]]$value.draw)), c(10L, 10L))
  expect_equal(as.integer(table(three$draws[[1]]$value.draw)), c(5L, 15L))
  expect_identical(three$pool, rep("mixture", 2))
  expect_identical(as.character(three$group), rep("pooled", 2))
  slots <- toxval:::mixture_draw_indices(c(20L, 20L), c(1, 3), 20L)
  expect_equal(three$draws[[1]]$value.draw[slots[[1]]], rep(5, 5))
  expect_equal(three$draws[[1]]$value.draw[slots[[2]]], rep(8, 15))
})

test_that("mixture keeps each selected group's value at its draw position", {
  x <- 0:10
  a_cross <- 1:8
  b_cross <- 2:9
  a <- 10 - outer(5 / a_cross, x)
  b <- 10 - outer(5 / b_cross, x)
  pred <- grouped_pool_pred(a, b, c(A = 1, B = 3))
  out <- ecx(
    pred,
    pool = "mixture",
    type = "direct",
    reference = 5,
    draws = TRUE
  )
  slots <- toxval:::mixture_draw_indices(c(8L, 8L), c(1, 3), 8L)
  expect_equal(out$draws[[1]]$value.draw[slots[[1]]], a_cross[slots[[1]]])
  expect_equal(out$draws[[1]]$value.draw[slots[[2]]], b_cross[slots[[2]]])
})

test_that("mean estimate censors a draw where any group is censored", {
  x <- 0:10
  pred <- grouped_pool_pred(
    rbind(10 - x, 10 - x),
    rbind(10 - x / 10, 10 - x / 10)
  )
  out <- suppressWarnings(ecx(
    pred,
    pool = "mean_estimate",
    type = "direct",
    reference = 5,
    draws = TRUE
  ))
  expect_equal(out$censored[1], 1)
  expect_true(all(is.infinite(out$draws[[1]]$value.draw)))
})

test_that("mean estimate excludes opposite-end draws and explains them", {
  low <- 0:10
  high <- 6:10
  pred <- new_toxval_pred(
    curves = list(
      rbind(10 - low, 10 - 5 * low / 8),
      rbind(10 - (high - 6), 10 - 2.5 * (high - 6))
    ),
    keys = data.frame(group = factor(c("A", "B"))),
    x_vec = list(low, high),
    meta = list(
      source_class = "brmsfit",
      x_var = "x",
      group_var = "group",
      multi_var = NULL,
      resolution = c(11L, 5L),
      x_range = list(range(low), range(high)),
      x_control = c(0, 6),
      family = "gaussian",
      realisation = "draws",
      n_realisation = 2L,
      seed = NULL,
      group_counts = c(A = 1, B = 1)
    )
  )
  expect_warning(
    out <- ecx(
      pred,
      pool = "mean_estimate",
      type = "direct",
      reference = 5,
      draws = TRUE
    ),
    "censored at opposite ends"
  )
  expect_equal(out$excluded[1], 0.5)
  expect_equal(out$estimate[1], 8)
  expect_identical(out$draws[[1]]$value.draw, c(NA_real_, 8))
})

test_that("grouped drc mean estimate keeps uncrossed NSEC as NA", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  pred <- toxval_predict(
    fit,
    group_var = "Herbicide",
    resolution = 40,
    n_boot = 50,
    seed = 1
  )
  from_fit <- nsec(
    fit,
    group_var = "Herbicide",
    resolution = 40,
    n_boot = 50,
    seed = 1,
    pool = "mean_estimate"
  )
  from_pred <- nsec(pred, pool = "mean_estimate")
  expect_equal(from_fit$estimate, c(19.5017539686915, NA_real_))
  expect_equal(from_pred$estimate, from_fit$estimate)
})

test_that("grouped brms mean estimate keeps uncrossed NSEC as NA", {
  pred <- toxval_predict(
    brms_model_4,
    x_var = "x",
    group_var = "herbicide",
    resolution = 40
  )
  from_fit <- nsec(
    brms_model_4,
    x_var = "x",
    group_var = "herbicide",
    resolution = 40,
    pool = "mean_estimate"
  )
  from_pred <- nsec(pred, pool = "mean_estimate")
  expect_equal(from_fit$estimate, c(-0.541967039212754, NA_real_))
  expect_equal(from_pred$estimate, from_fit$estimate)
})

test_that("mean curve uses the averaged controls for its NSEC reference", {
  x <- 0:10
  a <- c(10, 12, 14, 16) - outer(c(1, 2, 1, 2), x)
  b <- c(26, 24, 22, 20) - outer(c(3, 4, 3, 4), x)
  pred <- grouped_pool_pred(a, b)
  out <- suppressWarnings(nsec(pred, pool = "mean_curve", sig_val = 0.1))
  expect_equal(out$reference[1], 18)
  expect_equal(out$control[1], 18)
  group <- suppressWarnings(nsec(pred, sig_val = 0.1))
  expect_true(
    out$reference[1] != mean(group$reference[group$direction == "decreasing"])
  )
  group_draws <- suppressWarnings(nsec(pred, sig_val = 0.1, draws = TRUE))
  mixture <- suppressWarnings(nsec(
    pred,
    pool = "mixture",
    sig_val = 0.1,
    draws = TRUE
  ))
  mean_estimate <- suppressWarnings(nsec(
    pred,
    pool = "mean_estimate",
    sig_val = 0.1,
    draws = TRUE
  ))
  slots <- toxval:::mixture_draw_indices(c(4L, 4L), c(1, 1), 4L)
  expect_equal(
    mixture$draws[[1]]$ecnsec.draw[slots[[1]]],
    group_draws$draws[[1]]$ecnsec.draw[slots[[1]]]
  )
  expect_equal(
    mixture$draws[[1]]$ecnsec.draw[slots[[2]]],
    group_draws$draws[[3]]$ecnsec.draw[slots[[2]]]
  )
  expect_equal(
    mean_estimate$draws[[1]]$ecnsec.draw,
    (group_draws$draws[[1]]$ecnsec.draw + group_draws$draws[[3]]$ecnsec.draw) /
      2
  )
})

test_that("mean-curve interpolation retains a fitted predictor axis", {
  full <- exp(seq(-2, 0, length.out = 20))
  short <- full[-1]
  attr(full, "fitted_axis") <- list(values = log(full), inverse = base::exp)
  attr(short, "fitted_axis") <- list(values = log(short), inverse = base::exp)
  pred <- new_toxval_pred(
    curves = list(
      matrix(rep(10 - log(full), each = 2), nrow = 2),
      matrix(rep(10 - log(short), each = 2), nrow = 2)
    ),
    keys = data.frame(group = factor(c("A", "B"))),
    x_vec = list(full, short),
    meta = list(
      source_class = "brmsfit",
      x_var = "x",
      group_var = "g",
      multi_var = NULL,
      resolution = c(20L, 19L),
      x_range = list(range(full), range(short)),
      x_control = c(full[1], short[1]),
      x_axis = "fitted",
      family = "gaussian",
      realisation = "draws",
      n_realisation = 2L,
      seed = NULL,
      group_counts = c(A = 1, B = 1)
    )
  )
  averaged <- toxval:::pool_mean_curve(pred, c(1, 1))
  expect_false(is.null(attr(averaged$x_vec, "fitted_axis")))
  expect_warning(
    result <- ecx(pred, pool = "mean_curve", type = "direct", reference = 10.5),
    "lower grid bound"
  )
  expect_s3_class(result, "toxval")
})

test_that("relative pooling averages estimates or curves in the stated order", {
  x <- 0:10
  a <- matrix(rep(10 - x, each = 8), nrow = 8)
  b <- matrix(rep(20 - 2 * x, each = 8), nrow = 8)
  pred <- grouped_pool_pred(a, b, c(A = 1, B = 3))
  pred$asymptote <- list(
    list(decreasing = rep(0, 8), increasing = rep(10, 8)),
    list(decreasing = rep(5, 8), increasing = rep(20, 8))
  )
  mean_estimate <- suppressWarnings(ecx(
    pred,
    pool = "mean_estimate",
    type = "relative",
    proportion = 0.5
  ))
  mean_curve <- suppressWarnings(ecx(
    pred,
    pool = "mean_curve",
    type = "relative",
    proportion = 0.5
  ))
  expect_equal(mean_estimate$estimate[1], (5 + 3 * 3.75) / 4)
  expect_equal(mean_curve$reference[1], 10.625)
  expect_equal(mean_curve$estimate[1], (17.5 - 10.625) / 1.75)
})

test_that("a one-level group can be pooled", {
  x <- 0:10
  pred <- grouped_pool_pred(rbind(10 - x, 11 - x), counts = c(A = 2))
  base <- ecx(pred)
  for (method in c("mixture", "mean_estimate", "mean_curve")) {
    out <- ecx(pred, pool = method)
    expect_equal(out$estimate, base$estimate)
    expect_identical(as.character(out$group), as.character(base$group))
  }
})

test_that("pool needs a group variable and observation counts", {
  x <- 0:10
  ungrouped <- compute_pred(list(rbind(10 - x, 11 - x)), x)
  expect_error(ecx(ungrouped, pool = "mixture"), "group_var")
  expect_error(nsec(ungrouped, pool = "mixture"), "group_var")
  expect_error(ecx(brms_model_1, x_var = "x", pool = "mixture"), "group_var")
  expect_error(nsec(brms_model_1, x_var = "x", pool = "mixture"), "group_var")
  grouped <- grouped_pool_pred(rbind(10 - x, 11 - x), counts = c(A = 2))
  grouped$meta$group_counts <- NULL
  expect_error(ecx(grouped, pool = "mixture"), "group_counts")
})

test_that("a new grouped model class can be pooled when it supplies counts", {
  x <- 0:10
  pred <- grouped_pool_pred(
    rbind(10 - x, 11 - x),
    rbind(12 - x, 13 - x),
    counts = c(A = 2, B = 3)
  )
  pred$meta$source_class <- "toxval_pool_stub"
  model <- structure(list(prediction = pred), class = "toxval_pool_stub")
  registerS3method(
    "toxval_predict",
    "toxval_pool_stub",
    function(object, ...) object$prediction,
    envir = asNamespace("toxval")
  )

  pooled_ecx <- ecx(model, pool = "mixture")
  pooled_nsec <- nsec(model, pool = "mixture")
  expect_equal(pooled_ecx$estimate, ecx(pred, pool = "mixture")$estimate)
  expect_equal(pooled_nsec$estimate, nsec(pred, pool = "mixture")$estimate)

  model$prediction$meta$group_counts <- NULL
  expect_error(ecx(model, pool = "mixture"), "group_counts")
  expect_error(nsec(model, pool = "mixture"), "group_counts")
})

test_that("grouped brms predictions retain fitted counts for later pooling", {
  pred <- toxval_predict(
    brms_model_2,
    x_var = "x",
    group_var = "z",
    resolution = 30
  )
  expect_equal(
    unname(pred$meta$group_counts),
    as.numeric(table(brms_model_2$data$z))
  )
  expect_equal(nrow(suppressWarnings(nsec(pred, pool = "mixture"))), 2)
})

test_that("grouped glm predictions can be pooled", {
  x <- rep(0:5, 2)
  group <- factor(rep(c("A", "B"), each = 6))
  y <- c(10, 9, 8, 7, 6, 5, 20, 18, 16, 14, 12, 10) + rep(c(0, 0.2), 6)
  fit <- stats::glm(y ~ x * group, data = data.frame(x, y, group))
  pred <- toxval_predict(
    fit,
    x_var = "x",
    group_var = "group",
    n_boot = 30,
    seed = 4
  )
  expect_equal(pred$meta$group_counts, c(A = 6, B = 6))
  expect_equal(nrow(suppressWarnings(ecx(pred, pool = "mixture"))), 2)
  expect_equal(
    nrow(suppressWarnings(nsec(
      fit,
      x_var = "x",
      group_var = "group",
      pool = "mean_curve",
      n_boot = 30,
      seed = 4
    ))),
    2
  )
})

test_that("grouped drc predictions and fit sets can be pooled", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  other <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::W1.4()
  )
  single <- toxval_predict(fit, group_var = "Herbicide", n_boot = 30, seed = 4)
  set <- toxval_predict(
    list(LL.4 = fit, W1.4 = other),
    group_var = "Herbicide",
    n_boot = 30,
    seed = 4
  )
  expect_equal(single$meta$group_counts, c(Bentazone = 36, Glyphosate = 32))
  expect_equal(set$meta$group_counts, single$meta$group_counts)
  expect_equal(nrow(suppressWarnings(ecx(single, pool = "mixture"))), 2)
  expect_equal(nrow(suppressWarnings(nsec(set, pool = "mean_estimate"))), 2)
})

test_that("drc mixture uses the observations retained after missing responses", {
  skip_if_not_installed("drc")
  data <- drc::S.alba
  missing <- which(data$Herbicide == "Glyphosate")[seq_len(10)]
  data$DryMatter[missing] <- NA_real_
  fit <- suppressWarnings(drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = data,
    fct = drc::LL.4()
  ))
  pred <- toxval_predict(fit, group_var = "Herbicide", n_boot = 100, seed = 7)
  expect_equal(pred$meta$group_counts, c(Bentazone = 36, Glyphosate = 22))
  pooled <- suppressWarnings(ecx(pred, pool = "mixture", draws = TRUE))
  separate <- suppressWarnings(ecx(pred, draws = TRUE))
  slots <- toxval:::mixture_draw_indices(c(100L, 100L), c(36, 22), 100L)
  expect_equal(length(slots[[1]]), 62)
  expect_equal(length(slots[[2]]), 38)
  expect_equal(
    pooled$draws[[1]]$value.draw[slots[[1]]],
    separate$draws[[1]]$value.draw[slots[[1]]]
  )
  expect_equal(
    pooled$draws[[1]]$value.draw[slots[[2]]],
    separate$draws[[3]]$value.draw[slots[[2]]]
  )
})

test_that("pool respects range references and extrapolation on a drc fit", {
  skip_if_not_installed("drc")
  fit <- drc::drm(
    DryMatter ~ Dose,
    curveid = Herbicide,
    data = drc::S.alba,
    fct = drc::LL.4()
  )
  args <- list(
    object = fit,
    group_var = "Herbicide",
    n_boot = 40,
    seed = 42,
    resolution = 60
  )
  base <- suppressWarnings(do.call(
    ecx,
    c(args, list(type = "range", pool = "mixture"))
  ))
  extended <- suppressWarnings(do.call(
    ecx,
    c(args, list(type = "range", pool = "mixture", extrapolate = 1000))
  ))
  expect_equal(base$reference, extended$reference)
  expect_identical(base$pool, rep("mixture", nrow(base)))
  expect_true(all(extended$censored <= base$censored))
  mean_curve <- suppressWarnings(do.call(
    nsec,
    c(args, list(pool = "mean_curve", extrapolate = 1000))
  ))
  expect_identical(mean_curve$pool, rep("mean_curve", nrow(mean_curve)))
  expect_equal(nrow(mean_curve), 2)
})
