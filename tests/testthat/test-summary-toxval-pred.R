summary_pred <- function(curves, x_vec, keys = data.frame(row.names = 1L)) {
  grids <- if (is.list(x_vec)) x_vec else rep(list(x_vec), nrow(keys))
  meta <- list(
    source_class = "brmsfit",
    x_var = "x",
    group_var = if ("group" %in% names(keys)) "site" else NULL,
    multi_var = if ("response" %in% names(keys)) {
      levels(keys$response)
    } else {
      NULL
    },
    resolution = if (is.list(x_vec)) lengths(grids) else length(x_vec),
    x_range = if (is.list(x_vec)) lapply(grids, range) else range(x_vec),
    x_control = if (is.list(x_vec)) {
      vapply(grids, `[`, numeric(1), 1L)
    } else {
      x_vec[1]
    },
    x_axis = if (!is.list(x_vec) && !is.null(attr(x_vec, "fitted_axis"))) {
      "fitted"
    } else {
      "recorded"
    },
    family = "gaussian",
    realisation = "draws",
    n_realisation = nrow(curves[[1]]),
    seed = NULL
  )
  new_toxval_pred(curves, keys, x_vec, meta)
}

test_that("summary has a grid row for each curve in key order", {
  keys <- data.frame(group = factor(c("B", "A"), levels = c("B", "A")))
  curves <- list(
    rbind(c(2, 4, 6), c(4, 6, 8), c(6, 8, 10)),
    rbind(c(10, 20), c(20, 30), c(30, 40))
  )
  pred <- summary_pred(curves, list(c(0, 1, 2), c(0, 3)), keys)
  out <- summary(pred)

  expect_identical(class(out), "data.frame")
  expect_named(out, c("x", "group", "q50", "q2.5", "q97.5"))
  expect_equal(nrow(out), 5L)
  expect_equal(out$x, c(0, 1, 2, 0, 3))
  expect_identical(
    out$group,
    factor(c("B", "B", "B", "A", "A"), levels = c("B", "A"))
  )
  for (i in seq_along(curves)) {
    rows <- which(out$group == as.character(keys$group[i]))
    expected <- apply(
      curves[[i]],
      2,
      stats::quantile,
      probs = c(0.5, 0.025, 0.975)
    )
    expect_equal(as.matrix(out[rows, -(1:2)]), t(expected), ignore_attr = TRUE)
  }
})

test_that("summary preserves grouped multivariate key columns and custom probabilities", {
  keys <- data.frame(
    response = factor(c("growth", "growth", "survival")),
    group = factor(c("A", "B", "A"))
  )
  curves <- rep(list(rbind(c(1, 2), c(3, 4), c(5, 6))), 3)
  pred <- summary_pred(curves, c(0, 1), keys)
  out <- summary(pred, probs = c(0.25, 0.5))

  expect_named(out, c("x", "response", "group", "q25", "q50"))
  expect_identical(out$response, keys$response[rep(1:3, each = 2)])
  expect_identical(out$group, keys$group[rep(1:3, each = 2)])
  expect_equal(out$q25, rep(c(2, 3), 3))
  expect_equal(out$q50, rep(c(3, 4), 3))
  expect_named(
    summary(pred, probs = c(0.5, 0.5)),
    c("x", "response", "group", "q50", "q50.1")
  )
  expect_named(summary(pred, probs = 0.5), c("x", "response", "group", "q50"))
})

test_that("summary names probabilities as percentages", {
  pred <- summary_pred(list(rbind(1:3, 3:1)), 0:2)
  out <- summary(pred, probs = c(1 / 3, 1e-4))

  expect_named(out, c("x", "q33.3333333333333", "q0.01"))
  expect_equal(out[[2]], c(5 / 3, 2, 5 / 3))
})

test_that("summary transforms only the recorded grid", {
  grid <- structure(
    c(0, 1, 2),
    fitted_axis = list(values = c(0, 2, 4), inverse = function(z) z / 2)
  )
  curves <- list(rbind(c(1, 2, 3), c(3, 4, 5), c(5, 6, 7)))
  pred <- summary_pred(curves, grid)
  out <- summary(pred, xform = function(x) x + 10)

  expect_equal(out$x, c(10, 11, 12))
  expect_equal(out$q50, c(3, 4, 5))
  expect_equal(summary(pred)$x, c(0, 1, 2))
  expect_equal(summary(pred, xform = log10)$x, c(-Inf, 0, log10(2)))
  expect_equal(summary(pred, xform = function(x) -x)$x, c(0, -1, -2))
  expect_equal(summary(pred, xform = function(x) -x)$q50, out$q50)
})

test_that("summary omits missing realisations pointwise", {
  curves <- list(rbind(c(1, NA, 3), c(3, 4, NA), c(5, 6, 7)))
  pred <- summary_pred(curves, 0:2)
  out <- summary(pred, probs = c(0, 0.5, 1))
  expected <- apply(
    curves[[1]],
    2,
    stats::quantile,
    probs = c(0, 0.5, 1),
    na.rm = TRUE
  )

  expect_equal(as.matrix(out[-1]), t(expected), ignore_attr = TRUE)
  expect_equal(out$q50, c(3, 5, 5))
})

test_that("summary names invalid arguments", {
  pred <- summary_pred(list(rbind(1:3, 3:1)), 0:2)
  for (bad in list("0.5", TRUE, numeric(), NA_real_, -0.1, 1.1)) {
    expect_error(summary(pred, probs = bad), "`probs`")
  }
  expect_error(summary(pred, xform = 2), "`xform`")
  expect_error(summary(pred, xform = function(x) x[1]), "`xform`")
  expect_error(summary(pred, xform = as.character), "`xform`")
  expect_error(summary(pred, prob_vals = c(0.5, 0.1, 0.9)), "prob_vals")
  expect_error(summary(pred, xfrom = log), "xfrom")
})
