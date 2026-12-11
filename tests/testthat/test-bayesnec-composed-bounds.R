testthat::skip_if_not_installed("bayesnec")

make_nested_group <- function(equal_draws = FALSE) {
  fit <- bayesnec_group_unequal
  level <- bayesnec_ogl_identity
  if (equal_draws) {
    stan <- level$fit$fit
    kept <- 20L
    warmup <- stan@sim$warmup2
    stan@sim$samples <- lapply(seq_along(stan@sim$samples), function(i) {
      lapply(stan@sim$samples[[i]], function(x) x[warmup[i] + seq_len(kept)])
    })
    stan@sim$iter <- kept
    stan@sim$warmup <- 0L
    stan@sim$n_save[] <- kept
    stan@sim$warmup2[] <- 0L
    stan@sim$permutation <- lapply(
      stan@sim$permutation,
      function(value) seq_len(kept)
    )
    level$fit$fit <- stan
  }
  fit$fits$b <- level
  da <- fit$fits$a$fit$data
  db <- level$fit$data
  fit$data <- rbind(
    data.frame(x = da$x, y = da$y, site = factor("a", levels = c("a", "b"))),
    data.frame(
      x = db$x,
      y = db$y_g,
      site = factor("b", levels = c("a", "b"))
    )
  )
  fit$n <- c(nrow(da), nrow(db))
  fit
}

test_that("pooled ECx and NSEC respect the narrowest member grid", {
  for (equal in c(FALSE, TRUE)) {
    fit <- make_nested_group(equal)
    pred <- toxval_predict(fit, resolution = 30)
    lower <- max(vapply(pred$x_vec, function(x) x[1L], numeric(1)))
    upper <- min(vapply(pred$x_vec, max, numeric(1)))
    for (metric in c("ecx", "nsec")) {
      for (pool in c("mixture", "mean_estimate")) {
        result <- suppressWarnings(do.call(
          if (metric == "ecx") ecx else nsec,
          list(fit, pool = pool, resolution = 30, draws = TRUE)
        ))
        values <- result$draws[[which(
          result$direction == "decreasing"
        )]]$value.draw
        expect_true(all(values[is.finite(values)] >= lower))
        expect_true(all(values[is.finite(values)] <= upper))
      }
    }
    mixture <- suppressWarnings(ecx(
      fit,
      pool = "mixture",
      resolution = 30,
      draws = TRUE
    ))
    values <- mixture$draws[[which(
      mixture$direction == "decreasing"
    )]]$value.draw
    expect_true(any(values == -Inf))
  }
})

test_that("an exact common-grid start is lower-censored", {
  fit <- bayesnec_group_plates$fits$a
  pred <- toxval_predict(fit, resolution = 30)
  pooled <- pool_mean_curve(pred, rep(1, length(pred$curves)))
  pooled$meta$mean_curve_lower <- TRUE
  pooled$meta$mean_curve_lower_groups <- "a"
  curve <- pooled$curves[[1L]]
  rows <- data.frame(direction = "decreasing")
  rows$reference <- list(curve[, 1L])
  rows$control <- list(curve[, 1L] + 1)
  rows$draws <- list(rep(Inf, nrow(curve)))
  marked <- mark_mean_curve_lower(rows, pooled, identity)
  expect_true(all(marked$draws[[1L]] == -Inf))
  expect_true(all(marked$pool_state[[1L]]$below))
})

test_that("single observed fits lower-censor mean curves past the start", {
  for (fit in list(
    bayesnec_group_plates$fits$a,
    bayesnec_group_plates$fits$b,
    bayesnec_hurdle_plates$growth
  )) {
    result <- suppressWarnings(nsec(
      fit,
      pool = "mean_curve",
      resolution = 30,
      draws = TRUE
    ))
    values <- result$draws[[which(
      result$direction == "decreasing"
    )]]$value.draw
    expect_true(any(values == -Inf))
    expect_false(any(values == Inf))
  }
})
