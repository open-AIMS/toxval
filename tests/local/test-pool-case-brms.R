testthat::test_that("case-study plates reproduce the three pooled NSEC estimates", {
  fit <- readRDS(testthat::test_path(
    "../../vignettes/articles/fits/brms_plate_grouped.rds"
  ))$fit
  expected <- list(
    mixture = c(2.16, 1.31, 2.78),
    mean_estimate = c(2.07, 1.90, 2.26),
    mean_curve = c(1.74, 1.58, 1.91)
  )
  for (method in names(expected)) {
    out <- suppressWarnings(toxval::nsec(
      fit,
      x_var = "log_x",
      group_var = "plateRep",
      pool = method,
      xform = exp
    ))
    actual <- unlist(
      out[1, c("estimate", "conf.low", "conf.high")],
      use.names = FALSE
    )
    testthat::expect_true(all(abs(actual - expected[[method]]) < 0.01))
  }
})
