# The case-study fits live under vignettes/articles, which R CMD check does not
# build, so these run only from the repository root:
#
#   testthat::test_file(
#     "tests/local/test-nec-case-fits.R",
#     package = "toxval",
#     load_package = "source"
#   )
#
test_that("a hormetic bayesnec threshold takes the decreasing NSEC", {
  skip_if_not_installed("bayesnec")
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "bayesnec_lettuce_nechorme.rds"
  ))$fit
  pred <- toxval_predict(fit, resolution = 100)
  parameter <- brms::as_draws_df(
    fit$fit,
    variable = "b_nec_Intercept"
  )$b_nec_Intercept
  expect_equal(pred$threshold[[1]], exp(parameter) - 0.1)
  result <- nec(pred, draws = TRUE)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "nsec")
  expect_identical(result$nec_share, 0)
  expect_identical(result$draws[[1]]$value.draw, fallback$draws[[1]]$value.draw)
  expect_identical(result$estimate, fallback$estimate)
})

test_that("grouped brms thresholds include each population difference", {
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "brms_plate_grouped.rds"
  ))$fit
  pred <- toxval_predict(
    fit,
    x_var = "log_x",
    group_var = "plateRep",
    resolution = 50
  )
  posterior <- brms::as_draws_df(fit, variable = "^b_nec_", regex = TRUE)
  for (i in seq_along(pred$threshold)) {
    level <- as.character(pred$keys$group[i])
    expected <- posterior$b_nec_Intercept
    difference <- paste0("b_nec_plateRep", level)
    if (difference %in% names(posterior)) {
      expected <- expected + posterior[[difference]]
    }
    expect_identical(pred$threshold[[i]], unname(expected))
  }
  expect_true(all(nec(pred)$nec_share == 0))
})

test_that("a hormetic brms threshold uses its curve NSEC", {
  fit <- readRDS(test_path(
    "..",
    "..",
    "vignettes",
    "articles",
    "fits",
    "brms_plate_single.rds"
  ))$fit
  pred <- toxval_predict(fit, x_var = "log_x", resolution = 50)
  result <- nec(pred, draws = TRUE, xform = exp)
  fallback <- suppressWarnings(nsec(pred, draws = TRUE, xform = exp))
  fallback <- fallback[fallback$direction == "decreasing", ]
  expect_identical(result$metric, "nsec")
  expect_identical(result$nec_share, 0)
  expect_identical(result$draws[[1]]$value.draw, fallback$draws[[1]]$value.draw)
})
