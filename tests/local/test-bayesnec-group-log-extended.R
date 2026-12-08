testthat::skip_if_not_installed("bayesnec")

testthat::test_that("group log NSEC extension agrees for each level", {
  env <- new.env(parent = emptyenv())
  load(
    test_path("..", "testthat", "fixtures", "bayesnec_group_log.rda"),
    envir = env
  )
  fit <- env$bayesnec_group_log
  options <- list(
    resolution = 30,
    x_control = "own",
    extrapolate = c(0.01, 3),
    pool = "none"
  )
  actual <- suppressMessages(suppressWarnings(do.call(
    toxval::nsec,
    c(list(object = fit, draws = TRUE), options)
  )))
  expected <- suppressMessages(suppressWarnings(do.call(
    bayesnec::nsec,
    c(list(object = fit, posterior = TRUE), options)
  )))
  expected <- if (is.list(expected)) unname(expected) else list(expected)
  rows <- which(actual$direction == "decreasing")
  testthat::expect_length(rows, length(expected))
  for (i in seq_along(rows)) {
    a <- actual$draws[[rows[i]]]$value.draw
    b <- as.numeric(expected[[i]])
    testthat::expect_identical(is.finite(a), is.finite(b))
    testthat::expect_identical(sign(a[is.infinite(a)]), sign(b[is.infinite(b)]))
    finite <- is.finite(a) & is.finite(b)
    testthat::expect_true(any(finite))
    maximum <- max(abs(a[finite] - b[finite]))
    testthat::expect_lte(maximum, 2e-5)
    cat(sprintf(
      "bayesnec_group_log,none,own,nsec,absolute,extended,combined,%.9g\n",
      maximum
    ))
  }
})
