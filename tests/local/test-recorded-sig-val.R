# Run with the pinned bayesnec library from the package root.
testthat::skip_if_not_installed("bayesnec")

load_recorded_fixture <- function(name) {
  env <- new.env(parent = emptyenv())
  load(
    testthat::test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

record_sig_val <- function(fit, value = 0.05) {
  if (inherits(fit, "bayesnecgroupfit")) {
    fit$fits <- lapply(fit$fits, record_sig_val, value = value)
  } else if (inherits(fit, "bayesnechurdlefit")) {
    fit$growth <- record_sig_val(fit$growth, value)
    fit$survival <- record_sig_val(fit$survival, value)
  } else {
    record <- attr(fit, "bnec_expand_args")
    record$sig_val <- value
    attr(fit, "bnec_expand_args") <- record
  }
  fit
}

paired_nsec <- function(fit, label, ...) {
  options <- c(list(resolution = 30), list(...))
  tv <- suppressWarnings(suppressMessages(do.call(
    toxval::nsec,
    c(list(object = fit, draws = TRUE), options)
  )))
  bn <- suppressWarnings(suppressMessages(do.call(
    bayesnec::nsec,
    c(list(object = fit, posterior = TRUE), options)
  )))
  actual <- lapply(which(tv$direction == "decreasing"), function(i) {
    tv$draws[[i]]$value.draw
  })
  expected <- if (is.list(bn)) unname(bn) else list(bn)
  testthat::expect_identical(length(actual), length(expected))
  maximum <- 0
  count <- 0L
  for (i in seq_along(actual)) {
    a <- actual[[i]]
    b <- as.numeric(expected[[i]])
    testthat::expect_identical(length(a), length(b))
    testthat::expect_identical(is.na(a), is.na(b))
    testthat::expect_identical(is.infinite(a), is.infinite(b))
    testthat::expect_identical(sign(a[is.infinite(a)]), sign(b[is.infinite(b)]))
    finite <- is.finite(a) & is.finite(b)
    count <- count + sum(finite)
    if (any(finite)) maximum <- max(maximum, abs(a[finite] - b[finite]))
  }
  cat(sprintf(
    "nsec,%s,%.2f,resolution=30,draws=%d,max_diff=%.9g\n",
    label,
    0.05,
    count,
    maximum
  ))
  testthat::expect_lte(maximum, 2e-5)
  invisible(tv)
}

paired_exceedance <- function(fit, label, threshold = 1) {
  tv <- suppressWarnings(suppressMessages(toxval::exceedance(
    fit,
    threshold,
    resolution = 30
  )))
  bn <- suppressWarnings(suppressMessages(bayesnec::exceedance(
    fit,
    threshold,
    estimate = "nsec",
    resolution = 30
  )))
  tv <- tv[tv$direction == "decreasing", ]
  cols <- c("prob", "prob_lower", "prob_upper", "n_above", "n_below", "n_draws")
  a <- as.matrix(tv[cols])
  b <- as.matrix(bn[cols])
  testthat::expect_identical(dim(a), dim(b))
  finite <- is.finite(a) & is.finite(b)
  maximum <- if (any(finite)) max(abs(a[finite] - b[finite])) else 0
  cat(sprintf(
    "exceedance,%s,%.2f,resolution=30;threshold=%g,draws=%d,max_diff=%.9g\n",
    label,
    0.05,
    threshold,
    sum(tv$n_draws),
    maximum
  ))
  testthat::expect_equal(a, b, tolerance = 1e-12)
}

testthat::test_that("recorded defaults agree with bayesnec per draw", {
  names <- c(
    "bayesnec_ecx4param",
    "bayesnec_manec_example",
    "bayesnec_group_unequal",
    "bayesnec_joint_shifted",
    "bayesnec_hurdle_log"
  )
  for (name in names) {
    fit <- record_sig_val(load_recorded_fixture(name))
    paired_nsec(fit, name)
    paired_exceedance(fit, name)
  }
})

testthat::test_that("contrasts use bayesnec NSEC realisations per level", {
  for (name in c(
    "bayesnec_group_unequal",
    "bayesnec_joint_shifted",
    "bayesnec_hurdle_plates"
  )) {
    fit <- record_sig_val(load_recorded_fixture(name))
    tv <- suppressWarnings(toxval::nsec(
      fit,
      draws = TRUE,
      pool = "none"
    ))
    groups <- as.character(unique(tv$group))[1:2]
    contrast <- suppressWarnings(toxval::group_contrast(
      fit,
      groups,
      metric = "nsec"
    ))
    bn <- suppressWarnings(suppressMessages(bayesnec::nsec(
      fit,
      posterior = TRUE,
      pool = "none"
    )))
    expected <- if (is.list(bn)) unname(bn) else list(bn)
    actual <- lapply(which(tv$direction == "decreasing"), function(i) {
      tv$draws[[i]]$value.draw
    })
    testthat::expect_identical(length(actual), length(expected))
    maximum <- 0
    count <- 0L
    for (i in seq_along(actual)) {
      a <- actual[[i]]
      b <- as.numeric(expected[[i]])
      testthat::expect_identical(length(a), length(b))
      testthat::expect_identical(is.na(a), is.na(b))
      testthat::expect_identical(is.infinite(a), is.infinite(b))
      testthat::expect_identical(
        sign(a[is.infinite(a)]),
        sign(b[is.infinite(b)])
      )
      finite <- is.finite(a) & is.finite(b)
      count <- count + sum(finite)
      if (any(finite)) maximum <- max(maximum, abs(a[finite] - b[finite]))
    }
    cat(sprintf(
      "group_contrast,%s,%.2f,default_resolution;pool=none;groups=%s/%s,draws=%d,max_diff=%.9g\n",
      name,
      0.05,
      groups[1],
      groups[2],
      count,
      maximum
    ))
    testthat::expect_true(all(contrast$sig_val == 0.05))
    testthat::expect_lte(maximum, 2e-5)
  }
})

testthat::test_that("different group records agree at each level", {
  fit <- load_recorded_fixture("bayesnec_group_unequal")
  for (i in seq_along(fit$fits)) {
    record <- attr(fit$fits[[i]], "bnec_expand_args")
    record$sig_val <- c(0.05, 0.1)[i]
    attr(fit$fits[[i]], "bnec_expand_args") <- record
  }
  tv <- suppressWarnings(toxval::nsec(fit, resolution = 30, draws = TRUE))
  bn <- suppressWarnings(bayesnec::nsec(fit, resolution = 30, posterior = TRUE))
  actual <- lapply(which(tv$direction == "decreasing"), function(i) {
    tv$draws[[i]]$value.draw
  })
  maximum <- 0
  count <- 0L
  for (i in seq_along(actual)) {
    a <- actual[[i]]
    b <- as.numeric(bn[[i]])
    testthat::expect_identical(is.na(a), is.na(b))
    testthat::expect_identical(is.infinite(a), is.infinite(b))
    finite <- is.finite(a) & is.finite(b)
    count <- count + sum(finite)
    if (any(finite)) maximum <- max(maximum, abs(a[finite] - b[finite]))
  }
  cat(sprintf(
    "mixed_group,bayesnec_group_unequal,0.05/0.10,resolution=30,draws=%d,max_diff=%.9g\n",
    count,
    maximum
  ))
  testthat::expect_lte(maximum, 2e-5)
  testthat::expect_error(
    toxval::group_contrast(
      fit,
      fit$levels[1:2],
      metric = "nsec",
      resolution = 30
    ),
    "recompute a `toxval` result"
  )
})

compare_default <- function(fit, label, threshold = 1) {
  tv <- suppressWarnings(suppressMessages(toxval::nsec(fit, draws = TRUE)))
  bn <- suppressWarnings(suppressMessages(bayesnec::nsec(
    fit,
    posterior = TRUE
  )))
  actual <- lapply(which(tv$direction == "decreasing"), function(i) {
    tv$draws[[i]]$value.draw
  })
  expected <- if (is.list(bn)) unname(bn) else list(bn)
  testthat::expect_identical(length(actual), length(expected))
  count <- 0L
  maximum <- 0
  for (i in seq_along(actual)) {
    a <- actual[[i]]
    b <- as.numeric(expected[[i]])
    testthat::expect_identical(length(a), length(b))
    testthat::expect_identical(is.na(a), is.na(b))
    testthat::expect_identical(is.infinite(a), is.infinite(b))
    finite <- is.finite(a) & is.finite(b)
    count <- count + sum(finite)
    if (any(finite)) maximum <- max(maximum, abs(a[finite] - b[finite]))
  }
  cat(sprintf(
    "default_nsec,%s,0.05,default,draws=%d,max_diff=%.9g\n",
    label,
    count,
    maximum
  ))
  testthat::expect_lte(maximum, 2e-5)
  tv_ex <- suppressWarnings(suppressMessages(toxval::exceedance(
    fit,
    threshold
  )))
  bn_ex <- suppressWarnings(suppressMessages(bayesnec::exceedance(
    fit,
    threshold,
    estimate = "nsec"
  )))
  cols <- c("prob", "prob_lower", "prob_upper", "n_above", "n_below", "n_draws")
  a <- as.matrix(tv_ex[tv_ex$direction == "decreasing", cols])
  b <- as.matrix(bn_ex[cols])
  testthat::expect_identical(dim(a), dim(b))
  finite <- is.finite(a) & is.finite(b)
  maximum <- if (any(finite)) max(abs(a[finite] - b[finite])) else 0
  cat(sprintf(
    "default_exceedance,%s,0.05,threshold=%g,draws=%d,max_diff=%.9g\n",
    label,
    threshold,
    sum(tv_ex$n_draws[tv_ex$direction == "decreasing"]),
    maximum
  ))
  testthat::expect_equal(a, b, tolerance = 1e-12)
}

testthat::test_that("default arguments agree on recorded fits", {
  names <- c(
    "bayesnec_ecx4param",
    "bayesnec_manec_example",
    "bayesnec_group_unequal",
    "bayesnec_joint_shifted",
    "bayesnec_hurdle_log",
    "bayesnec_group_plates",
    "bayesnec_hurdle_plates"
  )
  for (name in names) {
    compare_default(record_sig_val(load_recorded_fixture(name)), name)
  }
  group <- record_sig_val(load_recorded_fixture("bayesnec_group_plates"))
  compare_default(group$fits[[1]], "bayesnec_group_plates_fit_a")
})

testthat::test_that("mean curve default discrepancy is recorded", {
  fit <- record_sig_val(load_recorded_fixture("bayesnec_group_unequal"))
  tv <- suppressWarnings(toxval::nsec(fit, pool = "mean_curve"))
  bn <- suppressWarnings(bayesnec::nsec(fit, pool = "mean_curve"))
  bn_explicit <- suppressWarnings(bayesnec::nsec(
    fit,
    pool = "mean_curve",
    sig_val = 0.05
  ))
  row <- tv[tv$direction == "decreasing", ]
  cat(
    "mean_curve_default,toxval,",
    paste(c(row$estimate, row$conf.low, row$conf.high), collapse = ","),
    "\n",
    sep = ""
  )
  cat(
    "mean_curve_default,bayesnec,",
    paste(as.numeric(bn), collapse = ","),
    "\n",
    sep = ""
  )
  cat(
    "mean_curve_explicit,bayesnec,",
    paste(as.numeric(bn_explicit), collapse = ","),
    "\n",
    sep = ""
  )
  testthat::expect_true(all(row$sig_val == 0.05))
})
