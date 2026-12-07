testthat::skip_if_not_installed("bayesnec")

load_observed_fixture <- function(name) {
  env <- new.env(parent = emptyenv())
  load(
    testthat::test_path(
      "..",
      "testthat",
      "fixtures",
      paste0(name, ".rda")
    ),
    envir = env
  )
  env[[name]]
}

compare_observed_draws <- function(
  fit,
  metric,
  pool,
  x_control,
  type = "absolute",
  label
) {
  args <- list(
    object = fit,
    pool = pool,
    x_control = x_control,
    resolution = 30
  )
  if (grepl("^recorded control", label)) {
    args$pool <- NULL
  }
  if (metric == "ecx") {
    ours <- suppressMessages(suppressWarnings(do.call(
      toxval::ecx,
      c(args, list(type = type, draws = TRUE))
    )))
    theirs <- suppressMessages(suppressWarnings(do.call(
      bayesnec::ecx,
      c(
        args,
        list(
          type = type,
          ecx_val = 10,
          posterior = TRUE,
          xform = base::identity
        )
      )
    )))
  } else {
    ours <- suppressMessages(suppressWarnings(do.call(
      toxval::nsec,
      c(args, list(sig_val = 0.01, draws = TRUE))
    )))
    theirs <- suppressMessages(suppressWarnings(do.call(
      bayesnec::nsec,
      c(
        args,
        list(
          sig_val = 0.01,
          posterior = TRUE,
          xform = base::identity
        )
      )
    )))
  }
  ours <- ours[ours$direction == "decreasing", ]
  if (pool == "none" && is.list(theirs)) {
    testthat::expect_equal(nrow(ours), length(theirs), info = label)
    pairs <- Map(
      function(i, reference) {
        list(ours$draws[[i]]$value.draw, as.numeric(reference))
      },
      seq_len(nrow(ours)),
      theirs
    )
  } else {
    pairs <- list(list(ours$draws[[1]]$value.draw, as.numeric(theirs)))
  }
  differences <- vapply(
    pairs,
    function(pair) {
      a <- pair[[1]]
      b <- pair[[2]]
      testthat::expect_equal(a, b, tolerance = 1e-4, info = label)
      both <- is.finite(a) & is.finite(b)
      if (any(both)) max(abs(a[both] - b[both])) else 0
    },
    numeric(1)
  )
  maximum <- max(differences)
  cat(sprintf("%s: max finite difference %.6g\n", label, maximum))
  invisible(maximum)
}

identity_fit <- load_observed_fixture("bayesnec_ogl_identity")
logit_fit <- load_observed_fixture("bayesnec_ogl_logit")

# Four pools on both links, with both endpoint metrics and relative ECx.
testthat::test_that("observed-level pools agree on identity and logit links", {
  for (fit_name in c("identity", "logit")) {
    fit <- get(paste0(fit_name, "_fit"))
    for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
      control <- if (fit_name == "identity") "own" else "shared"
      compare_observed_draws(
        fit,
        "ecx",
        pool,
        control,
        "absolute",
        paste(fit_name, "ECx absolute", pool, control)
      )
      compare_observed_draws(
        fit,
        "ecx",
        pool,
        control,
        "relative",
        paste(fit_name, "ECx relative", pool, control)
      )
      compare_observed_draws(
        fit,
        "nsec",
        pool,
        control,
        label = paste(fit_name, "NSEC", pool, control)
      )
    }
  }
})

testthat::test_that("numeric controls and a one-concentration level agree", {
  number <- min(identity_fit$fit$data$x) / 2
  for (metric in c("ecx", "nsec")) {
    compare_observed_draws(
      identity_fit,
      metric,
      "mixture",
      number,
      label = paste(metric, "numeric control")
    )
  }
  one <- identity_fit
  one$fit$data <- one$fit$data[
    one$fit$data$g != "d" | one$fit$data$x == min(one$fit$data$x),
  ]
  for (metric in c("ecx", "nsec")) {
    compare_observed_draws(
      one,
      metric,
      "mixture",
      "own",
      label = paste(metric, "one-concentration level")
    )
  }
})

testthat::test_that("model-average levels are mixed within each equation", {
  model_set <- load_observed_fixture("bayesnec_ogl_manec")
  for (pool in c("none", "mixture")) {
    for (metric in c("ecx", "nsec")) {
      compare_observed_draws(
        model_set,
        metric,
        pool,
        "own",
        label = paste("model set", metric, pool)
      )
    }
  }
})

testthat::test_that("a recorded control below the data minimum is honoured", {
  fit <- load_observed_fixture("bayesnec_ecx4param")
  fit$x_control <- min(fit$fit$data$x) / 2
  for (control in c("own", "shared")) {
    for (metric in c("ecx", "nsec")) {
      compare_observed_draws(
        fit,
        metric,
        "none",
        control,
        label = paste("recorded control", metric, control)
      )
    }
  }
})
