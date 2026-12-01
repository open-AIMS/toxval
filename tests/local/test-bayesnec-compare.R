# Comparisons of toxval's estimates with bayesnec's own on bnec() fits
# (BAYESNEC-claude.md §2.2 and task 5). Run by hand from the repository root:
#
#   testthat::test_file(
#     "tests/local/test-bayesnec-compare.R",
#     package = "toxval",
#     load_package = "source"
#   )
#
# The robustness fits are compared too when they have been made with the
# scripts in bayesnec-robustness/; otherwise that test is skipped.

skip_if_not_installed("bayesnec")

resolution <- 200

load_fixture <- function(name) {
  env <- new.env()
  load(
    test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

# The decreasing absolute EC10 of every realisation from each package, whether
# both found a crossing within the grid, and an upper bound on one search step
paired_ecx <- function(fit) {
  pred <- toxval_predict(fit, resolution = resolution)
  toxval_draws <- toxval:::compute_ecx(pred, proportion = 0.1)$draws[[1]]
  bnec_draws <- suppressWarnings(suppressMessages(bayesnec::ecx(
    fit,
    ecx_val = 10,
    resolution = resolution,
    posterior = TRUE
  )))
  crossed <- is.finite(toxval_draws) & is.finite(bnec_draws)
  # a model set records no censoring, so the finite values are compared
  censored <- attr(bnec_draws, "censored")
  if (!is.null(censored)) {
    crossed <- crossed & !censored$above & !censored$below
  }
  axis <- attr(pred$x_vec, "fitted_axis")
  step <- if (is.null(axis)) {
    max(diff(pred$x_vec))
  } else {
    inverse <- axis$inverse
    derivative <- if (is.function(inverse)) {
      body <- stats::D(body(inverse), "x")
      eval(call("function", as.pairlist(alist(x = )), body), baseenv())
    } else {
      function(x) diff(inverse$recorded) / diff(inverse$values)
    }
    max(diff(axis$values)) * max(abs(derivative(axis$values)))
  }
  list(
    toxval = toxval_draws,
    bayesnec = as.numeric(bnec_draws),
    crossed = crossed,
    step = step
  )
}

# toxval interpolates the crossing exactly. bayesnec finds the root of the same
# interpolant with its own zero_crossings(), whose tolerance is
# .Machine$double.eps^0.25 in fitted grid steps. Convert to the recorded scale
# with the largest derivative of the inverse over that grid.
expect_same_crossing <- function(toxval, bayesnec, step, info = NULL) {
  expect_lte(
    max(abs(toxval - bayesnec)),
    .Machine$double.eps^0.25 * step,
    label = paste("largest difference", info)
  )
}

test_that("the decreasing absolute ECx of each realisation equals bayesnec's", {
  fixtures <- c(
    "bnec_model_1",
    "bayesnec_nec4param",
    "bayesnec_ecx4param",
    "bayesnec_binomial",
    "bayesnec_manec_example"
  )
  for (name in fixtures) {
    paired <- paired_ecx(load_fixture(name))
    expect_gt(sum(paired$crossed), 0)
    expect_same_crossing(
      paired$toxval[paired$crossed],
      paired$bayesnec[paired$crossed],
      paired$step,
      info = name
    )
  }
})

test_that("a crf(log(x)) fit reports ECx on the recorded scale", {
  fit <- load_fixture("bayesnec_logx")
  paired <- paired_ecx(fit)

  expect_gt(sum(paired$crossed), 0)
  expect_same_crossing(
    paired$toxval[paired$crossed],
    paired$bayesnec[paired$crossed],
    paired$step
  )

  fitted_scale <- suppressWarnings(suppressMessages(bayesnec::ecx(
    fit,
    ecx_val = 10,
    resolution = resolution,
    posterior = TRUE,
    x_scale = "fitted"
  )))
  expect_equal(
    exp(as.numeric(fitted_scale)[paired$crossed]),
    paired$bayesnec[paired$crossed],
    tolerance = 1e-12
  )

  toxval_nsec <- nsec(fit, resolution = resolution, draws = TRUE)$draws[[
    1
  ]]$value.draw
  bnec_nsec <- as.numeric(bayesnec::nsec(
    fit,
    resolution = resolution,
    posterior = TRUE
  ))
  fitted_nsec <- as.numeric(bayesnec::nsec(
    fit,
    resolution = resolution,
    posterior = TRUE,
    x_scale = "fitted"
  ))
  expect_same_crossing(toxval_nsec, bnec_nsec, paired$step)
  expect_equal(exp(fitted_nsec), bnec_nsec, tolerance = 1e-12)
})

test_that("an xform on a crf(log(x)) fit acts on the recorded scale in both", {
  fit <- load_fixture("bayesnec_logx")
  paired <- paired_ecx(fit)
  to_ug <- function(x) 1000 * x

  toxval_ecx <- ecx(
    fit,
    proportion = 0.1,
    resolution = resolution,
    xform = to_ug,
    draws = TRUE
  )
  toxval_draws <- toxval_ecx$draws[[
    which(toxval_ecx$direction == "decreasing")
  ]]$value.draw
  # bayesnec warns that xform acts on the recorded concentration
  bnec_draws <- as.numeric(suppressWarnings(suppressMessages(bayesnec::ecx(
    fit,
    ecx_val = 10,
    resolution = resolution,
    posterior = TRUE,
    xform = to_ug
  ))))
  expect_same_crossing(
    toxval_draws[paired$crossed],
    bnec_draws[paired$crossed],
    1000 * paired$step
  )
  expect_equal(
    bnec_draws[paired$crossed],
    to_ug(paired$bayesnec[paired$crossed]),
    tolerance = 1e-12
  )

  toxval_nsec <- nsec(
    fit,
    resolution = resolution,
    xform = to_ug,
    draws = TRUE
  )$draws[[1]]$value.draw
  bnec_nsec <- as.numeric(suppressWarnings(bayesnec::nsec(
    fit,
    resolution = resolution,
    posterior = TRUE,
    xform = to_ug
  )))
  expect_same_crossing(toxval_nsec, bnec_nsec, 1000 * paired$step)
})

test_that("the component NSEC on manec_example equals bayesnec's", {
  fit <- load_fixture("bayesnec_manec_example")
  pred <- toxval_predict(fit, resolution = resolution)
  toxval_nsec <- nsec(
    fit,
    sig_val = 0.01,
    resolution = resolution,
    draws = TRUE
  )
  decreasing <- toxval_nsec[toxval_nsec$direction == "decreasing", ]
  toxval_draws <- decreasing$draws[[1]]$value.draw
  bnec_posterior <- suppressMessages(bayesnec::nsec(
    fit,
    sig_val = 0.01,
    resolution = resolution,
    posterior = TRUE
  ))
  bnec_draws <- as.numeric(bnec_posterior)
  censored <- attr(bnec_posterior, "censored")
  if (!is.null(censored)) {
    expect_identical(is.infinite(toxval_draws), censored$above)
  }
  crossed <- is.finite(toxval_draws) & is.finite(bnec_draws)
  expect_same_crossing(
    toxval_draws[crossed],
    bnec_draws[crossed],
    max(diff(pred$x_vec))
  )

  expect_same_crossing(
    c(decreasing$estimate, decreasing$conf.low, decreasing$conf.high),
    unname(as.numeric(suppressMessages(bayesnec::nsec(
      fit,
      sig_val = 0.01,
      resolution = resolution
    )))),
    max(diff(pred$x_vec))
  )
})

test_that("a fit-time control gives bayesnec's EC10 and NSEC draws", {
  fit <- load_fixture("bayesnec_ecx4param")
  fit$call_args$x_control <- 0.001

  paired <- suppressWarnings(paired_ecx(fit))
  expect_true(all(paired$crossed))
  expect_same_crossing(paired$toxval, paired$bayesnec, paired$step)

  toxval_nsec <- suppressWarnings(nsec(
    fit,
    resolution = resolution,
    draws = TRUE
  ))
  decreasing <- toxval_nsec[toxval_nsec$direction == "decreasing", ]
  bnec_nsec <- suppressWarnings(suppressMessages(bayesnec::nsec(
    fit,
    resolution = resolution,
    posterior = TRUE
  )))
  expect_identical(decreasing$draws[[1]]$value.draw, as.numeric(bnec_nsec))
})

test_that("the robustness fits give bayesnec's ECx in each realisation", {
  fit_dir <- Sys.getenv(
    "TOXVAL_ROBUSTNESS_DIR",
    file.path(tools::R_user_dir("toxval", "cache"), "bayesnec-robustness")
  )
  paths <- list.files(fit_dir, pattern = "[.]rds$", full.names = TRUE)
  paths <- paths[!grepl("[.]error[.]rds$|^compare-", basename(paths))]
  skip_if(length(paths) == 0, "the robustness fits have not been made")

  for (path in paths) {
    fit <- readRDS(path)
    if (!inherits(fit, c("bayesnecfit", "bayesmanecfit"))) {
      next
    }
    paired <- tryCatch(paired_ecx(fit), error = function(e) e)
    if (inherits(paired, "error")) {
      # a refused structure, such as a two-part family, is not compared
      next
    }
    if (any(paired$crossed)) {
      expect_same_crossing(
        paired$toxval[paired$crossed],
        paired$bayesnec[paired$crossed],
        paired$step,
        info = basename(path)
      )
    }
  }
})
