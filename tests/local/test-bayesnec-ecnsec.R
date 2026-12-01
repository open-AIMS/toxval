# Compare each NSEC and its effect with bayesnec predev 3ee59aea.
# Run from the package root with testthat::test_file(), package = "toxval",
# and load_package = "source".

skip_if_not_installed("bayesnec")

load_ecnsec_fixture <- function(name) {
  env <- new.env(parent = emptyenv())
  load(
    test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

test_that("NSEC effects agree with bayesnec on matching draws", {
  data_env <- new.env(parent = emptyenv())
  data("manec_example", package = "bayesnec", envir = data_env)
  manec <- data_env$manec_example
  fits <- list(
    ecx4param = suppressMessages(bayesnec::pull_out(
      manec,
      model = "ecx4param"
    )),
    nec4param = suppressMessages(bayesnec::pull_out(
      manec,
      model = "nec4param"
    )),
    model_set = manec,
    stored_fixture = load_ecnsec_fixture("bayesnec_manec_example"),
    censored_fixture = load_ecnsec_fixture("bnec_model_1")
  )
  for (name in names(fits)) {
    fit <- fits[[name]]
    pred <- toxval_predict(fit, resolution = 200)
    bayesnec_result <- suppressWarnings(suppressMessages(bayesnec::nsec(
      fit,
      sig_val = 0.01,
      resolution = 200,
      posterior = TRUE
    )))
    bayesnec_nsec <- as.numeric(bayesnec_result)
    for (type in c("absolute", "relative", "range")) {
      toxval_result <- suppressWarnings(nsec(
        pred,
        sig_val = 0.01,
        type = type,
        draws = TRUE
      ))
      decreasing <- toxval_result[toxval_result$direction == "decreasing", ]
      toxval_nsec <- decreasing$draws[[1]]$value.draw
      toxval_effect <- decreasing$draws[[1]]$ecnsec.draw
      bayesnec_effect <- if (type == "absolute") {
        as.numeric(attr(bayesnec_result, "ecnsec_relativeP")) / 100
      } else {
        as.numeric(suppressWarnings(suppressMessages(bayesnec::ecnsec(
          fit,
          type = type,
          sig_val = 0.01,
          resolution = 200,
          posterior = TRUE
        )))) /
          100
      }

      expect_identical(as.numeric(toxval_nsec), bayesnec_nsec, info = name)
      expect_identical(
        is.na(toxval_effect),
        is.na(bayesnec_effect),
        info = name
      )
      expect_identical(
        is.infinite(toxval_effect),
        is.infinite(bayesnec_effect),
        info = name
      )
      finite <- is.finite(toxval_effect) & is.finite(bayesnec_effect)
      effect_difference <- if (any(finite)) {
        max(abs(toxval_effect[finite] - bayesnec_effect[finite]))
      } else {
        0
      }
      at_control <- is.finite(toxval_nsec) & toxval_nsec == pred$meta$x_control
      negative <- is.finite(toxval_effect) & toxval_effect < 0

      expect_lte(effect_difference, 1e-12)
      expect_identical(
        toxval_effect[at_control],
        rep(0, sum(at_control)),
        info = name
      )
      if (name == "censored_fixture" && type == "range") {
        expect_gt(sum(is.infinite(toxval_effect)), 0)
      }
      nsec_finite <- is.finite(toxval_nsec) & is.finite(bayesnec_nsec)
      nsec_difference <- max(abs(
        toxval_nsec[nsec_finite] - bayesnec_nsec[nsec_finite]
      ))
      cat(sprintf(
        "%s %s: draws=%d at_control=%d negative=%d censored_effect=%d max_nsec_diff=%.12g max_effect_diff=%.12g\n",
        name,
        type,
        length(toxval_nsec),
        sum(at_control),
        sum(negative),
        sum(is.infinite(toxval_effect)),
        nsec_difference,
        effect_difference
      ))
    }
  }
})
