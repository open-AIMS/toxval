# Run from the package root with the pinned bayesnec library on R_LIBS.
testthat::skip_if_not_installed("bayesnec")

load_class_fixture <- function(name) {
  env <- new.env(parent = emptyenv())
  load(
    test_path("..", "testthat", "fixtures", paste0(name, ".rda")),
    envir = env
  )
  env[[name]]
}

compare_class_draws <- function(
  fit,
  label,
  metric,
  type,
  pool,
  control,
  extend,
  component = NULL,
  upper = 3,
  lower = -0.1,
  ecx_value = 10,
  sig_val = 0.01,
  known_difference = FALSE
) {
  common <- list(
    resolution = 30,
    x_control = control,
    extrapolate = if (extend) c(lower, upper) else FALSE
  )
  if (!is.null(pool)) {
    common$pool <- pool
  }
  if (metric == "ecx") {
    tv_args <- c(
      list(
        object = fit,
        proportion = ecx_value / 100,
        type = type,
        draws = TRUE
      ),
      common
    )
    bn_args <- c(
      list(object = fit, ecx_val = ecx_value, type = type, posterior = TRUE),
      common
    )
  } else {
    tv_args <- c(
      list(object = fit, type = type, sig_val = sig_val, draws = TRUE),
      common
    )
    bn_args <- c(
      list(object = fit, sig_val = sig_val, posterior = TRUE),
      common
    )
  }
  if (!is.null(component)) {
    name <- if (inherits(fit, "bayesnechurdlefit")) "which" else "dpar"
    tv_args[[name]] <- component
    bn_args[[name]] <- component
  }
  tv <- suppressMessages(suppressWarnings(do.call(
    if (metric == "ecx") toxval::ecx else toxval::nsec,
    tv_args
  )))
  bn <- suppressMessages(suppressWarnings(do.call(
    if (metric == "ecx") bayesnec::ecx else bayesnec::nsec,
    bn_args
  )))
  actual <- lapply(base::which(tv$direction == "decreasing"), function(i) {
    tv$draws[[i]]$value.draw
  })
  expected <- if (is.list(bn)) unname(bn) else list(bn)
  testthat::expect_identical(length(actual), length(expected))
  maximum <- 0
  paired <- 0L
  for (i in seq_along(actual)) {
    a <- actual[[i]]
    b <- as.numeric(expected[[i]])
    if (!known_difference) {
      testthat::expect_identical(is.infinite(a), is.infinite(b))
      testthat::expect_identical(
        sign(a[is.infinite(a)]),
        sign(b[is.infinite(b)])
      )
    }
    finite <- is.finite(a) & is.finite(b)
    paired <- paired + sum(finite)
    if (any(finite)) {
      difference <- max(abs(a[finite] - b[finite]))
      maximum <- max(maximum, difference)
      if (!known_difference) testthat::expect_lte(difference, 2e-5)
    }
  }
  if (paired == 0L) {
    stop(
      "No finite paired draw for ",
      paste(
        label,
        metric,
        type,
        pool,
        control,
        extend,
        if (is.null(component)) "combined" else component
      ),
      call. = FALSE
    )
  }
  cat(sprintf(
    "%s,%s,%s,%s,%s,%s,%s,%.9g\n",
    label,
    if (is.null(pool)) "none" else pool,
    control,
    metric,
    type,
    if (extend) "extended" else "tested",
    if (is.null(component)) "combined" else component,
    maximum
  ))
  invisible(maximum)
}

testthat::test_that("group and joint ECx and NSEC draws agree per setting", {
  for (name in c("bayesnec_group_unequal", "bayesnec_joint_shifted")) {
    fit <- load_class_fixture(name)
    for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
      for (control in list("own", "shared", 0.1)) {
        for (extend in c(FALSE, TRUE)) {
          for (type in c("absolute", "relative")) {
            compare_class_draws(
              fit,
              name,
              "ecx",
              type,
              pool,
              control,
              extend,
              ecx_value = 50
            )
            if (type == "absolute") {
              nsec_fit <- if (
                name == "bayesnec_group_unequal" &&
                  pool == "mean_estimate" &&
                  identical(control, "own")
              ) {
                load_class_fixture("bayesnec_group_plates")
              } else {
                fit
              }
              compare_class_draws(
                nsec_fit,
                if (identical(nsec_fit, fit)) name else "bayesnec_group_plates",
                "nsec",
                type,
                pool,
                control,
                extend
              )
            }
          }
        }
      }
    }
  }
})

testthat::test_that("observed plate and log fits agree per draw", {
  plate_settings <- list(
    list("none", "own", FALSE, "ecx", "absolute"),
    list("none", "own", FALSE, "ecx", "relative"),
    list("none", "own", FALSE, "nsec", "absolute"),
    list("mixture", "shared", TRUE, "ecx", "absolute"),
    list("mean_estimate", 0.05, FALSE, "ecx", "absolute"),
    list("mean_curve", "own", TRUE, "ecx", "absolute"),
    list("mean_curve", "own", TRUE, "nsec", "absolute")
  )
  for (name in c("bayesnec_group_plates", "bayesnec_joint_plates")) {
    fit <- load_class_fixture(name)
    for (setting in plate_settings) {
      compare_class_draws(
        fit,
        name,
        setting[[4L]],
        setting[[5L]],
        setting[[1L]],
        setting[[2L]],
        setting[[3L]],
        upper = 4,
        known_difference = identical(setting[[1L]], "mean_curve") &&
          identical(setting[[2L]], "own")
      )
    }
  }
  fit <- load_class_fixture("bayesnec_joint_log")
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    compare_class_draws(
      fit,
      "bayesnec_joint_log",
      "ecx",
      "absolute",
      pool,
      "own",
      TRUE,
      lower = 0.01,
      ecx_value = 50
    )
    nsec_fit <- if (pool == "mean_estimate") {
      load_class_fixture("bayesnec_joint_plates")
    } else {
      fit
    }
    compare_class_draws(
      nsec_fit,
      if (identical(nsec_fit, fit)) {
        "bayesnec_joint_log"
      } else {
        "bayesnec_joint_plates"
      },
      "nsec",
      "absolute",
      pool,
      "own",
      TRUE,
      lower = 0.01
    )
  }
})

testthat::test_that("observed hurdle components and count means agree", {
  fit <- load_class_fixture("bayesnec_hurdle_plates")
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (control in list("own", "shared")) {
      for (extend in c(FALSE, TRUE)) {
        for (metric in c("ecx", "nsec")) {
          compare_class_draws(
            fit,
            "bayesnec_hurdle_plates",
            metric,
            "absolute",
            pool,
            control,
            extend,
            "combined",
            upper = 4
          )
        }
      }
    }
  }
  for (component in c("growth", "survival")) {
    for (metric in c("ecx", "nsec")) {
      compare_class_draws(
        fit,
        "bayesnec_hurdle_plates",
        metric,
        "absolute",
        "none",
        "own",
        FALSE,
        component,
        upper = 4
      )
      compare_class_draws(
        fit,
        "bayesnec_hurdle_plates",
        metric,
        "absolute",
        "mean_curve",
        "shared",
        TRUE,
        component,
        upper = 4
      )
    }
  }
  count <- load_class_fixture("bayesnec_hurdle_log")
  attr(count$growth$bayesnecformula, "bayesnec_internal_truncation") <- TRUE
  count$growth$fit$family$family <- "poisson"
  for (component in c("combined", "growth")) {
    compare_class_draws(
      count,
      "hurdle_positive_poisson",
      "ecx",
      "absolute",
      NULL,
      "own",
      FALSE,
      component
    )
    compare_class_draws(
      count,
      "hurdle_positive_poisson",
      "nsec",
      "absolute",
      NULL,
      "own",
      FALSE,
      component
    )
  }
  count$growth$fit$family$family <- "negbinomial"
  for (component in c("combined", "growth")) {
    compare_class_draws(
      count,
      "hurdle_positive_negbinomial",
      "ecx",
      "absolute",
      NULL,
      "own",
      FALSE,
      component
    )
  }
})

testthat::test_that("factorised hurdle draws agree for each component", {
  fit <- load_class_fixture("bayesnec_hurdle_log")
  for (component in c("combined", "growth", "survival")) {
    for (control in list("own", "shared", 0.1)) {
      for (extend in c(FALSE, TRUE)) {
        compare_class_draws(
          fit,
          "bayesnec_hurdle_log",
          "ecx",
          "absolute",
          NULL,
          control,
          extend,
          component,
          lower = 0.01
        )
        compare_class_draws(
          fit,
          "bayesnec_hurdle_log",
          "nsec",
          "absolute",
          NULL,
          control,
          extend,
          component,
          lower = 0.01
        )
      }
    }
  }
  testthat::expect_error(
    toxval::ecx(fit, type = "relative"),
    "unavailable for the selected hurdle curve"
  )
  testthat::expect_error(
    bayesnec::ecx(fit, type = "relative"),
    "not defined for a hurdle fit"
  )
})

testthat::test_that("zero-inflated joint levels use toxval's relative asymptote", {
  fit <- load_class_fixture("bayesnec_joint_zip")
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (control in list("own", "shared")) {
      compare_class_draws(
        fit,
        "bayesnec_joint_zip",
        "ecx",
        "absolute",
        pool,
        control,
        FALSE
      )
      compare_class_draws(
        fit,
        "bayesnec_joint_zip",
        "nsec",
        "absolute",
        pool,
        control,
        FALSE
      )
      compare_class_draws(
        fit,
        "bayesnec_joint_zip",
        "ecx",
        "relative",
        pool,
        control,
        FALSE,
        known_difference = TRUE
      )
    }
  }
})

testthat::test_that("joint hurdle draws agree for each distributional block", {
  fit <- load_class_fixture("bayesnec_joint_hurdle_gamma")
  for (component in list(NULL, "mu", "hu")) {
    for (control in list("own", "shared", 0.1)) {
      for (extend in c(FALSE, TRUE)) {
        compare_class_draws(
          fit,
          "bayesnec_joint_hurdle_gamma",
          "ecx",
          "absolute",
          NULL,
          control,
          extend,
          component
        )
        compare_class_draws(
          fit,
          "bayesnec_joint_hurdle_gamma",
          "nsec",
          "absolute",
          NULL,
          control,
          extend,
          component
        )
        if (!is.null(component)) {
          compare_class_draws(
            fit,
            "bayesnec_joint_hurdle_gamma",
            "ecx",
            "relative",
            NULL,
            control,
            extend,
            component
          )
        }
      }
    }
  }
})

testthat::test_that("nested unequal group levels agree per source draw", {
  fit <- load_class_fixture("bayesnec_group_unequal")
  fit$fits$b <- load_class_fixture("bayesnec_ogl_identity")
  da <- fit$fits$a$fit$data
  db <- fit$fits$b$fit$data
  fit$data <- rbind(
    data.frame(x = da$x, y = da$y, site = factor("a", levels = c("a", "b"))),
    data.frame(x = db$x, y = db$y_g, site = factor("b", levels = c("a", "b")))
  )
  fit$n <- c(nrow(da), nrow(db))
  for (pool in c("none", "mixture", "mean_estimate")) {
    for (control in list("own", "shared")) {
      for (metric in c("ecx", "nsec")) {
        finite_fit <- if (
          metric == "nsec" &&
            pool == "mean_estimate" &&
            identical(control, "own")
        ) {
          load_class_fixture("bayesnec_group_plates")
        } else {
          fit
        }
        compare_class_draws(
          finite_fit,
          if (identical(finite_fit, fit)) {
            "bayesnec_group_nested_unequal"
          } else {
            "bayesnec_group_plates"
          },
          metric,
          "absolute",
          pool,
          control,
          FALSE,
          ecx_value = if (metric == "ecx") 50 else 10,
          known_difference = metric == "ecx" &&
            pool != "none" &&
            identical(control, "own")
        )
      }
    }
  }
})

testthat::test_that("group levels that are model sets agree per draw", {
  fit <- load_class_fixture("bayesnec_group_unequal")
  model_set <- load_class_fixture("bayesnec_manec_example")
  fit$fits <- list(a = model_set, b = model_set)
  fit$formula <- model_set$mod_fits[[1]]$bayesnecformula
  fit$family <- model_set$mod_fits[[1]]$fit$family
  data <- model_set$mod_fits[[1]]$fit$data
  fit$data <- rbind(
    transform(data, site = factor("a", levels = c("a", "b"))),
    transform(data, site = factor("b", levels = c("a", "b")))
  )
  fit$n <- c(nrow(data), nrow(data))
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (control in list("own", "shared")) {
      compare_class_draws(
        fit,
        "bayesnec_group_model_sets",
        "ecx",
        "absolute",
        pool,
        control,
        FALSE
      )
      compare_class_draws(
        fit,
        "bayesnec_group_model_sets",
        "nsec",
        "absolute",
        pool,
        control,
        FALSE
      )
    }
  }
})

testthat::test_that("joint observed assignments match bayesnec", {
  fit <- load_class_fixture("bayesnec_joint_plates")
  pred <- toxval::toxval_predict(fit, resolution = 30)
  for (level in fit$levels) {
    adapter <- bayesnec:::joint_level_fit(fit, level)
    spec <- bayesnec:::observed_level_spec(adapter)
    testthat::expect_identical(
      pred$meta$population_owner[[level]],
      bayesnec:::observed_assignment(spec, brms::ndraws(fit$fit))
    )
  }
})

testthat::test_that("composed prediction curves match bayesnec methods", {
  for (name in c("bayesnec_group_unequal", "bayesnec_joint_shifted")) {
    fit <- load_class_fixture(name)
    pred <- toxval::toxval_predict(fit, resolution = 30)
    for (i in seq_along(fit$levels)) {
      if (inherits(fit, "bayesnecgroupfit")) {
        level <- fit$fits[[i]]
        newdata <- bayesnec::bnec_newdata(
          level,
          resolution = 30,
          x_range = range(pred$x_vec[[i]])
        )
        expected <- brms::posterior_epred(level, newdata = newdata)
      } else {
        newdata <- bayesnec::bnec_newdata(
          fit,
          resolution = 30,
          x_range = range(pred$x_vec[[i]])
        )
        newdata <- newdata[
          as.character(newdata[[fit$group_var]]) == fit$levels[i],
          ,
          drop = FALSE
        ]
        expected <- brms::posterior_epred(fit, newdata = newdata)
      }
      testthat::expect_equal(
        pred$curves[[i]],
        expected[seq_len(nrow(pred$curves[[i]])), , drop = FALSE],
        tolerance = 1e-12
      )
    }
  }
  fit <- load_class_fixture("bayesnec_hurdle_log")
  for (component in c("combined", "growth", "survival")) {
    pred <- toxval::toxval_predict(fit, resolution = 30, which = component)
    newdata <- bayesnec::bnec_newdata(
      fit,
      resolution = 30,
      x_range = range(pred$x_vec)
    )
    newdata$x <- as.numeric(pred$x_vec)
    testthat::expect_equal(
      pred$curves[[1]],
      brms::posterior_epred(fit, which = component, newdata = newdata),
      tolerance = 1e-12
    )
  }
})

testthat::test_that("recorded plate controls agree per draw", {
  group <- load_class_fixture("bayesnec_group_plates")
  for (i in seq_along(group$fits)) {
    group$fits[[i]]$call_args$x_control <- 0.05
  }
  joint <- load_class_fixture("bayesnec_joint_plates")
  joint$call_args$x_control <- 0.05
  hurdle <- load_class_fixture("bayesnec_hurdle_plates")
  hurdle$survival$call_args$x_control <- 0.05
  for (fit in list(group, joint, hurdle)) {
    label <- class(fit)[1L]
    for (metric in c("ecx", "nsec")) {
      compare_class_draws(
        fit,
        paste0(label, "_recorded"),
        metric,
        "absolute",
        "none",
        "own",
        FALSE,
        upper = 4
      )
    }
  }
})

testthat::test_that("group fitted-axis extensions agree per draw", {
  fit <- load_class_fixture("bayesnec_group_log")
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (metric in c("ecx", "nsec")) {
      compare_class_draws(
        fit,
        "bayesnec_group_log",
        metric,
        "absolute",
        pool,
        "shared",
        TRUE,
        lower = 0.01
      )
    }
  }
})

testthat::test_that("single observed mean curves censor below their start", {
  group <- load_class_fixture("bayesnec_group_plates")
  hurdle <- load_class_fixture("bayesnec_hurdle_plates")
  for (fit in list(group$fits$a, group$fits$b, hurdle$growth)) {
    tv <- suppressMessages(suppressWarnings(toxval::nsec(
      fit,
      pool = "mean_curve",
      resolution = 30,
      draws = TRUE
    )))
    bn <- suppressMessages(suppressWarnings(bayesnec::nsec(
      fit,
      pool = "mean_curve",
      resolution = 30,
      posterior = TRUE
    )))
    actual <- tv$draws[[which(tv$direction == "decreasing")]]$value.draw
    expected <- as.numeric(bn)
    testthat::expect_identical(is.infinite(actual), is.infinite(expected))
    testthat::expect_identical(
      sign(actual[is.infinite(actual)]),
      sign(expected[is.infinite(expected)])
    )
    finite <- is.finite(actual) & is.finite(expected)
    testthat::expect_true(any(finite))
    testthat::expect_lte(max(abs(actual[finite] - expected[finite])), 2e-5)
  }
})
