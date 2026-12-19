# new_toxval_pred -----------------------------------------------------------

# A valid ungrouped meta list, with any element overridden by `...`. Every test
# below starts from a valid object and breaks one thing, so that the assertion
# names the rule being tested rather than whatever fails first.
pred_meta <- function(...) {
  meta <- list(
    source_class = "brmsfit",
    x_var = "x",
    group_var = NULL,
    multi_var = NULL,
    resolution = 4,
    x_range = c(0, 3),
    x_control = 0,
    family = "gaussian",
    realisation = "draws",
    n_realisation = 2,
    seed = NULL
  )
  changes <- list(...)
  meta[names(changes)] <- changes
  meta
}

# The keys of an ungrouped fit when called with no arguments, otherwise a data
# frame of the descriptor columns supplied
pred_keys <- function(...) {
  if (length(list(...)) == 0) {
    return(data.frame(row.names = 1L))
  }
  data.frame(...)
}

pred_curve <- function(nrow = 2, ncol = 4) {
  matrix(as.double(seq_len(nrow * ncol)), nrow = nrow)
}

test_that("new_toxval_pred infers metadata for an external curve", {
  curves <- list(pred_curve())
  pred <- new_toxval_pred(curves, x_vec = 0:3)

  expect_identical(pred$keys, pred_keys())
  expect_identical(
    pred$meta,
    list(
      source_class = "external",
      x_var = "x",
      group_var = NULL,
      multi_var = NULL,
      resolution = 4L,
      x_range = c(0L, 3L),
      x_control = 0L,
      family = NULL,
      realisation = "draws",
      n_realisation = 2L,
      seed = NULL
    )
  )
})

test_that("a partial meta overrides only named fields", {
  pred <- new_toxval_pred(
    list(pred_curve()),
    x_vec = 0:3,
    meta = list(source_class = "simulated", family = "gaussian", seed = 42L)
  )

  expect_identical(pred$meta$source_class, "simulated")
  expect_identical(pred$meta$family, "gaussian")
  expect_identical(pred$meta$seed, 42L)
  expect_identical(pred$meta$resolution, 4L)
  expect_identical(pred$meta$n_realisation, 2L)
  expect_identical(pred$meta$realisation, "draws")
})

test_that("response names are inferred and grouped keys need group_var", {
  keys <- pred_keys(response = factor(c("growth", "survival")))
  pred <- new_toxval_pred(
    list(pred_curve(), pred_curve()),
    keys = keys,
    x_vec = 0:3
  )
  expect_identical(pred$meta$multi_var, c("growth", "survival"))

  grouped <- pred_keys(group = factor(c("A", "B")))
  expect_error(
    new_toxval_pred(list(pred_curve(), pred_curve()), grouped, 0:3),
    "`meta\\$group_var` must be supplied"
  )
  pred <- new_toxval_pred(
    list(pred_curve(), pred_curve()),
    grouped,
    0:3,
    meta = list(group_var = "site")
  )
  expect_identical(pred$meta$group_var, "site")
})

test_that("a named family keeps response names inferred from keys", {
  keys <- pred_keys(response = factor(c("growth", "survival")))
  family <- c(growth = "gaussian", survival = "binomial")
  pred <- new_toxval_pred(
    list(pred_curve(), pred_curve()),
    keys,
    0:3,
    meta = list(family = family)
  )
  expect_identical(pred$meta$multi_var, c("growth", "survival"))
  expect_identical(pred$meta$family, family)
})

test_that("malformed curves and empty grids give input errors", {
  matrix <- pred_curve()
  expect_error(
    new_toxval_pred(matrix, x_vec = 0:3),
    "`curves` must be a list of matrices; wrap one matrix in `list\\(\\)`"
  )
  expect_error(
    new_toxval_pred(list(matrix[1, ]), x_vec = 0:3),
    "`curves\\[\\[1\\]\\]` must be a matrix"
  )
  expect_error(
    new_toxval_pred(matrix[1, ], x_vec = 0:3),
    "`curves` must be a list"
  )
  expect_error(
    new_toxval_pred(as.data.frame(matrix), x_vec = 0:3),
    "`curves` must be a list of matrices, not a data frame"
  )
  expect_error(
    new_toxval_pred(list(), x_vec = 0:3),
    "`curves` must contain at least one matrix"
  )
  expect_error(
    new_toxval_pred(list(matrix), x_vec = list()),
    "`x_vec` must contain at least one grid"
  )
  expect_error(
    new_toxval_pred(list(matrix), x_vec = numeric()),
    "`x_vec` must have at least 2 values"
  )
})

test_that("partial metadata refuses unknown and ambiguous names", {
  make_pred <- function(meta) {
    new_toxval_pred(list(pred_curve()), x_vec = 0:3, meta = meta)
  }
  expect_error(
    make_pred(list(realization = "bootstrap")),
    "Did you mean `realisation`"
  )
  expect_error(make_pred(list(familly = "binomial")), "Did you mean `family`")
  expect_error(make_pred(setNames(list("gaussian"), "")), "non-empty name")
  expect_error(
    make_pred(list(family = "gaussian", family = "beta")),
    "`family` is duplicated"
  )
  expect_identical(make_pred(list(sig_val = 0.05))$meta$sig_val, 0.05)
})

test_that("list grids and a fitted axis infer their settings", {
  grids <- list(0:3, c(1, 2, 4, 8, 16))
  pred <- new_toxval_pred(
    list(pred_curve(), pred_curve(ncol = 5)),
    pred_keys(group = factor(c("A", "B"))),
    grids,
    meta = list(group_var = "site")
  )
  expect_identical(pred$meta$resolution, c(4L, 5L))
  expect_identical(pred$meta$x_range, list(c(0L, 3L), c(1, 16)))
  expect_identical(pred$meta$x_control, c(0, 1))

  grid <- c(0, 1, 2, 3)
  attr(grid, "fitted_axis") <- list(values = grid, inverse = identity)
  fitted <- new_toxval_pred(list(pred_curve()), x_vec = grid)
  expect_identical(fitted$meta$x_axis, "fitted")
})

test_that("a fitted axis is inferred with otherwise complete metadata", {
  grid <- c(0, 1, 2, 3)
  attr(grid, "fitted_axis") <- list(values = grid, inverse = identity)
  pred <- new_toxval_pred(list(pred_curve()), pred_keys(), grid, pred_meta())
  expect_identical(pred$meta$x_axis, "fitted")
})

test_that("inconsistent supplied metadata is refused", {
  make_pred <- function(meta) {
    new_toxval_pred(list(pred_curve()), x_vec = 0:3, meta = meta)
  }
  expect_error(make_pred(list(resolution = 5L)), "number of values in `x_vec`")
  expect_error(make_pred(list(x_range = c(0, 4))), "range of `x_vec`")
  expect_error(
    make_pred(list(x_control = 1)),
    "must start at `meta\\$x_control`"
  )
  expect_error(make_pred(list(n_realisation = 3L)), "must have 3 rows")
  expect_error(make_pred(list(x_axis = "fitted")), "requires the `fitted_axis`")
})

test_that("fully specified metadata keeps the existing object exactly", {
  curves <- list(pred_curve())
  keys <- pred_keys()
  grid <- c(0, 1, 2, 3)
  meta <- pred_meta(x_axis = "recorded")
  actual <- new_toxval_pred(curves, keys, grid, meta)
  expected <- structure(
    list(
      curves = curves,
      keys = keys,
      x_vec = grid,
      threshold = NULL,
      control = NULL,
      asymptote = NULL,
      meta = meta
    ),
    class = "toxval_pred"
  )
  expect_identical(actual, expected)
})

test_that("complete metadata still validates multivariate response names", {
  keys <- pred_keys(response = factor("growth"))
  expect_error(
    new_toxval_pred(list(pred_curve()), keys, 0:3, pred_meta()),
    "`meta\\$multi_var` must be supplied"
  )
})

test_that("compute_pred builds the same object with inferred fields", {
  curves <- list(pred_curve())
  grid <- c(0, 1, 2, 3)
  expected <- new_toxval_pred(
    curves,
    pred_keys(),
    grid,
    pred_meta(resolution = length(grid), n_realisation = nrow(curves[[1]]))
  )
  expect_identical(compute_pred(curves, grid), expected)
})

test_that("prediction methods preserve complete metadata and infer grid fields", {
  skip_if_not_installed("drc")
  data <- data.frame(x = 1:6, y = c(10, 9, 8, 6, 6, 4))
  glm_fit <- stats::glm(y ~ x, data = data)
  predictions <- list(
    brms = toxval_predict(brms_model_1, x_var = "x", resolution = 5),
    drc = toxval_predict(nsec_drc_1, resolution = 5, n_boot = 5, seed = 42),
    drc_set = toxval_predict(
      list(LL = nsec_drc_1),
      resolution = 5,
      n_boot = 5,
      seed = 42
    ),
    glm = toxval_predict(
      glm_fit,
      x_var = "x",
      resolution = 5,
      n_boot = 5,
      seed = 42
    )
  )
  if (requireNamespace("bayesnec", quietly = TRUE)) {
    predictions <- c(
      predictions,
      list(
        bnecfit = toxval_predict(bnec_model_1, resolution = 5),
        bayesnecfit = toxval_predict(bayesnec_nec4param, resolution = 5),
        bayesmanecfit = toxval_predict(bayesnec_manec_example, resolution = 5),
        bayesnecgroupfit = toxval_predict(
          bayesnec_group_unequal,
          resolution = 5
        ),
        bayesnecjointfit = toxval_predict(
          bayesnec_joint_shifted,
          resolution = 5
        ),
        bayesnechurdlefit = toxval_predict(bayesnec_hurdle_log, resolution = 5)
      )
    )
  }
  for (pred in predictions) {
    expect_identical(pred, do.call(new_toxval_pred, unclass(pred)))
    fields <- c("resolution", "x_range", "x_control", "n_realisation")
    partial <- pred$meta[setdiff(names(pred$meta), fields)]
    rebuilt <- new_toxval_pred(
      curves = pred$curves,
      keys = pred$keys,
      x_vec = pred$x_vec,
      meta = partial,
      threshold = pred$threshold,
      control = pred$control,
      asymptote = pred$asymptote
    )
    expect_identical(rebuilt$meta[fields], pred$meta[fields])
  }
})

test_that("estimators accept an external prediction with inferred metadata", {
  grid <- 0:4
  pred <- new_toxval_pred(
    list(rbind(10 - grid, 11 - 2 * grid)),
    x_vec = grid,
    meta = list(family = "gaussian")
  )
  ec <- ecx(pred, proportion = 0.1, draws = TRUE)
  expect_s3_class(ec, "toxval")
  expect_equal(ec$draws[[1]]$value.draw, c(1, 0.55))
  expect_equal(ec$estimate[1], 0.775)
  expect_s3_class(nsec(pred), "toxval")
})

test_that("external draw headers describe realisations", {
  pred <- new_toxval_pred(list(pred_curve()), x_vec = 0:3)
  result <- ecx(pred)
  expect_identical(
    pillar::tbl_sum(result)[["Settings"]],
    "resolution 4 | 2 realisations"
  )
})

test_that("relative effects name the constructor asymptote argument", {
  pred <- new_toxval_pred(list(pred_curve()), x_vec = 0:3)
  expect_error(
    suppressWarnings(ecx(pred, type = "relative")),
    "supply `asymptote` to `new_toxval_pred\\(\\)`"
  )
})

test_that("new_toxval_pred returns the documented slots for an ungrouped fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta()
  )

  expect_s3_class(result, "toxval_pred")
  expect_named(
    result,
    c("curves", "keys", "x_vec", "threshold", "control", "asymptote", "meta")
  )
  expect_length(result$curves, 1)
  expect_equal(dim(result$keys), c(1L, 0L))
  expect_identical(result$x_vec, c(0, 1, 2, 3))
  expect_null(result$threshold)
  expect_null(result$control)
  expect_null(result$asymptote)
})

test_that("recorded reference metadata is optional and valid per curve", {
  base <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = 0:3,
    meta = pred_meta()
  )
  expect_null(base$meta$sig_val)
  meta <- pred_meta(sig_val = 0.05)
  expect_s3_class(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = 0:3,
      meta = meta
    ),
    "toxval_pred"
  )
  for (value in c(0.5, 0.6)) {
    meta$sig_val <- value
    expect_s3_class(
      new_toxval_pred(
        curves = list(pred_curve()),
        keys = pred_keys(),
        x_vec = 0:3,
        meta = meta
      ),
      "toxval_pred"
    )
  }
  meta$sig_val <- 1
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = 0:3,
      meta = meta
    ),
    "less than 1"
  )
})

test_that("new_toxval_pred keeps the keys of a grouped fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(group = factor(c("A", "B"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site")
  )

  expect_equal(result$keys, data.frame(group = factor(c("A", "B"))))
  expect_identical(result$meta$group_var, "site")
})

test_that("new_toxval_pred keeps the keys of a multivariate fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(response = factor(c("growth", "survival"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(multi_var = c("growth", "survival"))
  )

  expect_equal(
    result$keys,
    data.frame(response = factor(c("growth", "survival")))
  )
  expect_identical(result$meta$multi_var, c("growth", "survival"))
})

test_that("new_toxval_pred keeps the keys of a grouped multivariate fit", {
  # built by hand to show the object can hold one curve per combination of
  # group and response
  keys <- pred_keys(
    group = factor(c("A", "A", "B", "B")),
    response = factor(c("growth", "survival", "growth", "survival"))
  )
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve(), pred_curve(), pred_curve()),
    keys = keys,
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site", multi_var = c("growth", "survival"))
  )

  expect_length(result$curves, 4)
  expect_equal(result$keys, keys)
  expect_identical(result$meta$group_var, "site")
  expect_identical(result$meta$multi_var, c("growth", "survival"))
})

test_that("new_toxval_pred accepts a threshold and a control", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(group = factor(c("A", "B"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site"),
    threshold = list(c(1.5, 1.7), c(2.1, 2.4)),
    control = list(c(10.2, 10.6), c(9.4, 9.9))
  )

  expect_equal(result$threshold[[1]], c(1.5, 1.7))
  expect_equal(result$control[[1]], c(10.2, 10.6))

  expect_equal(result$threshold[[2]], c(2.1, 2.4))
  expect_equal(result$control[[2]], c(9.4, 9.9))
})

test_that("an explicit control response is used by both estimators", {
  x <- 0:4
  pred <- compute_pred(
    curves = list(rbind(10 - x, 11 - x)),
    x_vec = x
  )
  controlled <- pred
  controlled$control <- list(c(12, 13))
  expect_silent(toxval:::validate_toxval_pred(controlled))
  expect_false(isTRUE(all.equal(
    ecx(pred)$control,
    ecx(controlled)$control
  )))
  expect_false(isTRUE(all.equal(
    nsec(pred)$reference,
    nsec(controlled)$reference
  )))
})

test_that("single-grid metadata keeps scalar and whole-number checks", {
  pred <- compute_pred(
    curves = list(matrix(c(10, 9, 8, 7, 11, 10, 9, 8), nrow = 2, byrow = TRUE)),
    x_vec = 0:3
  )
  bad_control <- pred
  bad_control$meta$x_control <- c(0, 0)
  expect_error(
    toxval:::validate_toxval_pred(bad_control),
    "one value for a single grid"
  )
  bad_original <- pred
  bad_original$meta$x_original_range <- c(0, 2)
  bad_original$meta$x_original_resolution <- 2.5
  expect_error(
    toxval:::validate_toxval_pred(bad_original),
    "x_original_resolution"
  )
})

test_that("new_toxval_pred accepts extra meta elements", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(dpar = "hu")
  )

  expect_identical(result$meta$dpar, "hu")
})

test_that("new_toxval_pred accepts the meta elements of a model average", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(
      draw_model = c("nec4param", "ecx4param"),
      model_weights = c(nec4param = 0.6, ecx4param = 0.3, nec3param = 0.1)
    )
  )

  expect_identical(result$meta$draw_model, c("nec4param", "ecx4param"))
  expect_named(
    result$meta$model_weights,
    c("nec4param", "ecx4param", "nec3param")
  )
})

test_that("new_toxval_pred accepts model_control of another length than the realisations", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(
      draw_model = c("nec4param", "ecx4param"),
      model_control = list(list(nec4param = c(10, 11, 12), ecx4param = 9))
    )
  )

  expect_identical(
    result$meta$model_control,
    list(list(nec4param = c(10, 11, 12), ecx4param = 9))
  )
})

test_that("new_toxval_pred errors on model_control without draw_model", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(model_control = list(list(nec4param = c(10, 11))))
    ),
    "`meta$model_control` requires `meta$draw_model`.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors when model_control does not match the keys", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(
        draw_model = c("nec4param", "nec4param"),
        model_control = list(list(nec4param = 10), list(nec4param = 10))
      )
    ),
    "`meta$model_control` must have 1 element to match the rows of `keys`, not 2.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors when model_control omits a model of draw_model", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(
        draw_model = c("nec4param", "ecx4param"),
        model_control = list(list(nec4param = c(10, 11)))
      )
    ),
    paste0(
      "`meta$model_control[[1]]` must have an element for every model in ",
      "`meta$draw_model`, including 'ecx4param'."
    ),
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors on a non-numeric model_control", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(
        draw_model = c("nec4param", "nec4param"),
        model_control = list(list(nec4param = "10"))
      )
    ),
    regexp = "`meta\\$model_control\\[\\[1\\]\\]\\$nec4param` must be numeric"
  )
})

test_that("new_toxval_pred errors when draw_model does not have one value per realisation", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(draw_model = "nec4param")
    ),
    regexp = "`meta\\$draw_model` must be length 2"
  )
})

test_that("new_toxval_pred errors on a missing value in draw_model", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(draw_model = c("nec4param", NA))
    ),
    regexp = "`meta\\$draw_model` must not have any missing values"
  )
})

test_that("new_toxval_pred errors when draw_model names a model without a weight", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(
        draw_model = c("nec4param", "nec3param"),
        model_weights = c(nec4param = 0.6, ecx4param = 0.4)
      )
    ),
    "`meta$draw_model` must name only models in `meta$model_weights`, not 'nec3param'.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors when model_weights do not sum to 1", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(model_weights = c(nec4param = 0.6, ecx4param = 0.3))
    ),
    "`meta$model_weights` must sum to 1, not 0.9.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors on unnamed model_weights", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(model_weights = c(0.6, 0.4))
    ),
    "`meta$model_weights` must be named, with a name for every model.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors on a model weight outside 0 to 1", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(model_weights = c(nec4param = 1.2, ecx4param = -0.2))
    ),
    regexp = "`meta\\$model_weights` must have values between 0 and 1"
  )
})

test_that("new_toxval_pred accepts a bootstrap source with a seed", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(
      source_class = "drc",
      realisation = "bootstrap",
      seed = 42,
      family = NULL
    )
  )

  expect_identical(result$meta$realisation, "bootstrap")
  expect_equal(result$meta$seed, 42)
  expect_null(result$meta$family)
})

test_that("new_toxval_pred accepts NA and Inf in a curve", {
  # a realisation that failed to predict is carried through to find_crossings(),
  # which returns NA for that draw rather than erroring
  curve <- pred_curve()
  curve[1, 2] <- NA
  curve[2, 3] <- Inf

  result <- new_toxval_pred(
    curves = list(curve),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta()
  )

  expect_identical(result$curves[[1]][1, 2], NA_real_)
})

test_that("new_toxval_pred infers a missing multi_var for univariate keys", {
  pred <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta()[-4]
  )
  expect_null(pred$meta$multi_var)
})

test_that("new_toxval_pred errors on an unknown realisation source", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(realisation = "posterior")
    ),
    regexp = "`meta\\$realisation` must match 'bootstrap' or 'draws'"
  )
})

test_that("new_toxval_pred errors when x_range is reversed", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_range = c(3, 0))
    ),
    regexp = "`meta\\$x_range` must be sorted"
  )
})

test_that("new_toxval_pred infers x_control when absent", {
  meta <- pred_meta()
  meta$x_control <- NULL
  pred <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = meta
  )
  expect_identical(pred$meta$x_control, 0)
})

test_that("new_toxval_pred errors when x_control is not finite", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_control = Inf)
    ),
    regexp = "`meta\\$x_control` must be finite"
  )
})

test_that("new_toxval_pred errors when x_vec does not start at x_control", {
  # the compute functions read the control at the first grid value, and
  # summarise_metric() places realisations at x_control
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_control = -1)
    ),
    regexp = "`x_vec` must start at `meta$x_control`, the control concentration (-1), not 0.",
    fixed = TRUE
  )
})

test_that("new_toxval_pred errors when x_range is missing a value", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_range = c(0, NA))
    ),
    regexp = "`meta\\$x_range` must not have any missing values"
  )
})

test_that("new_toxval_pred errors when x_range is not the range of x_vec", {
  # `resolution` and `x_range` are reported as the settings the grid was built
  # from, so they cannot be allowed to describe a different grid
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_range = c(100, 200))
    ),
    regexp = "`meta\\$x_range` must be the range of `x_vec` \\(0 to 3\\), not 100 to 200"
  )
})

test_that("new_toxval_pred errors when x_range is not finite", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(x_range = c(0, Inf))
    ),
    regexp = "`meta\\$x_range` must be the range of `x_vec`"
  )
})

test_that("new_toxval_pred errors when resolution is not the length of x_vec", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(resolution = 1000)
    ),
    regexp = "`meta\\$resolution` must be the number of values in `x_vec` \\(4\\), not 1000"
  )
})

test_that("new_toxval_pred accepts an integer x_range against a double x_vec", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(x_range = c(0L, 3L))
  )

  expect_identical(result$meta$x_range, c(0L, 3L))
})

test_that("new_toxval_pred errors when keys is not a data frame", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = list(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`keys` must be a data.frame"
  )
})

test_that("new_toxval_pred errors when keys has a column other than group or response", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(site = factor("A")),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "Names of `keys` must match 'group' or 'response'"
  )
})

test_that("new_toxval_pred errors when keys repeats a column", {
  keys <- data.frame(
    group = factor("A"),
    group = factor("B"),
    check.names = FALSE
  )

  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = keys,
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "Names of `keys` must be unique"
  )
})

test_that("new_toxval_pred errors when keys has no rows", {
  expect_error(
    new_toxval_pred(
      curves = list(),
      keys = pred_keys(group = factor(character())),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`keys` must have at least 1 row"
  )
})

test_that("new_toxval_pred errors when keys has no columns and more than one row", {
  # without a descriptor column there is nothing to tell two curves apart
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = data.frame(row.names = 1:2),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`keys` must have 1 row when it has no columns, not 2"
  )
})

test_that("new_toxval_pred errors when keys has a missing value", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", NA))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`keys` must not have any missing values"
  )
})

test_that("new_toxval_pred errors when two rows of keys are the same", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", "A"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "Rows of `keys` must be unique"
  )
})

test_that("new_toxval_pred accepts a repeated group when the responses differ", {
  # uniqueness is of the row, not of each column
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(
      group = factor(c("A", "A")),
      response = factor(c("growth", "survival"))
    ),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site", multi_var = c("growth", "survival"))
  )

  expect_equal(nrow(result$keys), 2)
})

test_that("new_toxval_pred accepts a group and a response with the same values", {
  # a site called "A" and a response called "A" are told apart by their column
  keys <- pred_keys(
    group = factor(c("A", "B")),
    response = factor(c("A", "B"))
  )
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = keys,
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site", multi_var = c("A", "B"))
  )

  expect_equal(result$keys, keys)
})

test_that("new_toxval_pred accepts rows that would collide if the columns were pasted", {
  # both rows paste to "ABC", so a check on pasted identifiers would reject
  # this; the columns are compared separately instead
  keys <- pred_keys(
    group = factor(c("A", "AB")),
    response = factor(c("BC", "C"))
  )
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = keys,
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site", multi_var = c("BC", "C"))
  )

  expect_equal(result$keys, keys)
})

test_that("new_toxval_pred errors when the group column is not a factor", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = c("A", "B")),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`keys\\$group` must be factor"
  )
})

test_that("new_toxval_pred errors when the response column is not a factor", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(response = c("growth", "survival")),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(multi_var = c("growth", "survival"))
    ),
    regexp = "`keys\\$response` must be factor"
  )
})

test_that("new_toxval_pred errors when the levels of keys do not follow its rows", {
  # `arrange()` and plotting order a factor by its levels, so levels in another
  # order, or a level with no curve, would disagree with the curves
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", "B"), levels = c("B", "A"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "Levels of `keys\\$group` must be its values in order of first appearance"
  )
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(
        response = factor(
          c("growth", "survival"),
          levels = c("growth", "survival", "mortality")
        )
      ),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(multi_var = c("growth", "survival"))
    ),
    regexp = "Levels of `keys\\$response` must be its values in order of first appearance"
  )
})

test_that("new_toxval_pred errors when a grouped fit has no group_var", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(group = factor("A")),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`meta\\$group_var` must be supplied when `keys` has a 'group' column"
  )
})

test_that("new_toxval_pred errors when multi_var is explicitly NULL", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(response = factor("growth")),
      x_vec = c(0, 1, 2, 3),
      meta = list(multi_var = NULL)
    ),
    regexp = "`meta\\$multi_var` must be supplied when `keys` has a 'response' column"
  )
})

test_that("new_toxval_pred errors when multi_var does not name every response", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(response = factor(c("growth", "survival"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(multi_var = "growth")
    ),
    regexp = "Levels of `keys\\$response` must have values matching 'growth'"
  )
})

test_that("new_toxval_pred accepts a family named by response", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(response = factor(c("growth", "survival"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(
      multi_var = c("growth", "survival"),
      family = c(growth = "gaussian", survival = "bernoulli")
    )
  )

  expect_identical(
    result$meta$family,
    c(growth = "gaussian", survival = "bernoulli")
  )
})

test_that("new_toxval_pred errors when a family named by response misses one", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(response = factor(c("growth", "survival"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(
        multi_var = c("growth", "survival"),
        family = c(growth = "gaussian", mortality = "bernoulli")
      )
    ),
    regexp = "Levels of `keys\\$response` must have values matching 'growth' or 'mortality'"
  )
})

test_that("new_toxval_pred errors when a univariate fit has several families", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(family = c(a = "gaussian", b = "beta"))
    ),
    regexp = "`meta\\$family` must be a single unnamed string when `keys` has no 'response' column"
  )
})

test_that("new_toxval_pred accepts an asymptote", {
  asymptote <- list(list(
    decreasing = c(0, 0),
    increasing = c(NA_real_, NA_real_)
  ))
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(),
    asymptote = asymptote
  )

  expect_identical(result$asymptote, asymptote)
})

test_that("new_toxval_pred errors when an asymptote is not named by direction", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      asymptote = list(list(lower = c(0, 0), upper = c(NA, NA)))
    ),
    "`asymptote\\[\\[1\\]\\]` must be a list named 'decreasing' and 'increasing'"
  )
})

test_that("new_toxval_pred errors when an asymptote has the wrong number of realisations", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      asymptote = list(list(decreasing = 0, increasing = NA_real_))
    ),
    "`asymptote\\[\\[1\\]\\]\\$decreasing` must be length 2"
  )
})

test_that("new_toxval_pred errors when an ungrouped fit names a group_var", {
  # `keys` and `group_var` record one fact, so an object cannot call itself
  # ungrouped and name a grouping variable
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`meta\\$group_var` must be NULL when `keys` has no 'group' column"
  )
})

test_that("new_toxval_pred errors when a univariate fit names a multi_var", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", "B"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site", multi_var = c("growth", "survival"))
    ),
    regexp = "`meta\\$multi_var` must be NULL when `keys` has no 'response' column"
  )
})

test_that("new_toxval_pred errors when an ungrouped fit has more than one curve", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`curves` must have 1 element to match the rows of `keys`, not 2"
  )
})

test_that("new_toxval_pred errors when a grouped fit is missing a curve", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(group = factor(c("A", "B"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`curves` must have 2 elements to match the rows of `keys`, not 1"
  )
})

test_that("new_toxval_pred errors when curves is named", {
  # a name would be a second record of which curve is which, able to disagree
  # with `keys`
  expect_error(
    new_toxval_pred(
      curves = list(A = pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`curves` must be unnamed"
  )
})

test_that("new_toxval_pred errors when a curve is not a matrix", {
  expect_error(
    new_toxval_pred(
      curves = list(c(1, 2, 3, 4)),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(n_realisation = 1)
    ),
    regexp = "`curves\\[\\[1\\]\\]` must be a matrix"
  )
})

test_that("new_toxval_pred errors when a curve has the wrong number of rows", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(nrow = 3)),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`curves\\[\\[1\\]\\]` must have 2 rows to match `meta\\$n_realisation`, not 3"
  )
})

test_that("new_toxval_pred errors when a single-realisation curve has extra rows", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(nrow = 2)),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(n_realisation = 1)
    ),
    regexp = "`curves\\[\\[1\\]\\]` must have 1 row to match `meta\\$n_realisation`, not 2"
  )
})

test_that("new_toxval_pred errors when curves have different numbers of rows", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve(nrow = 3)),
      keys = pred_keys(group = factor(c("A", "B"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site")
    ),
    regexp = "`curves\\[\\[2\\]\\]` must have 2 rows"
  )
})

test_that("new_toxval_pred errors when a curve does not match the grid", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(ncol = 3)),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta()
    ),
    regexp = "`curves\\[\\[1\\]\\]` must have 4 columns to match `x_vec`, not 3"
  )
})

test_that("new_toxval_pred errors when x_vec is not sorted", {
  # crossings are found between adjacent grid points, so an unordered grid
  # returns a wrong value rather than an error
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 2, 1, 3),
      meta = pred_meta()
    ),
    regexp = "`x_vec` must be sorted"
  )
})

test_that("new_toxval_pred errors when x_vec repeats a value", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 1, 3),
      meta = pred_meta()
    ),
    regexp = "`x_vec` must be unique"
  )
})

test_that("new_toxval_pred errors when x_vec is not finite", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, Inf),
      meta = pred_meta()
    ),
    regexp = "`x_vec` must be finite"
  )
})

test_that("new_toxval_pred errors when x_vec has a single value", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(ncol = 1)),
      keys = pred_keys(),
      x_vec = 0,
      meta = pred_meta()
    ),
    regexp = "`x_vec` must have at least 2 values"
  )
})

test_that("new_toxval_pred validates a fitted search axis", {
  x_vec <- c(0, 1, 2, 3)
  axis <- list(values = c(0, 1, 2, 3), inverse = identity)
  attr(x_vec, "fitted_axis") <- axis
  make_pred <- function(grid) {
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = grid,
      meta = pred_meta(x_axis = "fitted")
    )
  }

  expect_s3_class(make_pred(x_vec), "toxval_pred")
  axis$values[3] <- axis$values[2]
  attr(x_vec, "fitted_axis") <- axis
  expect_error(make_pred(x_vec), "finite, increasing and aligned")
  axis$values <- c(0, 1, 2, 3)
  axis$inverse <- function(x) x + 1
  attr(x_vec, "fitted_axis") <- axis
  expect_error(make_pred(x_vec), "reproduce `x_vec` within relative tolerance")
  attr(x_vec, "fitted_axis") <- NULL
  expect_error(make_pred(x_vec), "requires the `fitted_axis` attribute")

  attr(x_vec, "fitted_axis") <- list(
    values = c(0, 1, 2),
    inverse = identity
  )
  expect_error(make_pred(x_vec), "finite, increasing and aligned")

  attr(x_vec, "fitted_axis") <- list(
    values = c(0, 1, 2, 3),
    inverse = function(x) c(0, 1, 1.5, 3)
  )
  expect_error(make_pred(x_vec), "reproduce `x_vec` within relative tolerance")
})

test_that("new_toxval_pred errors when threshold is named", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", "B"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site"),
      threshold = list(A = c(1.5, 1.7), B = c(2.1, 2.4))
    ),
    regexp = "`threshold` must be unnamed"
  )
})

test_that("new_toxval_pred errors when threshold has more elements than curves", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      threshold = list(c(1.5, 1.7), c(2.1, 2.4))
    ),
    regexp = "`threshold` must have 1 element to match the rows of `keys`, not 2"
  )
})

test_that("new_toxval_pred errors when threshold has the wrong length", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      threshold = list(c(1.5, 1.7, 1.9))
    ),
    regexp = "`threshold\\[\\[1\\]\\]` must be length 2"
  )
})

test_that("new_toxval_pred errors when control has the wrong length", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      control = list(c(10.2, 10.6, 10.9))
    ),
    regexp = "`control\\[\\[1\\]\\]` must be length 2"
  )
})

test_that("new_toxval_pred errors when control is a bare vector", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      control = c(10.2, 10.6)
    ),
    regexp = "`control` must be a list"
  )
})

test_that("new_toxval_pred errors when control is named", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve(), pred_curve()),
      keys = pred_keys(group = factor(c("A", "B"))),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(group_var = "site"),
      control = list(A = c(10.2, 10.6), B = c(9.4, 9.9))
    ),
    regexp = "`control` must be unnamed"
  )
})

test_that("new_toxval_pred errors when control has more elements than curves", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(),
      control = list(c(10.2, 10.6), c(9.4, 9.9))
    ),
    regexp = "`control` must have 1 element to match the rows of `keys`, not 2"
  )
})

test_that("new_toxval_pred errors on a fractional seed", {
  expect_error(
    new_toxval_pred(
      curves = list(pred_curve()),
      keys = pred_keys(),
      x_vec = c(0, 1, 2, 3),
      meta = pred_meta(realisation = "bootstrap", seed = 1.5)
    ),
    regexp = "`meta\\$seed` must be a whole number"
  )
})


# print.toxval_pred ---------------------------------------------------------

test_that("print.toxval_pred describes an ungrouped fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta()
  )

  expect_identical(
    capture.output(print(result)),
    c(
      "<toxval_pred> brmsfit",
      "  realisations: 2 (draws)",
      "  grid:         x, 4 values from 0 to 3",
      "  curves:       1 (ungrouped)",
      "  threshold:    none",
      "  control:      none"
    )
  )
})

test_that("print.toxval_pred names the groups of a grouped fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(group = factor(c("A", "B"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site"),
    threshold = list(c(1.5, 1.7), c(2.1, 2.4)),
    control = list(c(10.2, 10.6), c(9.4, 9.9))
  )

  expect_identical(
    capture.output(print(result)),
    c(
      "<toxval_pred> brmsfit",
      "  realisations: 2 (draws)",
      "  grid:         x, 4 values from 0 to 3",
      "  curves:       2 by site: A, B",
      "  threshold:    present",
      "  control:      present"
    )
  )
})

test_that("print.toxval_pred names the responses of a multivariate fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve()),
    keys = pred_keys(response = factor(c("growth", "survival"))),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(multi_var = c("growth", "survival"))
  )

  expect_identical(
    capture.output(print(result))[4],
    "  curves:       2 by response: growth, survival"
  )
})

test_that("print.toxval_pred names the groups and responses of a grouped multivariate fit", {
  result <- new_toxval_pred(
    curves = list(pred_curve(), pred_curve(), pred_curve(), pred_curve()),
    keys = pred_keys(
      group = factor(c("A", "A", "B", "B")),
      response = factor(c("growth", "survival", "growth", "survival"))
    ),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(group_var = "site", multi_var = c("growth", "survival"))
  )

  expect_identical(
    capture.output(print(result))[4],
    "  curves:       4 by site: A, B; response: growth, survival"
  )
})

test_that("print.toxval_pred names the bootstrap source", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta(
      source_class = "drc",
      realisation = "bootstrap",
      seed = 42,
      family = NULL
    )
  )

  expect_identical(
    capture.output(print(result))[1:2],
    c("<toxval_pred> drc", "  realisations: 2 (bootstrap)")
  )
})

test_that("print.toxval_pred returns its input invisibly", {
  result <- new_toxval_pred(
    curves = list(pred_curve()),
    keys = pred_keys(),
    x_vec = c(0, 1, 2, 3),
    meta = pred_meta()
  )

  expect_output(expect_invisible(print(result)))
})

test_that("grid dimensions and list names are checked before inference", {
  make_pred <- function(x) new_toxval_pred(list(pred_curve()), x_vec = x)
  expect_error(make_pred(matrix(0:3, 2)), "numeric vector")
  expect_error(make_pred(list(matrix(0:3, 2))), "numeric vector")
  expect_error(make_pred(list(site = 0:3)), "must be unnamed")
  expect_error(make_pred(data.frame(x = 0:3)), "must be unnamed")
  grid <- c(control = 0, low = 1, medium = 2, high = 3)
  expect_equal(make_pred(list(grid))$meta$x_control, 0)
})

test_that("each response has an unambiguous family", {
  expect_error(
    new_toxval_pred(
      list(pred_curve(), pred_curve()),
      keys = pred_keys(response = factor(c("growth", "survival"))),
      x_vec = 0:3,
      meta = list(
        family = c(growth = "gaussian", growth = "beta", survival = "binomial")
      )
    ),
    "[Nn]ames of `meta\\$family`"
  )
})
