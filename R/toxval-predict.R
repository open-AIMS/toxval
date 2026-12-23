#' Generate realisations of a fitted curve over a predictor grid
#'
#' Evaluates a fitted concentration-response model over a grid of predictor
#' values, once per realisation of the fit. The result can be passed to [ecx()]
#' and [nsec()] in place of the fitted model.
#'
#' @details
#' Realisations are posterior draws for a Bayesian fit and parametric bootstrap
#' replicates for a frequentist one. A bootstrap replicate is drawn from a
#' multivariate normal with the coefficients as its mean and their covariance.
#'
#' A spanning group-level term gives one curve per observed level even without
#' `group_var`. Otherwise, supply `group_var` to get one curve per group. The
#' curves follow the order of factor levels, and otherwise their sorted order.
#' Each method states what `group_var` must name.
#' A `bayesnecgroupfit` has separately fitted posteriors at its factor levels.
#' A `bayesnecjointfit` has one posterior and level-specific curves. A
#' `bayesnechurdlefit` combines growth conditional on survival with survival
#' probability to give the expected response per unit exposed. Its `which`
#' argument also selects `"growth"` or `"survival"`. A two-part `bayesnecfit`
#' made by `bnec_joint()` on a hurdle pair uses `dpar = "mu"` for the positive
#' response or `dpar = "hu"` (`"zi"` for a zero-inflated family) for survival.
#' When grouped levels have different grids, `pool = "mean_curve"` on a fit
#' predicts each level again on their common grid. A stored [toxval_pred]
#' interpolates the curves to that grid, so estimates can differ slightly.
#'
#' The grid starts at the control concentration, where the control response is
#' predicted, and every reference, ECx and NSEC is measured from that response.
#' `x_control = "own"`, the default, starts each group or observed level at
#' its lowest fitted concentration. A `bayesnec` fit uses a control recorded at
#' fitting when present. `"shared"` uses the lowest of these controls, and a
#' number sets one concentration for all curves. A shared control without an
#' observation in a group warns and names that group. A numeric control can
#' name 0 for a predictor measured as the reduction from an ambient level.
#' For a `bayesnec` fit with an inline predictor transformation in `crf()`,
#' the grid is evenly spaced on the fitted scale and has exact recorded-scale
#' endpoints. If a transformed endpoint is not finite, the recorded grid is
#' used. Other fits also use the recorded grid.
#' `extrapolate` appends nodes above the original grid without changing its
#' spacing or its fitted values inside the original range. The upper limit is
#' given on the recorded predictor scale. A lower limit below the control is
#' accepted but cannot extend the search below the control.
#'
#' @inheritParams toxval_params
#' @param object A model fitted with brms, drc, glm or bayesnec, or a list of
#'   `drc` fits of different equations to the same data.
#' @param ... Additional arguments passed to methods, such as `n_boot` and
#'   `seed` for a `drc` or `glm` fit or a set of `drc` fits, or `asymptote`
#'   for a `brmsfit`. `which` selects a component of a `bayesnechurdlefit`;
#'   `dpar` selects a block of a two-part `bayesnecfit`.
#'
#' @return A [toxval_pred] object. Its `threshold` contains the `nec` or
#'   `e` parameter per realisation for a threshold fit or a model set, aligned
#'   with `curves`. A model set uses `NA` for realisations drawn from equations
#'   without a threshold. A `drc` NEC equation with an unidentifiable threshold
#'   uses `NaN`, which [nec()] refuses. `threshold` is `NULL` for multivariate
#'   fits and when the fitted curve has no threshold parameter that is constant
#'   across concentrations. Grouped and joint fits and hurdle components
#'   use `NA` for curves without a threshold. A two-part fit uses the smaller
#'   threshold on the fitted scale when both blocks have one, `NA` when
#'   only one does and `NULL` when neither does. The product prediction of
#'   a hurdle pair has no threshold vector. See [nec()] for the component
#'   estimates.
#' @order 1
#'
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#' toxval_predict(fit, seed = 42)
#' if (requireNamespace("bayesnec", quietly = TRUE)) {
#'   toxval_predict(bayesnec::manec_example)
#' }
#' }
#'
#' @export
toxval_predict <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk_x_var(x_var)
  chk::chk_null_or(group_var, vld = chk::vld_string)
  chk::chk_whole_number(resolution)
  chk::chk_gt(resolution, 1)
  chk_x_range(x_range)
  chk_x_control(x_control)
  chk_extrapolate(extrapolate)
  # Grouping by the predictor would set the grid column to one level per curve,
  # giving a constant curve for each (#15). Checked here rather than in each
  # method, since both methods would otherwise return without error.
  if (!is.null(group_var) && identical(group_var, x_var)) {
    chk::abort_chk(
      "`group_var` and `x_var` must name different columns, not both ",
      chk::cc(x_var),
      "."
    )
  }

  UseMethod("toxval_predict")
}

#' @describeIn toxval_predict Method for any class without one, which errors.
#' @order 2
#'
#' @export
toxval_predict.default <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk::abort_chk(
    "`object` must be a fitted model with a `toxval_predict()` method; ",
    "its class is ",
    chk::cc(class(object)[1]),
    "."
  )
}

#' @describeIn toxval_predict Method for a [brms::brmsfit]. Realisations are
#'   posterior draws. A group-level term whose levels span concentrations gives
#'   one curve per observed level, including its deviation. A level observed
#'   at one concentration has no curve and is excluded with a message. Terms
#'   nested within concentration are set to zero. `x_var` is required.
#'   `group_var` may name a spanning grouping or a population-level effect;
#'   a nested grouping is refused.
#'
#'   A multivariate fit gives one curve per response, named as `brms` names
#'   them, for example `spsurvival` for a column `sp_survival`.
#'
#'   A binomial response, such as `y | trials(n) ~ x`, is predicted at one
#'   trial, so `control` and `reference` are proportions. The NSEC and ECx do
#'   not depend on the number of trials.
#'
#'   `type = "relative"` needs `asymptote`, and is not supported for a
#'   multivariate fit. A named asymptote is accepted for `bernoulli`, `beta`,
#'   `beta_binomial`, `binomial`, `exgaussian`, `exponential`, `frechet`,
#'   `gamma`, `gaussian`, `geometric`, `inverse.gaussian`, `negbinomial`,
#'   `negbinomial2`, `poisson`, `skew_normal`, `student`, `von_mises`, `weibull`,
#'   `hurdle_gamma`, zero-inflated Poisson, negative binomial, beta, binomial
#'   and beta-binomial, and zero-one-inflated beta. For the zero-inflated
#'   families, the limit is `(1 - zi) * mu`; for `hurdle_gamma` it is
#'   `(1 - hu) * mu`; for zero-one-inflated beta it is
#'   `zoi * coi + (1 - zoi) * mu`. These rules require constant auxiliary
#'   parameters per draw. Other families and fits with a data-dependent
#'   auxiliary parameter, rate denominator, truncation or autocorrelation
#'   need a numeric asymptote on the expected-response scale.
#' @order 3
#'
#' @param asymptote The lower and upper asymptotes of a `brmsfit`, for
#'   `type = "relative"`, as a vector named `decreasing`, `increasing` or
#'   both. Each is the name of a non-linear parameter, such as
#'   `c(decreasing = "bot", increasing = "top")`, or a number on the response
#'   scale. A number is taken as the limit of the expected response and is not
#'   transformed.
#'
#' @export
toxval_predict.brmsfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  asymptote = NULL
) {
  chk_dots_unused(..., source = "`brmsfit`")
  chk_x_var_supplied(x_var, "`brmsfit`")
  data <- object$data
  chk_var_in_data(x_var, data, "x_var")
  if (!is.null(group_var)) {
    chk_var_in_data(group_var, data, "group_var")
  }
  responses <- brms_responses(object)
  chk_brms_asymptote(asymptote, object, responses)
  group_term <- !is.null(group_var) &&
    any(vapply(
      fitted_group_terms(object),
      function(term) group_var %in% all.vars(term),
      logical(1)
    ))
  population_term <- !is.null(group_var) &&
    group_var %in% brms_population_vars(object)
  if (!is.null(group_var) && !group_term && !population_term) {
    chk::abort_chk(
      "`group_var` is not in a population-level or group-level term of the fitted formula."
    )
  }
  spec <- observed_level_spec(object, data, x_var)
  if (
    !is.null(spec) && !is.null(group_var) && !group_var %in% spec$group_vars
  ) {
    spec <- observed_level_spec(object, data, x_var, group_var)
  }
  if (!is.null(spec) && !is.null(responses$names)) {
    chk::abort_chk(
      "A multivariate `brmsfit` with a group-level term spanning concentrations cannot yet predict its observed levels; fit the responses separately."
    )
  }
  if (
    is.null(spec) &&
      !is.null(group_var) &&
      group_term &&
      !population_term
  ) {
    chk::abort_chk(
      "`group_var` is nested within concentration: each level was observed at only one concentration and has no curve of its own."
    )
  }
  if (!is.null(spec)) {
    note_excluded_levels(spec)
  }
  base_grid <- if (is.null(spec)) {
    group_prediction_grids(
      data,
      x_var,
      group_var,
      x_range,
      resolution,
      x_control
    )
  } else {
    observed_level_grids(spec, data[[x_var]], x_range, resolution, x_control)
  }
  x_vec <- if (is.list(base_grid)) {
    lapply(base_grid, extend_prediction_grid, extrapolate)
  } else {
    extend_prediction_grid(base_grid, extrapolate)
  }
  curve_set <- brms_curves(object, x_vec, x_var, group_var, responses, spec)
  chk_defined_grid(curve_set$curves, x_vec)
  if (is.null(spec)) {
    nested <- group_term && !population_term
    chk_population_level(
      curve_set$curves,
      max(1L, length(responses$names)),
      nested
    )
  }

  new_toxval_pred(
    curves = curve_set$curves,
    keys = curve_set$keys,
    x_vec = unmark_prediction_grid(x_vec),
    threshold = brms_threshold(
      object,
      x_vec,
      x_var,
      group_var,
      responses,
      spec
    ),
    asymptote = brms_asymptote(
      object,
      asymptote,
      x_vec,
      x_var,
      group_var,
      responses$trials_var,
      nrow(curve_set$curves[[1]]),
      spec
    ),
    meta = c(
      build_meta(
        object = object,
        x_vec = x_vec,
        x_var = x_var,
        curves = curve_set$curves,
        group_var = if (is.null(spec)) {
          group_var
        } else if (is.null(group_var)) {
          paste(spec$group_vars, collapse = ":")
        } else {
          group_var
        },
        multi_var = responses$names,
        realisation = "draws",
        family = responses$family,
        group_counts = if (is.null(spec)) {
          fitted_group_counts(
            if (is.null(group_var)) NULL else object$data[[group_var]],
            curve_set$keys
          )
        } else {
          stats::setNames(as.numeric(spec$counts), spec$labels)
        },
        observed_levels = !is.null(spec),
        population_group = if (
          !is.null(spec) && !is.null(spec$population_var)
        ) {
          as.character(spec$combinations[[spec$population_var]])
        } else {
          NULL
        },
        population_owner = if (
          !is.null(spec) && !is.null(spec$population_var)
        ) {
          population_level_owners(spec, nrow(curve_set$curves[[1]]))
        } else {
          NULL
        }
      ),
      list(trials_var = responses$trials_var)
    )
  )
}

#' @describeIn toxval_predict Method for a fit from [drc::drm()].
#'   Realisations are parametric bootstrap replicates, so results vary between
#'   calls unless `seed` is supplied. A parameter the mean function requires
#'   to be positive, such as `e` in `LL.4()`, and the slope `b` and threshold
#'   `e` of the NEC equations (`NEC.2()`, `NEC.3()`, `NEC.4()`), are drawn on
#'   the log scale where their estimate is positive. `x_var` is read from the
#'   fit if not supplied. `group_var` must name the column passed as `curveid`.
#'   The asymptotes used by `type = "relative"` are the lower and upper limits
#'   of the fitted function. `W1.*`, `W2.*`, `EXD.*`, `AR.*` and `W2x.*`
#'   functions without `lowerAs()` or `upperAs()` use their `c` and `d`
#'   parameters.
#' @order 4
#'
#' @param n_boot A whole number giving the number of parametric bootstrap
#'   replicates to draw.
#' @param seed A whole number used to seed the bootstrap draw, or `NULL` to use
#'   the current random number state.
#'
#' @export
toxval_predict.drc <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  n_boot = 1000,
  seed = NULL
) {
  chk_dots_unused(..., source = "`drc` fit")
  chk::chk_whole_number(n_boot)
  chk::chk_gt(n_boot, 0)
  chk::chk_null_or(seed, vld = chk::vld_whole_number)

  dose_var <- object$dataList$names$dName
  if (is.null(x_var)) {
    x_var <- dose_var
  } else if (x_var != dose_var) {
    chk::abort_chk(
      "`x_var` must be ",
      chk::cc(dose_var),
      ", the dose variable of `object`, not ",
      chk::cc(x_var),
      "."
    )
  }
  data <- object$data
  if (!is.null(group_var)) {
    chk_var_in_data(group_var, data, "group_var")
  }

  grid_data <- if (is.null(group_var)) {
    data
  } else {
    data.frame(.x = data[[x_var]], .group = object$dataList$curveid)
  }
  base_grid <- if (is.null(group_var)) {
    group_prediction_grids(
      grid_data,
      x_var,
      NULL,
      x_range,
      resolution,
      x_control
    )
  } else {
    group_prediction_grids(
      grid_data,
      ".x",
      ".group",
      x_range,
      resolution,
      x_control
    )
  }
  x_vec <- if (is.list(base_grid)) {
    lapply(base_grid, extend_prediction_grid, extrapolate)
  } else {
    extend_prediction_grid(base_grid, extrapolate)
  }
  curve_set <- drc_curves(object, x_vec, group_var, n_boot, seed)
  chk_defined_grid(curve_set$curves, x_vec)

  new_toxval_pred(
    curves = curve_set$curves,
    keys = curve_set$keys,
    x_vec = unmark_prediction_grid(x_vec),
    threshold = curve_set$threshold,
    asymptote = curve_set$asymptote,
    meta = build_meta(
      object = object,
      x_vec = x_vec,
      x_var = x_var,
      curves = curve_set$curves,
      group_var = group_var,
      realisation = "bootstrap",
      # `type` names the response distribution of a `drc` fit, and
      # `"binomial"` marks a response on the proportion scale
      family = object$type,
      seed = seed,
      group_counts = fitted_group_counts(
        object$dataList$curveid,
        curve_set$keys
      )
    )
  )
}

#' @describeIn toxval_predict Method for a [stats::glm()] fit. `x_var` is
#'   required. `group_var` must name a fitted predictor; offsets and other
#'   covariates are not supported. `MASS::glm.nb()` fits are accepted with
#'   theta fixed at its fitted value. Other `glm` subclasses, including
#'   `mgcv::gam`, are not supported.
#'
#'   Coefficients are drawn from a multivariate normal distribution using
#'   `coef()` and `vcov()`. For families with estimated dispersion this
#'   uses a normal approximation, even though `summary.glm()` uses a *t*
#'   distribution. A transformed response stays on its fitted scale;
#'   `control`, `reference` and `ecnsec` use that scale.
#' @order 5
#'
#' @export
toxval_predict.glm <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  n_boot = 1000,
  seed = NULL
) {
  chk_dots_unused(..., source = "`glm` fit")
  chk::chk_whole_number(n_boot)
  chk::chk_gt(n_boot, 0)
  chk::chk_null_or(seed, vld = chk::vld_whole_number)
  chk_glm_supported(object)
  chk_x_var_supplied(x_var, "`glm` fit")

  recovered <- glm_recover_data(object, x_var, group_var)
  data <- recovered$data
  chk_glm_var_in_source(x_var, recovered$columns, "x_var")
  if (!is.null(group_var)) {
    chk_glm_var_in_source(group_var, recovered$columns, "group_var")
  }
  chk_glm_terms(object, x_var, group_var, recovered$constants)
  chk_glm_data_match(object, data)

  base_grid <- group_prediction_grids(
    data,
    x_var,
    group_var,
    x_range,
    resolution,
    x_control
  )
  x_vec <- if (is.list(base_grid)) {
    lapply(base_grid, extend_prediction_grid, extrapolate)
  } else {
    extend_prediction_grid(base_grid, extrapolate)
  }
  curve_set <- glm_curves(object, data, x_vec, x_var, group_var, n_boot, seed)
  chk_defined_grid(curve_set$curves, x_vec)

  new_toxval_pred(
    curves = curve_set$curves,
    keys = curve_set$keys,
    x_vec = unmark_prediction_grid(x_vec),
    meta = build_meta(
      object = object,
      x_vec = x_vec,
      x_var = x_var,
      curves = curve_set$curves,
      group_var = group_var,
      realisation = "bootstrap",
      family = object$family$family,
      seed = seed,
      group_counts = fitted_group_counts(
        if (is.null(group_var)) NULL else data[[group_var]],
        curve_set$keys
      )
    )
  )
}

#' Check that a glm subclass has an implemented mean prediction
#' @param object A fitted glm or subclass.
#' @return `object`, invisibly, or an error for an unsupported subclass.
#' @noRd
chk_glm_supported <- function(object) {
  if (
    !identical(class(object), c("glm", "lm")) &&
      !identical(class(object), c("negbin", "glm", "lm"))
  ) {
    chk::abort_chk(
      "The `glm` subclass ",
      chk::cc(class(object)[1]),
      " is not supported; use a plain `glm` or `MASS::glm.nb` fit."
    )
  }
  invisible(object)
}

#' Recover only the observations used by a fitted glm
#' @param object A fitted glm.
#' @param x_var,group_var The predictor and optional group names.
#' @return A list of fitted data, source columns and scalar formula constants.
#' @noRd
glm_recover_data <- function(object, x_var, group_var) {
  fitted <- stats::model.frame(object)
  source <- object$data
  if (is.null(source) && !is.null(object$call$data)) {
    source <- tryCatch(
      eval(object$call$data, envir = environment(stats::formula(object))),
      error = function(e) NULL
    )
  }
  # A glm.nb fit may omit object$data; its stored model frame is the fallback
  # when the data argument can no longer be evaluated.
  data <- tryCatch(
    stats::get_all_vars(stats::formula(object), data = source),
    error = function(e) {
      if (is.null(object$data)) {
        return(fitted)
      }
      chk::abort_chk(
        "The data no longer match the fit; refit the glm with `data =`."
      )
    }
  )
  if (!all(rownames(fitted) %in% rownames(data))) {
    chk::abort_chk(
      "The data no longer match the fit; refit the glm with `data =`."
    )
  }
  columns <- if (is.data.frame(source)) names(source) else names(data)
  # get_all_vars() includes rows omitted by subset or NA handling; the stored
  # model frame identifies the observations that were fitted.
  data <- data[rownames(fitted), , drop = FALSE]
  source_names <- if (is.data.frame(source)) names(source) else character()
  candidates <- setdiff(
    all.vars(stats::delete.response(stats::terms(object))),
    c(x_var, group_var)
  )
  constants <- candidates[vapply(
    candidates,
    function(var) {
      if (var %in% source_names) {
        return(FALSE)
      }
      value <- tryCatch(
        get(var, envir = environment(stats::formula(object)), inherits = TRUE),
        error = function(e) NULL
      )
      length(value) == 1L && is.atomic(value) && !is.na(value)
    },
    logical(1)
  )]
  # Formula constants must be read from the fitting environment during grid
  # prediction, not from their recycled columns in get_all_vars().
  data[intersect(constants, names(data))] <- NULL
  if (!is.data.frame(source)) {
    columns <- setdiff(columns, constants)
  }
  list(data = data, columns = columns, constants = constants)
}

#' Check that a supplied variable names a source data column
#' @param var,columns The supplied name and source column names.
#' @param arg The argument name for the error message.
#' @return `var`, invisibly, or an error if absent.
#' @noRd
chk_glm_var_in_source <- function(var, columns, arg) {
  if (!var %in% columns) {
    chk::abort_chk(
      "`",
      arg,
      "` must name a column of the data in `object`, not ",
      chk::cc(var),
      "."
    )
  }
  invisible(var)
}

#' Check that the fitted glm has exactly the predictors supplied to the grid
#' @param object A fitted glm.
#' @param x_var,group_var The predictor and optional group names.
#' @param constants Scalar formula variables from the fitting environment.
#' @return `object`, invisibly, or an error for unsupported terms.
#' @noRd
chk_glm_terms <- function(object, x_var, group_var, constants) {
  if (!is.null(stats::model.offset(stats::model.frame(object)))) {
    chk::abort_chk(
      "`object` must not include an offset; the grid cannot supply it."
    )
  }
  predictors <- setdiff(
    all.vars(stats::delete.response(stats::terms(object))),
    constants
  )
  if (!x_var %in% predictors) {
    chk::abort_chk("`x_var` names a data column that does not enter the model.")
  }
  if (!is.null(group_var) && !group_var %in% predictors) {
    chk::abort_chk(
      "`group_var` names a data column that does not enter the model."
    )
  }
  extra <- setdiff(predictors, c(x_var, group_var))
  if (length(extra)) {
    chk::abort_chk(
      "`object` must not include predictors other than `x_var` and `group_var`: ",
      chk::cc(extra, conj = " or "),
      "."
    )
  }
  invisible(object)
}

#' Check that recovered glm predictors reproduce the fitted design matrix
#' @param object A fitted glm.
#' @param data The recovered data restricted to fitted rows.
#' @return `data`, invisibly, or an error if it no longer matches the fit.
#' @noRd
chk_glm_data_match <- function(object, data) {
  tt <- stats::delete.response(stats::terms(object))
  design <- tryCatch(
    {
      mf <- stats::model.frame(
        tt,
        data,
        xlev = object$xlevels,
        na.action = stats::na.pass
      )
      stats::model.matrix(tt, mf, contrasts.arg = object$contrasts)
    },
    error = function(e) NULL
  )
  fitted_design <- stats::model.matrix(object)
  if (
    is.null(design) ||
      !identical(colnames(design), colnames(fitted_design)) ||
      !isTRUE(all.equal(
        unname(design),
        unname(fitted_design),
        check.attributes = FALSE
      ))
  ) {
    chk::abort_chk(
      "The data no longer match the fit; refit the glm with `data =`."
    )
  }
  invisible(data)
}

#' Draw glm response curves with one joint coefficient draw per replicate
#' @param object A fitted glm.
#' @param data The recovered data restricted to fitted rows.
#' @param x_vec The predictor grid.
#' @param x_var,group_var The predictor and optional group names.
#' @param n_boot,seed The number and optional seed of bootstrap draws.
#' @return A list of curve matrices and their group keys.
#' @noRd
glm_curves <- function(object, data, x_vec, x_var, group_var, n_boot, seed) {
  parms <- boot_parms(object, n_boot, seed)
  groups <- if (is.null(group_var)) NULL else group_levels(data[[group_var]])
  tt <- stats::delete.response(stats::terms(object))
  curves <- lapply(seq_len(max(1L, length(groups))), function(i) {
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    newdata <- stats::setNames(data.frame(grid), x_var)
    if (!is.null(group_var)) {
      newdata[[group_var]] <- groups[i]
    }
    mf <- stats::model.frame(tt, newdata, xlev = object$xlevels)
    design <- stats::model.matrix(tt, mf, contrasts.arg = object$contrasts)
    object$family$linkinv(parms %*% t(design))
  })
  if (
    length(curves) > 1L &&
      all(vapply(curves[-1], identical, logical(1), curves[[1]]))
  ) {
    chk::abort_chk("`group_var` must change the fitted glm curve.")
  }
  list(curves = curves, keys = group_keys(groups))
}

#' @describeIn toxval_predict Method for a single fit from
#'   `bayesnec::bnec()`, of class `bayesnecfit`, which requires `bayesnec` to
#'   be installed. Realisations are posterior draws, including the deviations
#'   of observed levels that span concentrations. `x_var` is read from the
#'   `crf()` term if not supplied. `group_var` may name a spanning grouping.
#'   A predictor transformed inside `crf()`, such
#'   as `crf(log(x), ...)`, is reported in units of `x`, so `xform = exp` must
#'   not be supplied. A binomial or beta-binomial response is predicted at one
#'   trial, so its curve is a proportion. The asymptotes used by
#'   `type = "relative"` are the limits of the expected response: the `bot`
#'   parameter on the response scale, or 0 for an equation without one under
#'   a family bounded below, and 1 for a proportion. For zero-inflated counts,
#'   the lower limit is multiplied by `1 - zi` per draw. An asymptote is `NA`
#'   where the family has no such bound.
#'   An `ogl()` term applies its population intercept to the lower asymptote.
#'   A control recorded at fitting is read in units of `x`, including for
#'   `crf(log(x))`. For a two-part family, the default curve is the combined
#'   expected response; `dpar` selects its positive or survival component.
#' @param dpar For a two-part `bayesnecfit`, `NULL` for the combined curve
#'   or `"mu"` for the positive response. Select survival with `"hu"` for a
#'   hurdle family and `"zi"` for a zero-inflated family.
#' @order 6
#'
#' @export
toxval_predict.bayesnecfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  dpar = NULL
) {
  chk_dots_unused(..., source = "`bayesnecfit`")
  check_bayesnec_installed(object)
  family <- object$fit$family$family
  two_part <- family %in% bnec_two_part_families()
  chk_bayesnec_supported(object, two_part)
  if (!two_part && !is.null(dpar)) {
    chk::abort_chk("`dpar` applies only to a two-part bayesnec fit.")
  }
  if (two_part && !is.null(dpar)) {
    chk::chk_string(dpar)
    zero <- bnec_zero_dpar(family)
    if (!dpar %in% c("mu", zero)) {
      chk::abort_chk(
        "`dpar` must be 'mu' or '",
        zero,
        "' for the ",
        family,
        " family."
      )
    }
  }
  data <- object$fit$data
  x_var <- bnec_x_var(object$bayesnecformula, data, x_var)
  if (!is.null(group_var)) {
    chk_var_in_data(group_var, data, "group_var")
    if (
      !group_var %in% brms_population_vars(object$fit) &&
        !any(vapply(
          fitted_group_terms(object$fit),
          function(term) {
            group_var %in% all.vars(term)
          },
          logical(1)
        ))
    ) {
      chk::abort_chk(
        "`group_var` is not in a population-level or group-level term of the fitted formula."
      )
    }
  }
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(object$fit, data, x_var)
    if (
      !is.null(spec) && !is.null(group_var) && !group_var %in% spec$group_vars
    ) {
      spec <- observed_level_spec(object$fit, data, x_var, group_var)
    }
    if (!is.null(spec)) {
      return(predict_bnec_observed(
        object,
        spec,
        x_var,
        group_var,
        resolution,
        x_range,
        x_control,
        extrapolate,
        dpar = dpar
      ))
    }
  }
  chk_no_group_var(group_var, object)
  if (identical(x_control, "own")) {
    x_control <- NULL
  }
  if (identical(x_control, "shared")) {
    x_control <- bnec_shared_x_control(object, data[[x_var]])
  }
  control <- resolve_bnec_x_control(object, x_control)
  recorded <- predict_grid(
    x_range,
    data[[x_var]],
    resolution,
    control$value,
    control_from_fit = control$recorded
  )
  upper <- extrapolation_upper(extrapolate, recorded, report_lower = FALSE)
  extending <- !is.null(upper) && upper > utils::tail(recorded, 1)
  newdata <- bnec_grid(object, recorded)
  fitted_grid <- bnec_fitted_grid(
    object,
    recorded,
    x_var,
    upper = if (extending) upper else NULL,
    limits = if (identical(extrapolate, FALSE)) NULL else extrapolate
  )
  if (!identical(extrapolate, FALSE)) {
    report_ignored_lower(extrapolate, recorded)
  }
  x_vec <- if (!is.null(fitted_grid)) {
    fitted_grid$recorded
  } else if (extending) {
    extend_prediction_grid(recorded, upper)
  } else {
    newdata[[x_var]]
  }
  if (extending) {
    attr(x_vec, "original_range") <- range(recorded)
    newdata <- bnec_grid(object, x_vec)
  }
  if (is.null(fitted_grid)) {
    x_vec <- effect_grid_values(x_vec)
  }
  if (nrow(newdata) != length(x_vec)) {
    newdata <- bnec_grid(object, x_vec)
  }
  newdata[[x_var]] <- as.numeric(x_vec)
  if (!is.null(object$observed_group)) {
    for (var in names(object$observed_group)) {
      newdata[[var]] <- rep(object$observed_group[[var]], nrow(newdata))
    }
  }
  if (!is.null(fitted_grid)) {
    attr(x_vec, "fitted_axis") <- fitted_grid$axis
  }
  re_formula <- if (is.null(object$re_formula)) NA else object$re_formula
  curve <- if (two_part) {
    bnec_two_part_curve(object, newdata, dpar, re_formula)
  } else {
    # The stored brms fit supplies the original single-equation draws.
    posterior_epred(object$fit, newdata = newdata, re_formula = re_formula)
  }
  chk_bnec_recorded_control(
    curve,
    if (control$recorded) control$value else NULL
  )
  chk_defined_grid(list(curve), x_vec)

  asymptote <- if (two_part && is.null(dpar)) {
    NULL
  } else if (two_part) {
    list(bnec_two_part_asymptote(object, dpar, newdata, re_formula))
  } else {
    list(bnec_asymptote(object$fit, newdata, re_formula))
  }
  meta <- build_meta(
    object = object,
    x_vec = x_vec,
    x_var = x_var,
    curves = list(curve),
    realisation = "draws",
    family = if (two_part && !is.null(dpar) && dpar %in% c("hu", "zi")) {
      "bernoulli"
    } else {
      family
    }
  )
  if (two_part) {
    meta$component <- dpar
    meta$relative_unavailable <- is.null(dpar)
  }
  new_toxval_pred(
    curves = list(curve),
    keys = group_keys(),
    x_vec = unmark_prediction_grid(x_vec),
    threshold = bnec_threshold(object, newdata, x_vec, re_formula, dpar),
    asymptote = asymptote,
    meta = meta
  )
}

#' @describeIn toxval_predict Method for a model average from
#'   `bayesnec::bnec()`, of class `bayesmanecfit`, which requires `bayesnec` to
#'   be installed. Each model is predicted as for a `bayesnecfit`. Realisations
#'   are the draws `bayesnec` keeps from each model in proportion to its
#'   weight, the same draws its own estimates use, and each takes its
#'   asymptotes from its own model. The random number state of the session is
#'   left unchanged. Every equation must record the same control for the
#'   default grid; an explicit `x_control` gives the set one control instead.
#' @order 7
#'
#' @export
toxval_predict.bayesmanecfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk_dots_unused(..., source = "`bayesmanecfit`")
  check_bayesnec_installed(object)
  mod_fits <- object$mod_fits
  for (component in mod_fits) {
    chk_bayesnec_supported(component)
  }
  chk_one_family(mod_fits)
  model_set <- names(mod_fits)
  weights <- stats::setNames(object$mod_stats[model_set, "wi"], model_set)
  # every model is fitted to the same data with the same crf() term
  data <- mod_fits[[1]]$fit$data
  x_var <- bnec_x_var(mod_fits[[1]]$bayesnecformula, data, x_var)
  if (!is.null(group_var)) {
    chk_var_in_data(group_var, data, "group_var")
    if (
      !group_var %in% brms_population_vars(mod_fits[[1]]$fit) &&
        !any(vapply(
          fitted_group_terms(mod_fits[[1]]$fit),
          function(term) {
            group_var %in% all.vars(term)
          },
          logical(1)
        ))
    ) {
      chk::abort_chk(
        "`group_var` is not in a population-level or group-level term of the fitted formula."
      )
    }
  }
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(mod_fits[[1]]$fit, data, x_var)
    if (
      !is.null(spec) && !is.null(group_var) && !group_var %in% spec$group_vars
    ) {
      spec <- observed_level_spec(mod_fits[[1]]$fit, data, x_var, group_var)
    }
    if (!is.null(spec)) {
      return(predict_bnec_observed(
        object,
        spec,
        x_var,
        group_var,
        resolution,
        x_range,
        x_control,
        extrapolate
      ))
    }
  }
  chk_no_group_var(group_var, object)
  if (identical(x_control, "own")) {
    x_control <- NULL
  }
  if (identical(x_control, "shared")) {
    x_control <- bnec_shared_x_control(object, data[[x_var]])
  }
  control <- resolve_bnec_x_control(object, x_control)
  recorded <- predict_grid(
    x_range,
    data[[x_var]],
    resolution,
    control$value,
    control_from_fit = control$recorded
  )
  upper <- extrapolation_upper(extrapolate, recorded, report_lower = FALSE)
  extending <- !is.null(upper) && upper > utils::tail(recorded, 1)
  newdata <- bnec_grid(object, recorded)
  fitted_grid <- bnec_fitted_grid(
    object,
    recorded,
    x_var,
    upper = if (extending) upper else NULL,
    limits = if (identical(extrapolate, FALSE)) NULL else extrapolate
  )
  if (!identical(extrapolate, FALSE)) {
    report_ignored_lower(extrapolate, recorded)
  }
  x_vec <- if (!is.null(fitted_grid)) {
    fitted_grid$recorded
  } else if (extending) {
    extend_prediction_grid(recorded, upper)
  } else {
    newdata[[x_var]]
  }
  if (extending) {
    attr(x_vec, "original_range") <- range(recorded)
    newdata <- bnec_grid(object, x_vec)
  }
  if (is.null(fitted_grid)) {
    x_vec <- effect_grid_values(x_vec)
  }
  if (nrow(newdata) != length(x_vec)) {
    newdata <- bnec_grid(object, x_vec)
  }
  newdata[[x_var]] <- as.numeric(x_vec)
  if (!is.null(object$observed_group)) {
    for (var in names(object$observed_group)) {
      newdata[[var]] <- rep(object$observed_group[[var]], nrow(newdata))
    }
  }
  if (!is.null(fitted_grid)) {
    attr(x_vec, "fitted_axis") <- fitted_grid$axis
  }

  per_model <- lapply(mod_fits, function(component) {
    posterior_epred(
      component$fit,
      newdata = newdata,
      re_formula = if (is.null(object$re_formula)) NA else object$re_formula
    )
  })
  n <- min(vapply(per_model, nrow, integer(1)))
  index <- bnec_draw_index(object, model_set, weights, n)
  curve <- do.call(
    rbind,
    lapply(model_set, function(m) {
      per_model[[m]][index$rows[[m]], , drop = FALSE]
    })
  )
  chk_bnec_recorded_control(
    curve,
    if (control$recorded) control$value else NULL
  )
  chk_defined_grid(list(curve), x_vec)
  per_model_asymptote <- lapply(mod_fits, function(component) {
    bnec_asymptote(
      component$fit,
      newdata,
      if (is.null(object$re_formula)) NA else object$re_formula
    )
  })
  asymptote <- lapply(stats::setNames(nm = directions()), function(direction) {
    unlist(
      lapply(model_set, function(m) {
        per_model_asymptote[[m]][[direction]][index$rows[[m]]]
      }),
      use.names = FALSE
    )
  })

  new_toxval_pred(
    curves = list(curve),
    keys = group_keys(),
    x_vec = unmark_prediction_grid(x_vec),
    threshold = list(bnec_set_threshold(
      mod_fits,
      index$rows,
      newdata,
      x_vec,
      if (is.null(object$re_formula)) NA else object$re_formula
    )),
    asymptote = list(asymptote),
    meta = build_meta(
      object = object,
      x_vec = x_vec,
      x_var = x_var,
      curves = list(curve),
      realisation = "draws",
      family = mod_fits[[1]]$fit$family$family,
      seed = index$seed,
      # a model with no realisation in the average stays in `model_weights`
      draw_model = rep(model_set, lengths(index$rows)),
      model_weights = weights,
      # keep every draw, not only the rows of the index, so that each model's
      # component reference is taken over its whole fit
      model_control = list(lapply(per_model, function(p) unname(p[, 1])))
    )
  )
}

#' @describeIn toxval_predict Method for a `bayesnecgroupfit` from
#'   `bayesnec::bnec_group()`. Each fitted level contributes its own posterior
#'   curve and control. Draw indices pair the levels for contrasts and pooling.
#' @order 8
#'
#' @export
toxval_predict.bayesnecgroupfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk_dots_unused(..., source = "`bayesnecgroupfit`")
  check_bayesnec_installed(object)
  predict_bnec_group(
    object,
    x_var,
    group_var,
    resolution,
    x_range,
    x_control,
    extrapolate
  )
}

#' @describeIn toxval_predict Method for a `bayesnecjointfit` from
#'   `bayesnec::bnec_joint()` on a grouped fit. Level curves use one joint
#'   posterior, so the same draw index identifies the same realisation.
#' @order 9
#'
#' @export
toxval_predict.bayesnecjointfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk_dots_unused(..., source = "`bayesnecjointfit`")
  check_bayesnec_installed(object)
  predict_bnec_joint(
    object,
    x_var,
    group_var,
    resolution,
    x_range,
    x_control,
    extrapolate
  )
}

#' @describeIn toxval_predict Method for a `bayesnechurdlefit` from
#'   `bayesnec::bnec_hurdle()`. `which` selects the combined expected response
#'   per unit exposed, growth conditional on survival, or survival probability.
#' @param which For a `bayesnechurdlefit`, `"combined"`, `"growth"` or
#'   `"survival"`.
#' @order 10
#'
#' @export
toxval_predict.bayesnechurdlefit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  which = "combined"
) {
  chk_dots_unused(..., source = "`bayesnechurdlefit`")
  check_bayesnec_installed(object)
  predict_bnec_hurdle(
    object,
    x_var,
    group_var,
    resolution,
    x_range,
    x_control,
    extrapolate,
    which
  )
}

#' @describeIn toxval_predict Method for any other `bayesnec` fit, which
#'   errors.
#' @order 11
#'
#' @export
toxval_predict.bnecfit <- function(
  object,
  ...,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE
) {
  chk::abort_chk(
    "`object` must be a ",
    chk::cc(bnec_supported_classes(), conj = " or "),
    " to be predicted by `toxval_predict()`, not a ",
    chk::cc(class(object)[1]),
    "."
  )
}

#' Assemble the metadata of a toxval_pred
#'
#' Every method builds its `meta` here. `resolution` and `x_range` are taken
#' from the grid, not from the call.
#'
#' @param object The fitted model the realisations came from.
#' @param x_vec The predictor grid.
#' @param x_var Name of the predictor variable.
#' @param curves The list of realisation matrices.
#' @param group_var Name of the grouping variable, or `NULL`.
#' @param multi_var The response names of a multivariate fit, or `NULL`.
#' @param realisation Either `"draws"` or `"bootstrap"`.
#' @param family The response distribution: the `brms` family, named by
#'   response for a multivariate fit, the `type` of a `drc` fit, or `NULL`
#'   where there is none.
#' @param seed The bootstrap seed, or `NULL`.
#' @param ... Optional elements of `meta`, such as `draw_model` and
#'   `model_weights`, appended to the required ones.
#'
#' @return A named list with the required `meta` fields of [toxval_pred].
#'
#' @noRd
build_meta <- function(
  object,
  x_vec,
  x_var,
  curves,
  group_var = NULL,
  multi_var = NULL,
  realisation,
  family = NULL,
  seed = NULL,
  group_counts = NULL,
  ...
) {
  per_curve <- is.list(x_vec)
  grids <- if (per_curve) x_vec else list(x_vec)
  first <- grids[[1]]
  grid_meta <- pred_grid_meta(curves, x_vec)
  original_ranges <- lapply(grids, attr, "original_range")
  required <- list(
    source_class = class(object)[1],
    x_var = x_var,
    group_var = group_var,
    multi_var = multi_var,
    resolution = grid_meta$resolution,
    x_range = grid_meta$x_range,
    x_axis = if (is.null(attr(first, "fitted_axis"))) "recorded" else "fitted",
    # predict_grid() starts the grid at the control concentration
    x_control = grid_meta$x_control,
    family = family,
    realisation = realisation,
    n_realisation = grid_meta$n_realisation,
    seed = seed
  )
  original_range <- if (per_curve) original_ranges else original_ranges[[1]]
  c(
    required,
    if (any(lengths(original_ranges) > 0L)) {
      list(
        x_original_range = original_range,
        x_original_resolution = if (per_curve) {
          vapply(
            seq_along(grids),
            function(i) sum(grids[[i]] <= original_ranges[[i]][2]),
            integer(1)
          )
        } else {
          sum(first <= original_range[2])
        }
      )
    },
    if (!is.null(group_counts)) list(group_counts = group_counts),
    if (
      inherits(
        object,
        c(
          "bayesnecfit",
          "bayesmanecfit",
          "bayesnecjointfit",
          "bayesnechurdlefit"
        )
      )
    ) {
      list(sig_val = rep(bnec_nsec_sig_val(object), length(curves)))
    },
    list(...)
  )
}

#' Names of population predictors in a brms formula
#' @param object A fitted brms model.
#' @return A character vector of population predictor names.
#' @noRd
brms_population_vars <- function(object) {
  terms <- brms::brmsterms(object$formula)
  forms <- if (is.null(terms$terms)) list(terms) else terms$terms
  unique(unlist(
    lapply(forms, function(form) {
      params <- c(form$dpars, form$nlpars)
      unlist(
        lapply(params, function(term) all.vars(term$fe)),
        use.names = FALSE
      )
    }),
    use.names = FALSE
  ))
}

#' The responses of a brmsfit, read from its formula
#'
#' @param object A fitted model of class [brms::brmsfit].
#'
#' @return A list with `names`, the response names of a multivariate fit as
#'   `posterior_epred()` names them, or `NULL` for a univariate fit; `family`,
#'   one string for a univariate fit and a vector named by response for a
#'   multivariate one; and `trials_var`, the columns holding the trials
#'   of any binomial response, named by response for a multivariate fit, or
#'   `NULL`.
#'
#' @noRd
brms_responses <- function(object) {
  terms <- brms::brmsterms(object$formula)
  multivariate <- brms::is.mvbrmsformula(object$formula)
  forms <- if (multivariate) terms$terms else list(terms)

  family <- vapply(forms, function(form) form$family$family, character(1))
  trials_var <- unlist(lapply(forms, trials_column))
  if (!multivariate) {
    return(list(
      names = NULL,
      family = unname(family),
      trials_var = trials_var
    ))
  }
  list(names = names(forms), family = family, trials_var = trials_var)
}

#' The column holding the trials of a binomial response
#'
#' The trials are set to 1 in the prediction data, so that a binomial response
#' is predicted as a proportion. That needs them to be a single column:
#' a constant, as in `trials(10)`, or an expression, as in `trials(n + m)`,
#' cannot be set to 1.
#'
#' @param form The `brmsterms` of one response.
#'
#' @return The name of the trials column, or `NULL` where the response has no
#'   trials.
#'
#' @noRd
trials_column <- function(form) {
  trials <- form$adforms$trials
  if (is.null(trials)) {
    return(NULL)
  }
  # the right-hand side is `resp_trials(<expression>)`
  expr <- trials[[2]][[2]]
  if (!is.symbol(expr)) {
    chk::abort_chk(
      "The trials of a binomial response must be a single column of the ",
      "data, not ",
      chk::cc(deparse(expr)),
      "; it is set to 1 to predict a proportion."
    )
  }
  as.character(expr)
}

#' Posterior draws of every curve in a brmsfit
#'
#' A grouped fit is predicted once per level, and a multivariate fit gives one
#' curve per response from each prediction, so the curves run by response
#' within group.
#'
#' @param object A fitted model of class [brms::brmsfit].
#' @param x_vec The predictor grid.
#' @param x_var Name of the predictor variable.
#' @param group_var Name of the grouping variable, or `NULL`.
#' @param responses The output of `brms_responses()`.
#'
#' @return A list with `curves`, a list of matrices with one per curve, and
#'   `keys`, the [toxval_pred] table identifying them.
#'
#' @noRd
brms_curves <- function(
  object,
  x_vec,
  x_var,
  group_var,
  responses,
  spec = NULL
) {
  groups <- NULL
  if (!is.null(spec)) {
    groups <- spec$labels
  } else if (!is.null(group_var)) {
    groups <- group_levels(object$data[[group_var]])
  }
  by_group <- lapply(seq_len(max(1L, length(groups))), function(i) {
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    level <- if (is.null(spec)) NULL else spec$constants[[i]]
    epred <- epred_curve(
      object,
      grid,
      x_var,
      if (is.null(spec)) group_var else NULL,
      if (is.null(spec)) groups[i] else NULL,
      responses$trials_var,
      level = level,
      re_formula = if (is.null(spec)) NA else spec$re_formula
    )
    if (is.null(responses$names)) {
      return(list(epred))
    }
    # matched by name, not by position
    lapply(responses$names, function(response) {
      matrix(
        epred[,, response],
        nrow = dim(epred)[1],
        ncol = dim(epred)[2]
      )
    })
  })
  list(
    curves = unlist(by_group, recursive = FALSE),
    keys = brms_keys(groups, responses$names)
  )
}

#' Read the `nec` predictor at each fitted curve's group level
#' @param object A brms fit.
#' @param x_vec,x_var The prediction grid and predictor name.
#' @param group_var,responses,spec The grouping and response specifications.
#' @return One threshold vector per curve, or `NULL`.
#' @noRd
brms_threshold <- function(
  object,
  x_vec,
  x_var,
  group_var,
  responses,
  spec = NULL
) {
  if (!is.null(responses$names)) {
    return(NULL)
  }
  formula <- object$formula$pforms[["nec"]]
  if (is.null(formula) || x_var %in% all.vars(formula[[3]])) {
    return(NULL)
  }
  groups <- if (is.null(spec)) {
    if (is.null(group_var)) {
      list(NULL)
    } else {
      as.list(group_levels(object$data[[group_var]]))
    }
  } else {
    spec$constants
  }
  lapply(seq_along(groups), function(i) {
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    newdata <- brms_newdata(
      grid[1],
      x_var,
      if (is.null(spec)) group_var else NULL,
      if (is.null(spec)) groups[[i]] else NULL,
      responses$trials_var
    )
    if (!is.null(spec)) {
      for (var in names(groups[[i]])) {
        newdata[[var]] <- groups[[i]][[var]]
      }
    }
    unname(brms::posterior_linpred(
      object,
      newdata = newdata,
      nlpar = "nec",
      re_formula = if (is.null(spec)) NA else spec$re_formula
    )[, 1])
  })
}

#' Align equation thresholds with the draws selected for a model average
#' @param fits The model fits in the order used to form the average.
#' @param rows A list of draw indices in the same order as `fits`.
#' @inheritParams bnec_threshold
#' @return A vector in selection order, with `NA` for smooth equations.
#' @noRd
bnec_set_threshold <- function(fits, rows, newdata, x_vec, re_formula) {
  unlist(
    Map(
      function(fit, selected) {
        if (!length(selected)) {
          return(numeric())
        }
        value <- bnec_threshold(fit, newdata, x_vec, re_formula)
        if (is.null(value)) {
          rep(NA_real_, length(selected))
        } else {
          value[[1]][selected]
        }
      },
      fits,
      rows
    ),
    use.names = FALSE
  )
}

#' Extract a bayesnec threshold on the recorded predictor scale
#'
#' For a combined curve take the minimum on the fitted scale before
#' inverting the predictor. A tagged joint formula has only a mean block.
#' @param object A single bayesnec fit or a joint refit.
#' @param newdata Prediction data for the curve, including level indicators.
#' @param x_vec The recorded grid with its fitted axis if transformed.
#' @param re_formula The group terms to include in the prediction.
#' @param dpar The selected block of a two-part fit, or `NULL` for both.
#' @param level The name of a joint level, or `NULL` for a single fit.
#' @return One vector in a list, or `NULL` when no selected block has a
#'   threshold. A combined curve with just one threshold gets `NA` draws.
#' @noRd
bnec_threshold <- function(
  object,
  newdata,
  x_vec,
  re_formula,
  dpar = NULL,
  level = NULL
) {
  fit <- object$fit
  family <- fit$family$family
  two_part <- family %in% bnec_two_part_families()
  # A joint refit tags the parameters when levels use different equations.
  tag <- if (!is.null(level)) object$level_spec$tags[[level]]
  parameter <- function(name) {
    nlpar <- paste0(name, tag)
    as.numeric(brms::posterior_linpred(
      fit,
      newdata = newdata[1, , drop = FALSE],
      nlpar = nlpar,
      re_formula = re_formula
    )[, 1])
  }
  parameters <- "nec"
  if (two_part && is.null(tag) && !identical(dpar, "mu")) {
    zero <- paste0(bnec_zero_dpar(family), "nec")
    parameters <- if (is.null(dpar)) c("nec", zero) else zero
  }
  present <- paste0(parameters, tag) %in% names(fit$formula$pforms)
  if (!any(present)) {
    return(NULL)
  }
  if (!all(present)) {
    return(list(rep(NA_real_, brms::ndraws(fit))))
  }
  # Take the minimum before inversion. A decreasing transformation
  # reverses the order of the two thresholds.
  value <- Reduce(pmin, lapply(parameters, parameter))
  axis <- attr(x_vec, "fitted_axis")
  if (!is.null(axis)) {
    if (isTRUE(axis$reversed)) {
      value <- -value
    }
    recorded <- bnec_axis_inverse(axis, value)
    if (isTRUE(axis$reversed) || is.list(axis$inverse)) {
      # A numerical inverse ends at the grid bounds. Preserve which side
      # an outlying draw falls on for the flatness and censoring checks.
      recorded[value < min(axis$values)] <- -Inf
      recorded[value > max(axis$values)] <- Inf
    }
    recorded[!is.finite(value)] <- NA_real_
    value <- recorded
  }
  list(as.numeric(value))
}

#' The `keys` table of a brmsfit, with responses within groups
#'
#' @param groups The levels of the grouping variable, or `NULL`.
#' @param responses The response names of a multivariate fit, or `NULL`.
#'
#' @noRd
brms_keys <- function(groups, responses) {
  if (is.null(responses)) {
    return(group_keys(groups))
  }
  n_groups <- max(1L, length(groups))
  keys <- data.frame(
    response = factor(rep(responses, times = n_groups), levels = responses)
  )
  if (is.null(groups)) {
    return(keys)
  }
  groups <- as.character(groups)
  data.frame(
    group = factor(rep(groups, each = length(responses)), levels = groups),
    keys
  )
}

#' Check that the levels of `group_var` give different curves
#'
#' Setting every group-level deviation to zero gives the same curve for a
#' nested grouping. For a multivariate fit
#' the curves are compared within each response, and it is an error only when
#' `group_var` changes the curve of no response.
#'
#' @param curves The list of realisation matrices, responses within groups.
#' @param n_responses The number of responses, 1 for a univariate fit.
#'
#' @noRd
chk_population_level <- function(curves, n_responses, nested = FALSE) {
  if (length(curves) == n_responses) {
    if (nested) {
      chk::abort_chk(
        "`group_var` is nested within concentration: its level was observed at only one concentration and has no curve of its own."
      )
    }
    return(invisible(curves))
  }
  same <- vapply(
    seq_len(n_responses),
    function(r) {
      by_group <- curves[seq(r, length(curves), by = n_responses)]
      all(vapply(by_group[-1], identical, logical(1), by_group[[1]]))
    },
    logical(1)
  )
  if (all(same)) {
    chk::abort_chk(
      if (nested) {
        "`group_var` is nested within concentration: each level was observed at only one concentration and has no curve of its own."
      } else {
        "`group_var` must change the fitted curve; its population groups give the same curve."
      }
    )
  }
  invisible(curves)
}

#' The `keys` table of an ungrouped or grouped fit
#'
#' @param groups The levels of the grouping variable, in curve order, or `NULL`
#'   for a single curve.
#'
#' @return A data frame with a factor `group` column whose levels follow the
#'   curve order, or one row and no columns when `groups` is `NULL`.
#'
#' @noRd
group_keys <- function(groups = NULL) {
  if (is.null(groups)) {
    return(data.frame(row.names = 1L))
  }
  groups <- as.character(groups)
  data.frame(group = factor(groups, levels = groups))
}

#' The levels of a grouping variable, in a stable order
#'
#' The levels become the group descriptor of the result, so they are ordered by
#' the content of the variable rather than by the order its rows happen to be
#' in: re-sorting the input data must not re-order the output.
#' Character levels are sorted with `method = "radix"`, which uses the C-locale
#' order in every session.
#'
#' @param x A grouping variable.
#'
#' @return The observed levels, as a factor where `x` is one so that the
#'   levels survive into `newdata`.
#'
#' @noRd
group_levels <- function(x) {
  if (is.factor(x)) {
    x <- droplevels(x)
    return(factor(levels(x), levels = levels(x)))
  }
  sort(unique(x), method = "radix")
}

#' Posterior draws of the mean curve over a grid
#'
#' @param object A fitted model of class [brms::brmsfit].
#' @param x_vec The predictor grid.
#' @param x_var Name of the predictor variable.
#' @param group_var Name of the grouping variable, or `NULL`.
#' @param group A single level of the grouping variable.
#' @param trials_var The columns holding the trials of a binomial response,
#'   which are set to 1, or `NULL`.
#'
#' @details
#' Where `brms` cannot build the prediction data because the model has another
#' population-level predictor, its error is restated in terms of `x_var` and
#' `group_var` (#56). Which variables need a value is left to `brms`.
#'
#' @return A numeric matrix, one row per draw and one column per grid value,
#'   or for a multivariate fit an array with a third dimension named by
#'   response.
#'
#' @noRd
epred_curve <- function(
  object,
  x_vec,
  x_var,
  group_var = NULL,
  group = NULL,
  trials_var = NULL,
  level = NULL,
  re_formula = NA
) {
  newdata <- brms_newdata(x_vec, x_var, group_var, group, trials_var)
  if (!is.null(level)) {
    for (var in names(level)) {
      newdata[[var]] <- rep(level[[var]], nrow(newdata))
    }
  }
  tryCatch(
    posterior_epred(object, newdata = newdata, re_formula = re_formula),
    brms_error = function(e) {
      message <- conditionMessage(e)
      if (!grepl("can neither be found in 'data'", message, fixed = TRUE)) {
        stop(e)
      }
      quoted <- regmatches(message, gregexpr("'[^']+'", message))[[1]]
      missing_vars <- setdiff(gsub("'", "", quoted), c("data", "data2"))
      chk::abort_chk(
        "`object` needs a value of ",
        chk::cc(missing_vars, conj = " and "),
        " to predict; name it as `x_var`, or as `group_var` to get one curve ",
        "per level."
      )
    }
  )
}

#' The prediction data of one curve of a brmsfit
#'
#' @noRd
brms_newdata <- function(x_vec, x_var, group_var, group, trials_var) {
  newdata <- stats::setNames(data.frame(x_vec), x_var)
  if (!is.null(group_var)) {
    newdata[[group_var]] <- group
  }
  for (var in trials_var) {
    newdata[[var]] <- 1
  }
  newdata
}

#' Check the `asymptote` of a brmsfit
#'
#' @noRd
chk_brms_asymptote <- function(asymptote, object, responses) {
  if (is.null(asymptote)) {
    return(invisible(asymptote))
  }
  if (!is.null(responses$names)) {
    chk::abort_chk(
      "`asymptote` must be NULL for a multivariate `brmsfit`; an asymptote ",
      "per response is not supported."
    )
  }
  if (!is.character(asymptote) && !is.numeric(asymptote)) {
    chk::abort_chk("`asymptote` must be character or numeric.")
  }
  chk::chk_not_any_na(asymptote, x_name = "`asymptote`")
  chk::chk_named(asymptote, x_name = "`asymptote`")
  chk::chk_subset(
    names(asymptote),
    directions(),
    x_name = "names of `asymptote`"
  )
  chk::chk_unique(names(asymptote), x_name = "names of `asymptote`")
  if (is.numeric(asymptote) && !all(is.finite(asymptote))) {
    chk::abort_chk("`asymptote` must be finite.")
  }
  if (is.character(asymptote)) {
    nlpars <- names(object$formula$pforms)
    if (!all(asymptote %in% nlpars)) {
      chk::abort_chk(
        "`asymptote` must name non-linear parameters of `object`",
        if (length(nlpars)) {
          paste0(", one of ", chk::cc(nlpars, conj = " or "))
        } else {
          ", which has none"
        },
        ", not ",
        chk::cc(setdiff(asymptote, nlpars), conj = " and "),
        "."
      )
    }
  }
  if (is.character(asymptote)) {
    family <- object$family$family
    if (
      !(family %in%
        brms_mean_families() ||
        family %in% c("hurdle_gamma", "zero_one_inflated_beta") ||
        "zi" %in% brms_mixture_dpars(family)) ||
        brms_asymptote_special(object$formula)
    ) {
      chk::abort_chk(
        "`asymptote` must be numeric for this ",
        chk::cc(family),
        " fit; a named parameter does not establish the limit of its ",
        "expected response. Supply a numeric asymptote on the ",
        "expected-response scale."
      )
    }
    for (dpar in brms_mixture_dpars(family)) {
      formula <- object$formula$pforms[[dpar]]
      if (!is.null(formula) && !identical(formula[[3]], 1)) {
        chk::abort_chk(
          "`asymptote` must be numeric when the `",
          dpar,
          "` parameter of `object` depends on data; its limit beyond the ",
          "prediction grid is not defined by the named parameter."
        )
      }
    }
  }
  invisible(asymptote)
}

#' Families whose expected response is their mean parameter
#'
#' Binomial families are predicted at one trial. Rate denominators,
#' truncation and autocorrelation are checked separately.
#'
#' @return Character family names.
#' @noRd
brms_mean_families <- function() {
  c(
    "bernoulli",
    "beta",
    "beta_binomial",
    "binomial",
    "exgaussian",
    "exponential",
    "frechet",
    "gamma",
    "gaussian",
    "geometric",
    "inverse.gaussian",
    "negbinomial",
    "negbinomial2",
    "poisson",
    "skew_normal",
    "student",
    "von_mises",
    "weibull"
  )
}

#' Whether response modifiers change the limit of a named mean parameter
#'
#' @param formula A `brmsformula` from the fit.
#' @return `TRUE` when a rate, truncation or autocorrelation modifier applies.
#' @noRd
brms_asymptote_special <- function(formula) {
  has_special <- function(expr) {
    if (!is.call(expr)) {
      return(FALSE)
    }
    if (
      identical(expr[[1]], as.name("rate")) ||
        identical(expr[[1]], as.name("trunc"))
    ) {
      return(TRUE)
    }
    any(vapply(as.list(expr)[-1], has_special, logical(1)))
  }
  has_special(formula$formula[[2]]) || !is.null(formula$ac)
}

#' Mixture parameters needed to transform a named brms asymptote
#'
#' @param family The family name of a `brmsfit`.
#' @return Character names for a supported family, or `NULL` otherwise.
#' @noRd
brms_mixture_dpars <- function(family) {
  if (
    family %in%
      c(
        "zero_inflated_poisson",
        "zero_inflated_negbinomial",
        "zero_inflated_beta",
        "zero_inflated_binomial",
        "zero_inflated_beta_binomial"
      )
  ) {
    return("zi")
  }
  if (family == "hurdle_gamma") {
    return("hu")
  }
  if (family == "zero_one_inflated_beta") {
    return(c("zoi", "coi"))
  }
  NULL
}

#' The asymptotes of every curve of a brmsfit
#'
#' A named non-linear parameter is predicted per draw at the first grid value,
#' with the same group-level terms as the curve. `brms` applies the
#' link to the whole non-linear formula, so the parameter is on the link scale
#' and is put on the response scale by the inverse link. A constant mixture
#' probability then maps that mean limit to the expected-response limit.
#'
#' @param asymptote The `asymptote` argument of `toxval_predict.brmsfit()`.
#' @param n_realisation The number of posterior draws.
#' @inheritParams epred_curve
#'
#' @return `NULL` when `asymptote` is `NULL`, otherwise a list with one element
#'   per curve, each a list of two numeric vectors, `decreasing` and
#'   `increasing`.
#'
#' @noRd
brms_asymptote <- function(
  object,
  asymptote,
  x_vec,
  x_var,
  group_var,
  trials_var,
  n_realisation,
  spec = NULL
) {
  if (is.null(asymptote)) {
    return(NULL)
  }
  linkinv <- if (is.character(asymptote)) brms_linkinv(object)
  groups <- list(NULL)
  if (!is.null(spec)) {
    groups <- spec$constants
  } else if (!is.null(group_var)) {
    groups <- as.list(group_levels(object$data[[group_var]]))
  }
  lapply(seq_along(groups), function(i) {
    group <- groups[[i]]
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    newdata <- brms_newdata(
      grid[1],
      x_var,
      if (is.null(spec)) group_var else NULL,
      if (is.null(spec)) group else NULL,
      trials_var
    )
    if (!is.null(spec)) {
      for (var in names(group)) {
        newdata[[var]] <- group[[var]]
      }
    }
    re_formula <- if (is.null(spec)) NA else spec$re_formula
    dpars <- if (is.character(asymptote)) {
      brms_mixture_dpars(object$family$family)
    }
    mixture <- lapply(dpars, function(dpar) {
      unname(brms::posterior_linpred(
        object,
        newdata = newdata,
        dpar = dpar,
        re_formula = re_formula,
        transform = TRUE
      )[, 1])
    })
    names(mixture) <- dpars
    values <- lapply(directions(), function(direction) {
      if (!direction %in% names(asymptote)) {
        return(rep(NA_real_, n_realisation))
      }
      value <- asymptote[[direction]]
      if (is.numeric(value)) {
        return(rep(value, n_realisation))
      }
      linpred <- brms::posterior_linpred(
        object,
        newdata = newdata,
        nlpar = value,
        re_formula = re_formula
      )
      limit <- linkinv(unname(linpred[, 1]))
      if (identical(object$family$family, "zero_one_inflated_beta")) {
        return(mixture$zoi * mixture$coi + (1 - mixture$zoi) * limit)
      }
      if (length(dpars) == 1L) {
        return((1 - mixture[[dpars]]) * limit)
      }
      limit
    })
    stats::setNames(values, directions())
  })
}

#' The inverse link of a brmsfit
#'
#' @noRd
brms_linkinv <- function(object) {
  link <- object$family$link
  tryCatch(
    stats::make.link(link)$linkinv,
    error = function(e) {
      chk::abort_chk(
        "`asymptote` must be numeric for a `brmsfit` with link ",
        chk::cc(link),
        "; a named parameter is on the link scale, and the link has no ",
        "inverse here."
      )
    }
  )
}

#' Split `drc` parameter names into parameter and curve
#'
#' `drc` names its coefficients `<parameter>:<curve>`, using `(Intercept)` as
#' the curve for a fit with a single curve. The split is on the first colon:
#' `drc`'s parameter names (`b`, `c`, `d`, `e`, `f`) contain none, while a curve
#' level comes from the data and may.
#'
#' @param nms Character vector of coefficient names.
#'
#' @return A list with character elements `param` and `curve`.
#'
#' @noRd
drc_split_parm_names <- function(nms) {
  pos <- regexpr(":", nms, fixed = TRUE)
  if (any(pos == -1L)) {
    chk::abort_chk(
      "`coef(object)` must be named <parameter>:<curve>, as `drc` names them."
    )
  }
  list(
    param = substr(nms, 1L, pos - 1L),
    curve = substr(nms, pos + 1L, nchar(nms))
  )
}

#' Evaluate a `drc` mean function over a grid at many parameter draws
#'
#' `object$fct$fct(x, parm)` evaluates the mean function at one parameter
#' vector per element of `x`, so every draw is evaluated in a single call by
#' repeating the grid once per draw and each draw once per grid point.
#'
#' @param object A fitted model of class `drc`.
#' @param x_vec The predictor grid.
#' @param parms A matrix of parameter draws, one row per draw, with columns in
#'   the order the mean function expects.
#'
#' @return A numeric matrix, one row per draw and one column per grid value.
#'
#' @noRd
drc_eval_curve <- function(object, x_vec, parms) {
  n <- nrow(parms)
  nx <- length(x_vec)
  x_rep <- rep(x_vec, times = n)
  draw_rows <- rep(seq_len(n), each = nx)
  y <- object$fct$fct(
    x_rep,
    parms[draw_rows, , drop = FALSE]
  )
  matrix(as.numeric(y), nrow = n, ncol = nx, byrow = TRUE)
}

#' Bootstrap realisations of every curve in a `drc` fit
#'
#' @param object A fitted model of class `drc`.
#' @param x_vec The predictor grid.
#' @param group_var Name of the `curveid` column, or `NULL` for a single curve.
#' @param n_boot Number of bootstrap replicates.
#' @param seed Seed for the draw, or `NULL`.
#' @param parms A parameter-draw matrix, or `NULL` to draw `n_boot` vectors.
#'
#' @return A list with `curves`, a list of matrices with one per curve,
#'   `keys`, the [toxval_pred] table identifying them, and `asymptote`, the
#'   output of `drc_asymptote()` for each curve.
#'
#' @noRd
drc_curves <- function(
  object,
  x_vec,
  group_var,
  n_boot,
  seed = NULL,
  parms = NULL
) {
  if (is.null(parms)) {
    parms <- boot_parms(object, n_boot, seed, log_scale = drc_log_parms(object))
  }
  split <- drc_split_parm_names(colnames(parms))

  # `drc` suffixes a parameter with `(Intercept)` when it is shared across every
  # curve, and with the curve otherwise, so a fit with `pmodels` carries both
  # kinds at once
  is_shared <- split$curve == "(Intercept)"
  curve_ids <- unique(split$curve[!is_shared])
  grouped <- length(curve_ids) > 0
  if (!grouped) {
    curve_ids <- "(Intercept)"
  }

  # the curves are recorded in the coefficient names, so they are read from
  # there rather than from a column position (#34)
  if (is.null(group_var) && grouped) {
    chk::abort_chk(
      "`group_var` must be supplied for a `drc` fit with more than one curve; ",
      "`object` has ",
      length(curve_ids),
      " (",
      chk::cc(curve_ids, conj = " and "),
      ")."
    )
  }
  if (!is.null(group_var) && !grouped) {
    chk::abort_chk(
      "`group_var` must be NULL for a `drc` fit with a single curve; ",
      "`object` was not fitted with a `curveid`."
    )
  }

  if (grouped) {
    curveid <- object$dataList$names$cNames
    if (group_var != curveid) {
      chk::abort_chk(
        "`group_var` must be the `curveid` of `object`, not ",
        chk::cc(group_var),
        "."
      )
    }
    # `coef()` orders the curves by row when the `curveid` is a character
    # column, so they are put in the order `brms_curves()` gives its groups
    labels <- as.character(group_levels(object$dataList$curveid))
    curve_ids <- curve_ids[order(match(curve_ids, labels))]
  }

  # one draw of the whole parameter vector per replicate, so the curves stay
  # aligned with each other replicate by replicate
  curve_parms <- lapply(curve_ids, function(id) {
    parms[, drc_curve_cols(split, is_shared, id), drop = FALSE]
  })
  curves <- lapply(seq_along(curve_parms), function(i) {
    curve_parm <- curve_parms[[i]]
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    drc_eval_curve(object, grid, curve_parm)
  })
  asymptote <- lapply(curve_parms, function(curve_parm) {
    drc_asymptote(object$fct, curve_parm)
  })

  list(
    curves = curves,
    keys = group_keys(if (grouped) curve_ids),
    threshold = if (inherits(object$fct, "NEC")) {
      values <- lapply(seq_along(curve_parms), function(i) {
        drc_nec_threshold(object$fct, curve_parms[[i]])
      })
      if (all(vapply(values, is.null, logical(1)))) NULL else values
    } else {
      NULL
    },
    asymptote = asymptote
  )
}

#' Read the fourth parameter of a `drc` NEC mean function
#' @param fct A `drc` NEC mean function.
#' @param parms The coefficient draws for one curve, in `coef()` order.
#' @return The threshold in each draw.
#' @noRd
drc_nec_threshold <- function(fct, parms) {
  env <- environment(fct$fct)
  if (
    is.environment(env) && exists("notFixed", envir = env, inherits = FALSE)
  ) {
    not_fixed <- get("notFixed", envir = env, inherits = FALSE)
    if (
      is.logical(not_fixed) &&
        length(not_fixed) == 4L &&
        !anyNA(not_fixed) &&
        sum(not_fixed) == ncol(parms)
    ) {
      if (!not_fixed[4]) {
        if (!exists("fixed", envir = env, inherits = FALSE)) {
          return(NULL)
        }
        fixed <- get("fixed", envir = env, inherits = FALSE)
        if (
          !(is.numeric(fixed) || is.logical(fixed)) ||
            length(fixed) != 4L ||
            !is.finite(fixed[4])
        ) {
          return(NULL)
        }
        return(rep(as.numeric(fixed[4]), nrow(parms)))
      }
      return(unname(parms[, sum(not_fixed[seq_len(4)])]))
    }
  }
  if (ncol(parms) == 4L) unname(parms[, 4L]) else NULL
}

#' The coefficients of a `drc` fit to bootstrap on the log scale
#'
#' A parameter that the mean function requires to be positive is drawn on the
#' log scale by `boot_parms()`. For an `NEC` mean function, the slope and
#' threshold are also drawn on that scale. A non-positive estimate stays on
#' its coefficient scale. Only classes in `drc_log_classes` are considered.
#'
#' @param object A fitted model of class `drc`.
#'
#' @return The names of the coefficients, as `coef(object)` names them, to draw
#'   on the log scale: every curve's coefficient for each parameter that
#'   `drc_positive_parms()` returns.
#'
#' @noRd
drc_log_parms <- function(object) {
  if (!inherits(object$fct, drc_log_classes)) {
    return(character())
  }
  mu <- stats::coef(object)
  split <- drc_split_parm_names(names(mu))
  is_shared <- split$curve == "(Intercept)"
  # every curve has the same mean function, so the first is tested for all
  first_curve <- c(split$curve[!is_shared], "(Intercept)")[1]
  cols <- drc_curve_cols(split, is_shared, first_curve)
  dose <- object$dataList$dose
  positive <- drc_positive_parms(
    object$fct,
    stats::setNames(mu[cols], split$param[cols]),
    dose[dose > 0]
  )
  # a log needs a positive estimate on every curve, not only the first
  positive <- positive[vapply(
    positive,
    function(param) all(mu[split$param == param] > 0),
    logical(1)
  )]
  names(mu)[split$param %in% positive]
}

#' The classes of `drc` mean functions with a parameter that must be positive
#'
#' The mean function evaluates `log(dose / e)` or `log(e)` in `llogistic()`
#' (`LL.*`, `l*`, `MM.*`), `weibull1()` (`W1.*`, `w*`, `EXD.*`), `weibull2()`
#' and `weibull2x()` (`W2.*`, `AR.*`, `W2x.*`), `lnormal()` (`LN.*`),
#' `braincousens()` (`BC.*`, `bcl*`), `cedergreen()` (`CRS.4*`, `CRS.5*`,
#' `ml*`), `CRS.6()`, `ucedergreen()` (`UCRS.*`, `uml*`), `lgaussian()` and
#' `baro5()`, and `log(dose / e1)` and `log(dose / e2)` in `twophase()`. In
#' `gammadr()` `e` is the shape of a gamma distribution. The `NEC` functions
#' require a positive slope and threshold to give an NEC curve. The helper
#' `drc_positive_parms()` selects the parameters to draw on the log scale.
#'
#' @noRd
drc_log_classes <- c(
  "llogistic",
  "Weibull-1",
  "Weibull-2",
  "log-normal",
  "braincousens",
  "mllogistic",
  "cedergreen.extended",
  "UCRS",
  "lgaussian",
  "baro5",
  "two-phase",
  "gamma",
  "NEC"
)

#' The parameters of a `drc` fit selected for log-scale draws
#'
#' For an `NEC` function, the positive estimated slope `b` and threshold `e`
#' at full-vector positions one and four are returned. If the fixed positions
#' cannot be read, no parameter is selected. For other functions, a parameter
#' is returned when its value is positive and negating it gives `NaN` at some
#' `dose`. The probe does not rely on parameter names:
#' `LL2.*` shares the class of `LL.*`, and `LN.*(loge = TRUE)` that of `LN.*`,
#' but each estimates `log(e)`, which may take either sign.
#'
#' @param fct The `fct` of a `drc` fit.
#' @param parm A named numeric vector, one value of every parameter of one
#'   curve, in the order the mean function takes them.
#' @param dose Positive doses at which to evaluate the mean function.
#'
#' @return The names of `parm` that must be positive.
#'
#' @noRd
drc_positive_parms <- function(fct, parm, dose) {
  if (inherits(fct, "NEC")) {
    # NEC() has no fct$fixed; its mean-function closure records fixed positions.
    fct_env <- environment(fct$fct)
    if (
      !is.environment(fct_env) ||
        !exists("notFixed", envir = fct_env, inherits = FALSE)
    ) {
      return(character())
    }
    not_fixed <- get(
      "notFixed",
      envir = fct_env,
      inherits = FALSE
    )
    if (
      !is.logical(not_fixed) ||
        length(not_fixed) != 4L ||
        anyNA(not_fixed) ||
        sum(not_fixed) != length(parm)
    ) {
      return(character())
    }
    estimated <- which(not_fixed)
    selected <- which(estimated %in% c(1L, 4L) & parm > 0)
    return(names(parm)[selected])
  }
  parm_mat <- matrix(
    parm,
    nrow = length(dose),
    ncol = length(parm),
    byrow = TRUE
  )
  is_positive <- vapply(
    seq_along(parm),
    function(j) {
      if (parm[j] <= 0) {
        return(FALSE)
      }
      probe <- parm_mat
      probe[, j] <- -probe[, j]
      # drc warns "NaNs produced" for the negated value, which is the result
      # sought here
      any(is.nan(suppressWarnings(fct$fct(dose, probe))))
    },
    logical(1)
  )
  names(parm)[is_positive]
}

#' The asymptotes of a `drc` curve at every parameter draw
#'
#' `drc` gives the limits of its mean function with `fct$lowerAs()` and
#' `fct$upperAs()`, which also return a limit that `fct$fixed` fixes, such as
#' the lower limit of 0 in `LL.3()`. They take one parameter vector:
#' given a matrix, `lowerAs()` returns a wrong value with a warning, so they
#' are applied row by row. Weibull functions without these accessors take
#' their `c` and `d` limits from positions 2 and 3 of the full parameter
#' vector, including fixed parameters. Where both limits are available, the
#' smaller is the decreasing asymptote and the larger is the increasing one.
#'
#' @param fct The `fct` of a `drc` fit.
#' @param parms A matrix of parameter draws for one curve, one row per draw.
#'
#' @return A list of two numeric vectors, `decreasing` (the lower limit) and
#'   `increasing` (the upper limit), `NA` where `fct` gives no such limit.
#'
#' @noRd
drc_asymptote <- function(fct, parms) {
  if (drc_weibull_without_accessors(fct)) {
    full_parms <- matrix(
      rep(fct$fixed, each = nrow(parms)),
      nrow = nrow(parms)
    )
    full_parms[, is.na(fct$fixed)] <- parms
    return(list(
      decreasing = pmin(full_parms[, 2], full_parms[, 3]),
      increasing = pmax(full_parms[, 2], full_parms[, 3])
    ))
  }
  limit <- function(as_fun) {
    if (is.null(as_fun)) {
      return(rep(NA_real_, nrow(parms)))
    }
    unname(apply(parms, 1, function(parm) as.numeric(as_fun(parm))))
  }
  lower <- limit(fct$lowerAs)
  upper <- limit(fct$upperAs)
  if (!is.null(fct$lowerAs) && !is.null(fct$upperAs)) {
    return(list(
      decreasing = pmin(lower, upper),
      increasing = pmax(lower, upper)
    ))
  }
  list(decreasing = lower, increasing = upper)
}

#' Whether a `drc` Weibull function needs positional asymptotes
#'
#' @param fct The `fct` of a `drc` fit.
#'
#' @return `TRUE` for a covered Weibull function with no asymptote accessors.
#'
#' @noRd
drc_weibull_without_accessors <- function(fct) {
  is.null(fct$lowerAs) &&
    is.null(fct$upperAs) &&
    inherits(fct, c("Weibull-1", "Weibull-2"))
}

#' Locate the parameter columns of one curve
#'
#' The mean function takes the parameters in the order `drc` names them, so
#' each curve is assembled by taking its own value of every parameter, or the
#' shared value where it has none.
#'
#' @param split The output of `drc_split_parm_names()`.
#' @param is_shared Logical, which parameters are shared across all curves.
#' @param id The curve to assemble.
#'
#' @return An integer vector of column positions, in mean-function order.
#'
#' @noRd
drc_curve_cols <- function(split, is_shared, id) {
  vapply(
    unique(split$param),
    function(param) {
      found <- which(split$param == param & (split$curve == id | is_shared))
      if (length(found) != 1) {
        chk::abort_chk(
          "`coef(object)` must name parameter ",
          chk::cc(param),
          " exactly once for curve ",
          chk::cc(id),
          ", not ",
          length(found),
          " times."
        )
      }
      found
    },
    integer(1)
  )
}

#' Build the predictor grid
#'
#' The grid starts at the control concentration, so the first value of every
#' curve is the control response. `x_range` sets only the upper end.
#'
#' @param x_range The requested range, or `NULL` to end the grid at `max(x)`.
#' @param x The predictor values in the model data.
#' @param resolution Number of grid values.
#' @param x_control The control concentration, or `NULL` for `min(x)`.
#' @param control_from_fit Whether `x_control` was read from a fit's record.
#'
#' @return A numeric vector of length `resolution`.
#'
#' @noRd
predict_grid <- function(
  x_range,
  x,
  resolution,
  x_control = NULL,
  control_from_fit = FALSE
) {
  data_range <- range(x)
  if (is.null(x_range) && is.null(x_control) && diff(data_range) == 0) {
    chk::abort_chk(
      "`object` must have more than one value of the predictor, or ",
      "`x_range` must be supplied."
    )
  }
  if (is.null(x_control)) {
    x_control <- data_range[1]
  }
  if (!is.null(x_range) && !isTRUE(all.equal(x_range[1], x_control))) {
    if (control_from_fit) {
      chk::abort_chk(
        "`x_range` must start at the control concentration, ",
        format(x_control),
        ", read from the fit's record, not ",
        format(x_range[1]),
        "; supply an explicit `x_control` to override the record."
      )
    }
    chk::abort_chk(
      "`x_range` must start at the control concentration, ",
      format(x_control),
      ", not ",
      format(x_range[1]),
      "; supply `x_control` to name a different control concentration."
    )
  }
  upper <- if (is.null(x_range)) data_range[2] else x_range[2]
  if (x_control >= upper) {
    chk::abort_chk(
      "`x_control` must be below the upper end of the grid, ",
      format(upper),
      ", not ",
      format(x_control),
      "."
    )
  }
  if (x_control < data_range[1] || x_control > data_range[2]) {
    warning(
      "`x_control`, ",
      format(x_control),
      ", lies outside the range of the data, ",
      format(data_range[1]),
      " to ",
      format(data_range[2]),
      ", so the control response is predicted at a concentration that was ",
      "not tested.",
      call. = FALSE
    )
  }
  seq(x_control, upper, length.out = resolution)
}

#' Build controls and grids for fitted population groups
#' @param data Fitted observations.
#' @param x_var Predictor column name.
#' @param group_var Group column, or `NULL` for one curve.
#' @param x_range Optional requested grid range.
#' @param resolution Number of grid nodes.
#' @param x_control `"own"`, `"shared"` or one number.
#' @return A shared numeric grid or one grid per population group.
#' @noRd
group_prediction_grids <- function(
  data,
  x_var,
  group_var,
  x_range,
  resolution,
  x_control
) {
  x <- data[[x_var]]
  if (is.null(group_var)) {
    control <- if (is.character(x_control)) NULL else x_control
    return(predict_grid(x_range, x, resolution, control))
  }
  groups <- as.character(group_levels(data[[group_var]]))
  observed <- lapply(groups, function(group) {
    x[as.character(data[[group_var]]) == group]
  })
  own <- is.null(x_control) || identical(x_control, "own")
  if (own) {
    # Validate the supplied lower range against the lowest fitted concentration.
    predict_grid(x_range, x, resolution)
    controls <- vapply(observed, min, numeric(1))
    uppers <- rep(if (is.null(x_range)) max(x) else x_range[2], length(groups))
    if (length(unique(controls)) == 1L && length(unique(uppers)) == 1L) {
      return(predict_grid(x_range, x, resolution, controls[1]))
    }
    return(lapply(seq_along(groups), function(i) {
      predict_grid(
        c(controls[i], uppers[i]),
        observed[[i]],
        resolution,
        controls[i]
      )
    }))
  }
  control <- if (identical(x_control, "shared")) min(x) else x_control
  missing <- groups[
    !vapply(observed, function(values) control %in% values, logical(1))
  ]
  if (length(missing)) {
    warning(
      "No observation at the shared control concentration, ",
      format(control),
      ", for group(s): ",
      paste(missing, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  predict_grid(x_range, x, resolution, control)
}

#' Check that the model is defined over the whole grid
#'
#' A grid value at which no realisation of a curve has a finite prediction lies
#' outside where the model is defined, such as `x <= 0` for a formula with
#' `log(x)`. That is a mismatch between the grid and the model, so it errors
#' rather than returning `NA` estimates. A non-finite value in only some
#' realisations is left for `find_crossings()`, which skips it.
#'
#' @param curves The list of realisation matrices.
#' @param x_vec The predictor grid.
#'
#' @return `curves`, invisibly.
#'
#' @noRd
chk_defined_grid <- function(curves, x_vec) {
  for (i in seq_along(curves)) {
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    undefined <- colSums(is.finite(curves[[i]])) == 0
    if (!any(undefined)) {
      next
    }
    chk::abort_chk(
      "`object` gives no finite prediction at ",
      sum(undefined),
      " of ",
      length(grid),
      " grid values, between ",
      format(min(grid[undefined]), digits = 4),
      " and ",
      format(max(grid[undefined]), digits = 4),
      "; `x_control` and `x_range` must lie where the model is defined."
    )
  }
  invisible(curves)
}

#' @noRd
chk_x_range <- function(x_range) {
  if (is.null(x_range)) {
    return(invisible(x_range))
  }
  chk::chk_numeric(x_range, x_name = "`x_range`")
  chk::chk_length(x_range, 2L, x_name = "`x_range`")
  chk::chk_not_any_na(x_range, x_name = "`x_range`")
  if (!all(is.finite(x_range))) {
    chk::abort_chk("`x_range` must be finite.")
  }
  if (x_range[1] >= x_range[2]) {
    chk::abort_chk("`x_range` must be increasing.")
  }
  invisible(x_range)
}

#' @noRd
chk_x_control <- function(x_control) {
  if (is.null(x_control)) {
    return(invisible(x_control))
  }
  if (
    is.character(x_control) &&
      length(x_control) == 1L &&
      !is.na(x_control) &&
      x_control %in% c("own", "shared")
  ) {
    return(invisible(x_control))
  }
  chk::chk_number(x_control, x_name = "`x_control`")
  if (!is.finite(x_control)) {
    chk::abort_chk("`x_control` must be finite.")
  }
  invisible(x_control)
}

#' Check the type of `x_var` in the generic
#'
#' `NULL` is valid here but not for every method, so the message does not
#' offer it.
#'
#' @param x_var The supplied `x_var`.
#'
#' @return `x_var`, invisibly.
#'
#' @noRd
chk_x_var <- function(x_var) {
  if (!is.null(x_var)) {
    chk::chk_string(x_var)
  }
  invisible(x_var)
}

#' Check that no argument was left in `...`
#'
#' `...` follows `object`, so every other argument must be named in full.
#' A misspelt, abbreviated or unnamed argument lands in `...`, and would
#' otherwise be dropped without a message.
#'
#' @param ... The `...` of a `toxval_predict()` method.
#' @param source The class of the method, for the message.
#'
#' @return `NULL`, invisibly.
#'
#' @noRd
chk_dots_unused <- function(..., source) {
  if (...length() == 0) {
    return(invisible(NULL))
  }
  dot_names <- names(list(...))
  if (is.null(dot_names)) {
    dot_names <- rep("", ...length())
  }
  if (any(dot_names == "")) {
    chk::abort_chk(
      "Arguments after `object` must be named, not passed by position."
    )
  }
  chk::abort_chk(
    "`...` must be unused for a ",
    source,
    ", not ",
    chk::cc(dot_names, conj = " and "),
    "; arguments after `object` must be named in full."
  )
}

#' Check that a method was given the `x_var` it requires
#'
#' @param x_var The supplied `x_var`.
#' @param source The class requiring it, for the message.
#'
#' @return `x_var`, invisibly.
#'
#' @noRd
chk_x_var_supplied <- function(x_var, source) {
  if (is.null(x_var)) {
    chk::abort_chk("`x_var` must be supplied for a ", source, ".")
  }
  invisible(x_var)
}

#' @noRd
chk_var_in_data <- function(var, data, arg) {
  if (!var %in% colnames(data)) {
    chk::abort_chk(
      "`",
      arg,
      "` must name a column of the data in `object`, not ",
      chk::cc(var),
      "."
    )
  }
  invisible(var)
}
