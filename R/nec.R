#' Estimate a no-effect concentration from threshold fits and model sets
#'
#' A threshold fit has a parameter named `nec`, or the fourth parameter of a
#' `drc` mean function of class `NEC`. For each realisation, `nec()` uses that
#' parameter only if the curve is flat from the lowest fitted predictor
#' value up to and including the threshold. At each grid point in this
#' interval the response must equal the response at the start of the
#' interval within `1e-8 * max(abs(response))`. Otherwise `nec()` uses the
#' NSEC of the same curve and reference as [nsec()]. For a decreasing
#' transformation in `crf()`, the flatness check starts at the highest
#' recorded concentration and includes all concentrations at or above
#' the recorded threshold.
#' The direction is chosen per curve by the majority of realisations' terminal
#' departures after their parameters: increasing if more rise than fall, and
#' decreasing otherwise. A parameter named `nec` must be on the scale of the
#' predictor in the fitted formula and must be constant across concentrations.
#'
#' If the curve stays flat and the threshold exceeds the grid maximum,
#' the estimate is censored at that maximum. When numerical inversion of
#' the predictor is limited to the grid, a threshold below the grid is
#' censored at the minimum. With a decreasing transformation
#' a threshold at or beyond either grid endpoint is censored at that end.
#' A realisation with a non-finite control is excluded even if its parameter
#' is finite. A realisation that
#' needs an NSEC is excluded if its reference is undefined. A threshold
#' estimate does not require an NSEC reference. The result has one row
#' per observed level. Levels are not pooled.
#'
#' The included realisations determine `metric`. It is `"nec"` if all use
#' the threshold, `"nsec"` if none do and `"n(s)ec"` for a mixture.
#' `nec_share` is the proportion of all realisations that use the threshold,
#' including those with a censored threshold.
#'
#' For a `bayesmanecfit` or a list of `drc` fits, each selected equation's
#' realisation uses its threshold where the curve is flat up to it, and its
#' NSEC otherwise. Equations without a threshold always use their NSEC.
#' These NSECs use `anchor = "component"`, the control of each equation.
#' `anchor = "model"` is refused because the N(S)EC is defined under the
#' component anchor. The default NSEC for a list of `drc` fits instead uses
#' the model anchor, so its value can differ from the N(S)EC.
#' The direction of a set is selected across all its realisations: each
#' threshold equation contributes its terminal departure after its parameter,
#' and each other equation contributes its terminal departure from control.
#' Model sets with predictions for individual observed levels are not
#' supported.
#'
#' For a grouped `bayesnec` fit, each level uses its own fitted equation or
#' model set. For a joint refit, the threshold is the `nec` parameter for
#' that level. Both methods return one row per curve, including each observed
#' level within a group. A two-part fit at a grouped level follows the
#' same rule as a single two-part fit. A level fitted to one smooth equation
#' has an `NA` estimate and is named in a message. For that row, `metric = "nec"`
#' identifies the requested metric and `nec_share` is `NA`. If all levels
#' have a single smooth equation, use [nsec()]. The `no_effect` option of
#' `bayesnec::nec()` for joint refits is unavailable here.
#'
#' For a single two-part fit, the threshold is the smaller of the two
#' blocks' thresholds on the fitted predictor scale. A decreasing predictor
#' transformation makes this the larger recorded concentration. If only one
#' block has a threshold, or the combined curve departs from control before
#' the threshold, the estimate is the NSEC of the combined curve. Unlike
#' `bayesnec::nec()`, `nec()` accepts a smooth response block when the zero
#' block has a threshold. Use `dpar = "mu"` for the response or `dpar = "hu"`
#' or `"zi"` for the probability of a non-zero response. If neither block has
#' a threshold, or if the selected block has none, use [nsec()].
#'
#' For a hurdle pair, `which = "growth"` and `which = "survival"` each
#' select one component. A smooth component contributes its NSEC. A
#' survival model set with observed levels is unsupported even for growth
#' alone because survival determines the grid for both components. The
#' default, `which = "combined"`, pairs the draws in order up to the length
#' of the shorter posterior, separately at each observed level. It takes
#' the smaller component estimate on the fitted scale. On that scale, a
#' finite estimate takes precedence over a draw censored above the grid,
#' and a draw censored below the grid takes precedence over either.
#' The minimum is approximate if either component uses an NSEC. For the
#' NSEC of the product curve use [nsec()]. A prediction of the product
#' alone cannot supply the component estimates, so call `nec()` on the
#' hurdle fit itself.
#'
#' `bayesnec::nec()` labels a hurdle pair by the component equations.
#' Here `metric` and `nec_share` depend on the estimates selected in each
#' draw. A minimum equal to a threshold counts as a threshold. The flatness
#' check also applies to hormesis equations, for which `bayesnec::nec()`
#' uses the NSEC. When `bayesnec::nec()` returns stored NSECs, their grid
#' has the resolution used at fitting, by default 1000 points. Here `nec()`
#' computes NSECs on a grid of `resolution` points, by default 500.
#'
#' @inheritParams toxval_params
#' @param object A single `brmsfit`, `drc` NEC fit or `bayesnecfit`, a
#'   `bayesmanecfit`, a grouped, joint or hurdle `bayesnec` fit, a list of
#'   `drc` fits, or a [toxval_pred] from one of
#'   these fits.
#' @param ... Additional prediction arguments, such as `n_boot` for a `drc`
#'   fit, `asymptote` for a `brmsfit`, `which` for a hurdle pair or `dpar` for
#'   a two-part fit.
#' @param sig_val The NSEC reference probability. The recorded
#'   value of a `bayesnec` fit is used when available, and 0.01 otherwise.
#' @param seed A whole number to seed the `drc` bootstrap, or `NULL`.
#' @param anchor Only `"component"` is accepted. The default uses it.
#'   For a single fit the component is the fit itself; for a model set each
#'   selected equation supplies its own control. `"model"` is refused.
#' @return A `toxval` tibble with one row per curve. `metric` is `"nec"`,
#'   `"nsec"` or `"n(s)ec"` according to which included realisations use the
#'   parameter;
#'   `direction` is the selected departure direction, and `group` and
#'   `response` identify fitted curves when present. `estimate`, `conf.low`
#'   and `conf.high` are the `prob_vals` quantiles after `xform`.
#'   `nec_share`, `censored` and `excluded` are shares of all realisations.
#'   `sig_val` is the NSEC reference probability, `type` is `"absolute"`,
#'   `anchor` is `"component"` and `pool` is `"none"`. `control` and
#'   `reference` describe the response levels used, and `asymptote` is `NA`
#'   for this absolute response metric. For a combined hurdle estimate,
#'   `control` summarises the products of the paired controls and `reference`
#'   is `NA` because each component has its own reference.
#'   With `draws = TRUE`, the `draws` column contains each value in
#'   `value.draw` and its aligned index in `.draw`.
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' x <- rep(seq(0, 4, length.out = 9), each = 3)
#' y <- 0.9 * exp(-0.6 * pmax(x - 1.5, 0)) + 0.01 * sin(seq_along(x))
#' fit <- drc::drm(y ~ x, fct = drc::NEC.3())
#' nec(fit, seed = 42)
#' }
#' @examplesIf requireNamespace("brms", quietly = TRUE)
#' \dontrun{
#' x <- rep(seq(0, 3, length.out = 6), each = 3)
#' y <- exp(-pmax(x - 1, 0))
#' form <- brms::bf(y ~ exp(-exp(beta) * (x - nec) * step(x - nec)),
#'   beta + nec ~ 1, nl = TRUE)
#' fit <- brms::brm(form, data = data.frame(x, y))
#' nec(fit, x_var = "x")
#' }
#' @examplesIf requireNamespace("bayesnec", quietly = TRUE)
#' \dontrun{
#' fit <- bayesnec::bnec(y ~ bayesnec::crf(x, "nec3param"),
#'   data = bayesnec::nec_data)
#' nec(fit)
#' }
#' @export
nec <- function(
  object,
  ...,
  sig_val = NULL,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  draws = FALSE,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity,
  seed = NULL,
  anchor = NULL
) {
  UseMethod("nec")
}

#' @rdname nec
#' @export
nec.brmsfit <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.drc <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.bayesnecfit <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.bayesmanecfit <- function(object, ...) nec_set(object, ...)

#' @rdname nec
#' @export
nec.bayesnecgroupfit <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.bayesnecjointfit <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.bayesnechurdlefit <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.toxval_pred <- function(object, ...) {
  if (object$meta$source_class %in% c("bayesmanecfit", "drc_set")) {
    nec_set(object, ...)
  } else {
    nec_single(object, ...)
  }
}

#' @rdname nec
#' @export
nec.default <- function(object, ...) {
  if (
    is.list(object) &&
      length(object) &&
      all(vapply(object, inherits, logical(1), "drc"))
  ) {
    return(nec_set(object, ...))
  }
  chk::abort_chk(
    "This fit has no supported threshold constant across concentrations; use `nsec()`."
  )
}

#' Compute the threshold or NSEC on aligned curves
#' @param object A supported fit or prediction object.
#' @inheritParams toxval_params
#' @param sig_val The NSEC reference probability.
#' @param seed Bootstrap seed for a drc fit.
#' @return A `toxval` tibble.
#' @noRd
nec_single <- function(
  object,
  ...,
  sig_val = NULL,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  draws = FALSE,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity,
  seed = NULL,
  anchor = NULL
) {
  if (!is.null(anchor) && !identical(anchor, "component")) {
    chk::abort_chk(
      "The no-effect estimate uses the component anchor; use `anchor = 'component'`."
    )
  }
  if (inherits(object, "drc") && !inherits(object$fct, "NEC")) {
    chk::abort_chk(
      "This `drc` fit has no NEC threshold parameter `e`; use `nsec()`."
    )
  }
  if (
    inherits(object, "brmsfit") &&
      brms::is.mvbrmsformula(object$formula) &&
      any(vapply(
        object$formula$forms,
        function(form) {
          "nec" %in% names(form$pforms)
        },
        logical(1)
      ))
  ) {
    chk::abort_chk("Multivariate threshold fits are not supported by `nec()`.")
  }
  if (!inherits(object, c("drc", "toxval_pred")) && !is.null(seed)) {
    chk::abort_chk("`seed` applies only to a `drc` fit.")
  }
  if (inherits(object, "toxval_pred")) {
    if (
      !missing(x_var) ||
        !missing(group_var) ||
        !missing(resolution) ||
        !missing(x_range) ||
        !missing(x_control) ||
        !missing(extrapolate) ||
        !missing(seed) ||
        ...length()
    ) {
      chk::abort_chk(
        "`object` is a `toxval_pred` whose grid is already built; supply prediction arguments to `toxval_predict()`."
      )
    }
    pred <- object
  } else {
    args <- list(
      object = object,
      x_var = x_var,
      group_var = group_var,
      resolution = resolution,
      x_range = x_range,
      x_control = x_control,
      extrapolate = extrapolate,
      ...
    )
    if (inherits(object, "drc")) {
      args$seed <- seed
    }
    if (inherits(object, "bayesnechurdlefit")) {
      args$which <- match.arg(args$which, c("combined", "growth", "survival"))
      if (args$which == "combined") {
        return(nec_hurdle(args, sig_val, prob_vals, xform, draws))
      }
    }
    pred <- do.call(toxval_predict, args)
  }
  if (
    identical(pred$meta$source_class, "bayesnechurdlefit") &&
      identical(pred$meta$component, "combined")
  ) {
    chk::abort_chk(
      "A combined hurdle prediction contains only the product. Call `nec()` on the fit or on a prediction made with `which = 'growth'` or `which = 'survival'`."
    )
  }
  if (pred$meta$source_class %in% c("bayesnecgroupfit", "bayesnecjointfit")) {
    return(nec_levels(pred, sig_val, prob_vals, xform, draws))
  }
  if (is.null(pred$threshold)) {
    if (
      inherits(object, "toxval_pred") &&
        (identical(pred$meta$source_class, "bayesnechurdlefit") ||
          (identical(pred$meta$source_class, "bayesnecfit") &&
            (any(pred$meta$family %in% bnec_two_part_families()) ||
              any(pred$meta$component %in% c("hu", "zi")))))
    ) {
      chk::abort_chk(
        "This prediction has no supported threshold constant across concentrations; use `nsec()`. For an older prediction, recreate the prediction with `toxval_predict()`."
      )
    }
    if (
      identical(pred$meta$source_class, "brmsfit") &&
        "response" %in% names(pred$keys)
    ) {
      chk::abort_chk("Multivariate fits are not supported by `nec()`.")
    }
    if (identical(pred$meta$source_class, "drc")) {
      chk::abort_chk(
        "The threshold of this `drc` NEC fit could not be identified by position; use `nsec()`."
      )
    }
    chk::abort_chk(
      "This fit has no supported threshold constant across concentrations; use `nsec()`."
    )
  }
  summarise_nec(pred, sig_val, prob_vals, xform, draws)
}

#' Compute the no-effect mixture of a model set
#' @param object A bayesmanecfit, a list of drc fits or its prediction.
#' @inheritParams toxval_params
#' @param sig_val The NSEC reference probability.
#' @param seed Bootstrap seed for a drc set.
#' @param anchor The component anchor, or NULL for that default.
#' @return A toxval tibble.
#' @noRd
nec_set <- function(
  object,
  ...,
  sig_val = NULL,
  x_var = NULL,
  group_var = NULL,
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  draws = FALSE,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity,
  seed = NULL,
  anchor = NULL
) {
  if (!is.null(anchor) && !identical(anchor, "component")) {
    chk::abort_chk(
      "The N(S)EC is defined under the component anchor; use `anchor = 'component'`."
    )
  }
  if (inherits(object, "toxval_pred")) {
    if (
      !missing(x_var) ||
        !missing(group_var) ||
        !missing(resolution) ||
        !missing(x_range) ||
        !missing(x_control) ||
        !missing(extrapolate) ||
        !missing(seed) ||
        ...length()
    ) {
      chk::abort_chk(
        "`object` is a `toxval_pred` whose grid is already built; supply prediction arguments to `toxval_predict()`."
      )
    }
    pred <- object
  } else {
    if (inherits(object, "bayesmanecfit") && !is.null(seed)) {
      chk::abort_chk("`seed` applies only to a set of `drc` fits.")
    }
    args <- list(
      object = object,
      x_var = x_var,
      group_var = group_var,
      resolution = resolution,
      x_range = x_range,
      x_control = x_control,
      extrapolate = extrapolate,
      ...
    )
    if (is.list(object) && !inherits(object, "bayesmanecfit")) {
      args$seed <- seed
    }
    pred <- do.call(toxval_predict, args)
  }
  if (!pred$meta$source_class %in% c("bayesmanecfit", "drc_set")) {
    chk::abort_chk("`object` must be a bayesnec or drc model set.")
  }
  if (
    isTRUE(pred$meta$observed_levels) || !is.null(pred$meta$population_group)
  ) {
    chk::abort_chk(
      "Observed-level bayesnec model sets are not supported by `nec()`."
    )
  }
  if (is.null(pred$meta$draw_model) || is.null(pred$meta$model_control)) {
    chk::abort_chk(
      "`object` needs aligned model indices and component controls."
    )
  }
  if (is.null(pred$threshold)) {
    chk::abort_chk(
      "`object` needs an aligned `threshold` slot for the model set."
    )
  }
  if (
    identical(pred$meta$source_class, "drc_set") &&
      any(vapply(
        pred$threshold,
        function(value) any(is.nan(value)),
        logical(1)
      ))
  ) {
    chk::abort_chk(
      "The threshold of a `drc` NEC fit in this set could not be identified by position; use `nsec()`."
    )
  }
  summarise_nec(pred, sig_val, prob_vals, xform, draws)
}

#' Select one direction per curve and substitute eligible thresholds
#' @param pred A prediction with aligned thresholds.
#' @inheritParams nec
#' @return One row per curve with estimates and threshold flags per draw.
#' @noRd
nec_rows <- function(pred, sig_val) {
  if (
    isTRUE(pred$meta$nec_observed_set) ||
      (!is.null(pred$meta$nec_set) && isTRUE(pred$meta$observed_levels))
  ) {
    chk::abort_chk(
      "Observed-level bayesnec model sets are not supported by `nec()`."
    )
  }
  # Copy the equation controls here so that nsec() and ecx() on a hurdle
  # component prediction keep their original references.
  if (!is.null(pred$meta$nec_set)) {
    pred$meta$draw_model <- pred$meta$nec_set$draw_model
    pred$meta$model_control <- pred$meta$nec_set$model_control
  }
  if (is.null(sig_val)) {
    sig_val <- pred$meta$sig_val
  }
  if (is.null(sig_val)) {
    sig_val <- 0.01
  }
  rows <- compute_nsec(
    pred,
    sig_val = sig_val,
    type = "absolute",
    anchor = "component"
  )
  rows$.curve <- metric_curve_indices(rows, pred$keys)
  selected <- vapply(
    seq_along(pred$curves),
    function(curve) {
      nec_departure_direction(pred, curve)
    },
    character(1)
  )
  rows <- rows[rows$direction == selected[rows$.curve], , drop = FALSE]
  rows$ecnsec <- NULL
  rows$pool <- "none"
  nec_use_threshold(rows, pred)
}

#' Summarise the selected direction for each curve of a fit or model set
#' @param pred A prediction with aligned thresholds.
#' @param rows Selected rows from `nec_rows()` or paired hurdle estimates.
#' @inheritParams nec
#' @return A `toxval` tibble with the metric and threshold share per curve.
#' @noRd
summarise_nec <- function(
  pred,
  sig_val,
  prob_vals,
  xform,
  draws,
  rows = nec_rows(pred, sig_val)
) {
  result <- summarise_metric(
    rows,
    pred,
    metric = "nec",
    prob_vals = prob_vals,
    xform = xform,
    draws = draws
  )
  result$metric <- vapply(
    rows$threshold_used,
    function(used) {
      if (!any(used, na.rm = TRUE)) {
        "nsec"
      } else if (all(used, na.rm = TRUE)) {
        "nec"
      } else {
        "n(s)ec"
      }
    },
    character(1)
  )
  result$nec_share <- vapply(
    rows$threshold_used,
    function(used) mean(used %in% TRUE),
    numeric(1)
  )
  result <- dplyr::relocate(result, "nec_share", .after = "conf.high")
  validate_toxval(result)
  result
}

#' Substitute thresholds where each curve is flat on the fitted scale
#'
#' Excluded draws count in the denominator of `nec_share` but do not
#' determine the metric. A censored threshold needs no NSEC reference.
#' @param rows Selected NSEC rows with their curve indices in `.curve`.
#' @param pred The prediction used to calculate `rows`.
#' @return The rows with updated draws, threshold flags and censoring bounds.
#' @noRd
nec_use_threshold <- function(rows, pred) {
  rows$threshold_used <- vector("list", nrow(rows))
  rows$nec_outside <- rows$nec_below <- vector("list", nrow(rows))
  for (i in seq_len(nrow(rows))) {
    curve <- rows$.curve[i]
    response <- pred$curves[[curve]]
    grid <- curve_grid(pred, curve)
    threshold <- pred$threshold[[curve]]
    control <- rows$control[[i]]
    axis <- attr(grid, "fitted_axis")
    reversed <- isTRUE(axis$reversed)
    bounded_inverse <- reversed || is.list(axis$inverse)
    flat <- vapply(
      seq_along(threshold),
      function(j) {
        y <- response[j, ]
        if (
          is.na(threshold[j]) ||
            (!bounded_inverse && is.infinite(threshold[j])) ||
            !is.finite(control[j]) ||
            !is.finite(y[1])
        ) {
          return(FALSE)
        }
        checked <- if (reversed) {
          y[grid >= threshold[j]]
        } else {
          y[grid <= threshold[j]]
        }
        plateau <- if (reversed) y[length(y)] else control[j]
        if (any(!is.finite(checked))) {
          return(FALSE)
        }
        tolerance <- 1e-8 * max(abs(y[is.finite(y)]))
        is.finite(plateau) && all(abs(checked - plateau) <= tolerance)
      },
      logical(1)
    )
    below <- flat & (threshold == -Inf | (reversed & threshold <= min(grid)))
    rows$nec_below[[i]] <- below
    outside <- below |
      (flat & if (reversed) threshold >= max(grid) else threshold > max(grid))
    rows$nec_outside[[i]] <- outside
    rows$threshold_used[[i]] <- ifelse(
      flat | (is.finite(control) & !is.na(rows$reference[[i]])),
      flat,
      NA
    )
    rows$draws[[i]][flat] <- threshold[flat]
    rows$draws[[i]][outside | !is.finite(control)] <- NA_real_
  }
  rows
}

#' Select the NSEC direction from terminal departures after the threshold
#' @param pred A threshold prediction.
#' @param curve The curve index.
#' @return One of `"increasing"` or `"decreasing"`.
#' @noRd
nec_departure_direction <- function(pred, curve) {
  response <- pred$curves[[curve]]
  grid <- curve_grid(pred, curve)
  threshold <- pred$threshold[[curve]]
  control <- if (is.null(pred$control)) {
    response[, 1]
  } else {
    pred$control[[curve]]
  }
  departure <- vapply(
    seq_along(threshold),
    function(j) {
      after <- if (is.finite(threshold[j])) {
        which(grid > threshold[j] & is.finite(response[j, ]))
      } else {
        which(is.finite(response[j, ]))
      }
      if (!length(after) || !is.finite(control[j])) {
        return(0)
      }
      delta <- response[j, utils::tail(after, 1)] - control[j]
      tolerance <- 1e-8 * max(abs(response[j, is.finite(response[j, ])]))
      if (!is.finite(delta) || abs(delta) <= tolerance) 0 else sign(delta)
    },
    numeric(1)
  )
  if (sum(departure > 0) > sum(departure < 0)) "increasing" else "decreasing"
}

#' Estimate grouped or joint curves without pooling levels
#'
#' Reconstruct complete level posteriors before computing references when
#' the aligned prediction has truncated the longer posteriors.
#' @param pred A grouped or joint prediction.
#' @inheritParams nec
#' @return A `toxval` tibble with missing estimates for single smooth levels.
#' @noRd
nec_levels <- function(pred, sig_val, prob_vals, xform, draws) {
  if (is.null(pred$threshold)) {
    chk::abort_chk(
      "This prediction lacks threshold information for the levels. Recreate the prediction with `toxval_predict()`."
    )
  }
  missing <- vapply(
    seq_along(pred$curves),
    function(i) {
      models <- curve_draw_model(pred$meta, i)
      set <- any(models != "single")
      if (set && isTRUE(pred$meta$observed_levels)) {
        chk::abort_chk(
          "Observed-level bayesnec model sets are not supported by `nec()`."
        )
      }
      if (!is.null(pred$meta$smooth_levels)) {
        return(pred$meta$smooth_levels[i])
      }
      !set && all(is.na(pred$threshold[[i]]))
    },
    logical(1)
  )
  if (all(missing)) {
    chk::abort_chk(
      "Every level is fitted to one smooth equation, which has no `nec` parameter; use `nsec()`."
    )
  }
  if (any(missing)) {
    message(
      "No NEC for smooth levels ",
      paste(pred$keys$group[missing], collapse = ", "),
      ". Returning NA."
    )
  }
  if (length(sig_val) > 1 && length(sig_val) != length(pred$curves)) {
    chk::abort_chk("`sig_val` must give one value per curve.")
  }
  if (is.null(pred$meta$full_parts)) {
    rows <- nec_rows(pred, sig_val)
  } else {
    # The common draw count is for contrasts. Each level needs its full
    # control distribution and all its threshold draws here.
    rows <- dplyr::bind_rows(lapply(pred$meta$full_parts, function(packed) {
      part <- unpack_bnec_part(packed, pred)
      indices <- packed$indices
      if (is.null(part$threshold)) {
        part$threshold <- rep(
          list(rep(NA_real_, part$meta$n_realisation)),
          length(indices)
        )
      }
      sig <- if (length(sig_val) > 1) sig_val[indices] else sig_val
      level <- nec_rows(part, sig)
      level$.curve <- indices
      level$group <- pred$keys$group[indices]
      level$reference <- as.list(level$reference)
      level
    }))
  }
  result <- summarise_nec(
    pred,
    sig_val,
    prob_vals,
    xform,
    draws,
    rows[!missing, ]
  )
  if (!is.null(pred$meta$full_parts)) {
    # The aligned count describes only the shortest posterior.
    attr(result, "settings")$draw_range <- range(lengths(rows$draws))
  }
  if (!any(missing)) {
    return(result)
  }
  result <- result[match(seq_along(missing), which(!missing)), ]
  result$group <- pred$keys$group
  result$direction <- rows$direction
  result$metric[missing] <- "nec"
  result$sig_val <- rows$sig_val
  result$pool <- rows$pool
  result$anchor <- rows$anchor
  result$type <- rows$type
  if (draws) {
    for (i in which(missing)) {
      result$draws[[i]] <- tibble::tibble(
        .draw = seq_along(rows$draws[[i]]),
        value.draw = NA_real_
      )
    }
  }
  validate_toxval(result)
  result
}

#' Combine hurdle component estimates within each observed level
#'
#' Pair draws by position up to the shorter posterior. Apply `xform`
#' only after taking the minimum on the fitted predictor scale.
#' @param args Prediction arguments including the original hurdle fit.
#' @inheritParams nec
#' @return A `toxval` tibble of paired minima.
#' @noRd
nec_hurdle <- function(args, sig_val, prob_vals, xform, draws) {
  component <- function(which) {
    args$which <- which
    do.call(toxval_predict, args)
  }
  growth <- component("growth")
  # Both predictions use the survival grid and report the same exclusions.
  survival <- suppressMessages(component("survival"))
  g <- nec_rows(growth, sig_val)
  s <- nec_rows(survival, sig_val)
  n <- min(growth$meta$n_realisation, survival$meta$n_realisation)
  idx <- seq_len(n)
  rows <- g
  approximate <- FALSE
  for (i in seq_len(nrow(rows))) {
    grid <- curve_grid(growth, i)
    # Place draws at control or beyond the grid before comparing them.
    # Apply the caller's transformation only after selecting the minimum.
    values <- function(part) {
      summarise_row(
        part[i, ],
        min(grid),
        max(grid),
        prob_vals,
        identity,
        Inf
      )$draws$value.draw[idx]
    }
    gu <- g$threshold_used[[i]][idx]
    su <- s$threshold_used[[i]][idx]
    approximate <- approximate || any(gu %in% FALSE | su %in% FALSE)
    pair <- nec_pair(
      values(g),
      values(s),
      gu,
      su,
      isTRUE(attr(grid, "fitted_axis")$reversed)
    )
    rows$nec_outside[[i]] <- is.infinite(pair$value)
    rows$nec_below[[i]] <- pair$value %in% -Inf
    pair$value[rows$nec_outside[[i]]] <- NA_real_
    rows$draws[[i]] <- pair$value
    rows$threshold_used[[i]] <- pair$used
    rows$control[[i]] <- g$control[[i]][idx] * s$control[[i]][idx]
    rows$asymptote[[i]] <- rep(NA_real_, n)
    # The two component references do not define a product reference.
    rows$reference[[i]] <- NA_real_
    rows$first_change_away[[i]] <- rows$on_no_effect_side[[i]] <- rep(FALSE, n)
  }
  if (approximate) {
    message(
      "At least one component uses an NSEC, so the combined value is approximate."
    )
  }
  growth$meta$n_realisation <- n
  summarise_nec(growth, sig_val, prob_vals, xform, draws, rows)
}

#' Select the smaller fitted concentration from each pair of draws
#' @param g,s Growth and survival estimates on the recorded scale. Signed
#'   infinities denote censoring and `NA` denotes exclusion.
#' @param gu,su Logical flags for draws that used a threshold in each part.
#' @param reversed Whether increasing recorded values decrease the predictor.
#' @return A list of selected values and flags. A tie with a threshold counts
#'   as a threshold.
#' @noRd
nec_pair <- function(g, s, gu, su, reversed) {
  value <- if (reversed) pmax(g, s) else pmin(g, s)
  used <- (value == g & gu) | (value == s & su)
  used[is.na(value)] <- NA
  list(value = value, used = used)
}
