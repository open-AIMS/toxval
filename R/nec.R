#' Estimate a no-effect concentration from threshold fits and model sets
#'
#' A threshold fit has a parameter named `nec`, or the fourth parameter of a
#' `drc` mean function of class `NEC`. For each realisation, `nec()` uses that
#' parameter only if the fitted curve equals its control at every grid point up
#' to and including the parameter, within `1e-8 * max(abs(response))`.
#' Otherwise it uses the NSEC of the same curve and reference as [nsec()].
#' The direction is chosen per curve by the majority of realisations' terminal
#' departures after their parameters: increasing if more rise than fall, and
#' decreasing otherwise. A parameter named `nec` must be on the scale of the
#' predictor in the fitted formula and must be constant across concentrations.
#'
#' If the curve stays flat and the threshold exceeds the grid maximum,
#' the estimate is censored at that maximum. A realisation with a non-finite
#' control is excluded even if its parameter is finite. The result has one row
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
#' Grouped, joint and hurdle `bayesnec` fits are not supported.
#'
#' @inheritParams toxval_params
#' @param object A single `brmsfit`, `drc` NEC fit or `bayesnecfit`, a
#'   `bayesmanecfit`, a list of `drc` fits, or a [toxval_pred] from one of
#'   these fits.
#' @param ... Additional prediction arguments, such as `n_boot` for a `drc`
#'   fit or `asymptote` for a `brmsfit`.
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
#'   for this absolute response metric.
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
  if (
    inherits(
      object,
      c("bayesnecgroupfit", "bayesnecjointfit", "bayesnechurdlefit")
    )
  ) {
    chk::abort_chk(
      "Grouped, joint and hurdle bayesnec fits are not supported by `nec()`."
    )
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
  if (
    inherits(
      object,
      c(
        "bayesmanecfit",
        "bayesnecgroupfit",
        "bayesnecjointfit",
        "bayesnechurdlefit"
      )
    )
  ) {
    chk::abort_chk(
      "`nec()` supports a single fit only; model sets and grouped, joint or hurdle bayesnec fits are reserved for N(S)EC."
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
      object$meta$source_class %in%
        c(
          "drc_set",
          "bayesmanecfit",
          "bayesnecgroupfit",
          "bayesnecjointfit",
          "bayesnechurdlefit"
        )
    ) {
      chk::abort_chk(
        "`nec()` supports a single fit only; model sets and grouped, joint or hurdle bayesnec fits are reserved for N(S)EC."
      )
    }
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
    pred <- do.call(toxval_predict, args)
  }
  if (is.null(pred$threshold)) {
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
  share <- numeric(nrow(rows))
  metric <- character(nrow(rows))
  rows$nec_outside <- vector("list", nrow(rows))
  for (i in seq_len(nrow(rows))) {
    curve <- rows$.curve[i]
    response <- pred$curves[[curve]]
    grid <- curve_grid(pred, curve)
    threshold <- pred$threshold[[curve]]
    control <- rows$control[[i]]
    flat <- vapply(
      seq_along(threshold),
      function(j) {
        y <- response[j, ]
        if (
          !is.finite(threshold[j]) ||
            !is.finite(control[j]) ||
            !is.finite(y[1])
        ) {
          return(FALSE)
        }
        checked <- y[grid <= threshold[j]]
        if (any(!is.finite(checked))) {
          return(FALSE)
        }
        tolerance <- 1e-8 * max(abs(y[is.finite(y)]))
        all(abs(checked - control[j]) <= tolerance)
      },
      logical(1)
    )
    outside <- flat & threshold > max(grid)
    rows$nec_outside[[i]] <- outside
    share[i] <- mean(flat)
    metric[i] <- if (!any(flat)) {
      "nsec"
    } else if (all(flat[is.finite(control)])) {
      "nec"
    } else {
      "n(s)ec"
    }
    rows$draws[[i]][flat] <- threshold[flat]
    rows$draws[[i]][outside | !is.finite(control)] <- NA_real_
  }
  rows$ecnsec <- NULL
  rows$pool <- "none"
  result <- summarise_metric(
    rows,
    pred,
    metric = "nec",
    prob_vals = prob_vals,
    xform = xform,
    draws = draws
  )
  result$metric <- metric
  result$nec_share <- share
  result <- dplyr::relocate(result, nec_share, .after = "conf.high")
  validate_toxval(result)
  result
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
    any(vapply(pred$threshold, function(value) any(is.nan(value)), logical(1)))
  ) {
    chk::abort_chk(
      "The threshold of a `drc` NEC fit in this set could not be identified by position; use `nsec()`."
    )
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
  share <- numeric(nrow(rows))
  rows$nec_outside <- vector("list", nrow(rows))
  for (i in seq_len(nrow(rows))) {
    curve <- rows$.curve[i]
    response <- pred$curves[[curve]]
    grid <- curve_grid(pred, curve)
    threshold <- pred$threshold[[curve]]
    control <- rows$control[[i]]
    outside <- threshold > max(grid)
    outside[is.na(outside)] <- FALSE
    rows$nec_outside[[i]] <- outside
    flat <- vapply(
      seq_along(threshold),
      function(j) {
        y <- response[j, ]
        if (
          !is.finite(threshold[j]) ||
            !is.finite(control[j]) ||
            !is.finite(y[1]) ||
            outside[j]
        ) {
          return(FALSE)
        }
        checked <- y[grid <= threshold[j]]
        if (any(!is.finite(checked))) {
          return(FALSE)
        }
        tolerance <- 1e-8 * max(abs(y[is.finite(y)]))
        all(abs(checked - control[j]) <= tolerance)
      },
      logical(1)
    )
    share[i] <- mean(flat)
    rows$draws[[i]][flat] <- threshold[flat]
    rows$draws[[i]][outside | !is.finite(control)] <- NA_real_
  }
  rows$ecnsec <- NULL
  rows$pool <- "none"
  result <- summarise_metric(
    rows,
    pred,
    metric = "n(s)ec",
    prob_vals = prob_vals,
    xform = xform,
    draws = draws
  )
  result$metric <- ifelse(
    share == 1,
    "nec",
    ifelse(share == 0, "nsec", "n(s)ec")
  )
  result$nec_share <- share
  result <- dplyr::relocate(result, nec_share, .after = "conf.high")
  validate_toxval(result)
  result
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
