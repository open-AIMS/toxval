#' Estimate the no-effect concentration of a single threshold fit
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
#' including those with a censored threshold. Model sets and grouped, joint
#' or hurdle `bayesnec` fits are not supported.
#'
#' @inheritParams toxval_params
#' @param object A single `brmsfit`, `drc` NEC fit, `bayesnecfit`, or a
#'   [toxval_pred] from one of these fits with a filled `threshold` slot.
#' @param ... Additional prediction arguments, such as `n_boot` for a `drc`
#'   fit or `asymptote` for a `brmsfit`.
#' @param sig_val The NSEC reference probability. The recorded
#'   value of a `bayesnec` fit is used when available, and 0.01 otherwise.
#' @param seed A whole number to seed the `drc` bootstrap, or `NULL`.
#' @return A `toxval` tibble with one row per curve. `metric` is `"nec"`,
#'   `"nsec"` or `"n(s)ec"` according to the share using the parameter;
#'   `direction` is the selected departure direction, and `group` and
#'   `response` identify fitted curves when present. `estimate`, `conf.low`
#'   and `conf.high` are the `prob_vals` quantiles after `xform`.
#'   `nec_share`, `censored` and `excluded` are shares of all realisations.
#'   `sig_val` is the NSEC reference probability, `type` is `"absolute"`,
#'   `pool` is `"none"`, `control` and `reference` describe the response
#'   levels used, and `asymptote` is `NA` for this absolute response metric.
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
  seed = NULL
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
nec.toxval_pred <- function(object, ...) nec_single(object, ...)

#' @rdname nec
#' @export
nec.default <- function(object, ...) {
  if (
    inherits(
      object,
      c(
        "bayesmanecfit",
        "bayesnecgroupfit",
        "bayesnecjointfit",
        "bayesnechurdlefit"
      )
    ) ||
      (is.list(object) &&
        length(object) &&
        all(vapply(object, inherits, logical(1), "drc")))
  ) {
    chk::abort_chk(
      "`nec()` supports a single fit only; model sets and grouped, joint or hurdle bayesnec fits are reserved for N(S)EC."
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
  seed = NULL
) {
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
  rows <- compute_nsec(pred, sig_val = sig_val, type = "absolute")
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
  rows$anchor <- NULL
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
      after <- which(grid > threshold[j] & is.finite(response[j, ]))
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
