#' Estimate ECx values from a fitted model
#'
#' Estimates the concentration at which the fitted response changes by a given
#' proportion from the control, in the requested direction or directions, for
#' a fitted concentration-response model.
#'
#' @details
#' The model is evaluated over a grid of concentrations once per realisation,
#' by [toxval_predict()]: once per posterior draw for a Bayesian fit, and once
#' per parametric bootstrap replicate for a frequentist one. The ECx is found
#' for each realisation and the realisations are summarised by `prob_vals`.
#' For an inline-transformed `bayesnec` predictor, the grid is even on the
#' fitted scale and each crossing is interpolated there, then returned on the
#' recorded scale before `xform` is applied.
#' A list of `drc` fits to the same data gives a model average whose
#' bootstrap realisations are allocated by AIC weight; see [toxval_predict()].
#' With `group_var`, `pool = "none"` keeps one row per fitted group.
#' `"mixture"` selects one fitted group's ECx at each posterior draw or
#' bootstrap replicate, using the same draw number across all group curves.
#' The selection follows each group's observation count. It estimates the ECx
#' of a group drawn from those fitted and includes variation between groups.
#' For a single fit, this combines its groups, not model equations. A list of
#' `drc` fits is model averaged before its groups are pooled.
#' In a `bayesnecgroupfit`, levels fitted separately are paired by draw index
#' for `"mean_estimate"`. If their posterior lengths differ, `"mixture"`
#' samples from the full posterior of each level.
#' A spanning group-level term gives one curve per observed level. These
#' levels use `"mixture"` by default, and `pool = "none"` reports each level.
#' A population-level `group_var` mixes the observed levels within each group;
#' its default `pool = "none"` returns one row per population group. Another
#' `pool` then combines those group mixtures.
#' `"mean_estimate"` takes the observation-weighted mean of the groups' ECx
#' values within each realisation, after `xform`, and estimates the average
#' ECx. If any group is censored, that realisation is censored.
#' `"mean_curve"` averages the group curves on the response scale, including their controls
#' and, for `type = "relative"`, their asymptotes, before finding the ECx.
#' For a fit with observed levels, each level is predicted on the common grid.
#' For a supplied `toxval_pred` with differing grids, curves are interpolated
#' onto their overlap.
#' It estimates the ECx of the average curve. Each method uses the original
#' grid for a `"range"` span and searches to `extrapolate` when supplied.
#'
#' Each realisation is searched for both a decreasing and an increasing
#' crossing. Each direction named in `direction` is a row of the result, and a
#' direction in which no realisation crosses is returned with `NA` estimates.
#'
#' `type` names what `proportion` is taken of, from the control, the predicted
#' response at the control concentration, by default the control recorded at
#' fitting for a `bayesnec` fit, if present, and otherwise the lowest
#' concentration in the data (see [toxval_predict()]):
#'
#' - `"absolute"` (the default): decreasing, the control down to 0; increasing,
#'   the control up to 1 for a response on the proportion scale, and otherwise
#'   up to twice the control.
#' - `"relative_deviation"`: the control is the span in both directions,
#'   whatever the response family. The increasing reference is the control
#'   multiplied by `1 + proportion`. Use this for a binomial or beta-binomial
#'   fit whose trials are a normalising total, such as a gene's total count.
#'   The two types differ only for a response on the proportion scale; for any
#'   other response, they are identical. Use `"absolute"` when trials are a
#'   ceiling on the response, such as the number of larvae offered. If a
#'   relative-deviation reference exceeds 1 on the proportion scale, such a
#'   realisation is censored.
#' - `"relative"`: the control to the lower (decreasing) or upper (increasing)
#'   limit of the expected-response curve. It is
#'   available where the fit supplies the asymptote: from the limits of a `drc`
#'   fit, for a `brmsfit` from the parameters named by `asymptote`, and for a
#'   `bayesnec` fit from its `bot` parameter or the bound of its response
#'   (0 for an equation without `bot`, 1 for a proportion). Each limit is on
#'   the expected-response scale: for zero-inflated counts it is `1 - zi`
#'   times the limit of `mu`, where `zi` is the extra-zero probability and
#'   `mu` is the underlying mean. See
#'   [toxval_predict()]. An asymptote outside the observed responses is an
#'   extrapolation, and `relative` inherits its uncertainty. Before toxval
#'   2.0.0 `"relative"` meant what is now `"range"`. The first call to
#'   `ecx()` or `nsec()` with `"relative"` in an R session warns of this change.
#' - `"range"`: the control to the lowest (decreasing) or highest (increasing)
#'   response the curve predicts.
#' - `"direct"`: no proportion; the ECx is where the curve crosses the response
#'   value supplied as `reference`.
#'
#' A realisation that does not reach the reference within the evaluated range
#' ranks above the highest concentration, and an interval limit that falls
#' among such realisations is reported as the highest concentration, with a
#' warning. When any realisation is censored, the reported quantiles are
#' observed order statistics. Under `"range"` this includes a realisation that
#' never falls below, or rises above, its control. Under `"absolute"`,
#' `"relative_deviation"` and `"relative"`, a realisation with nothing to
#' take the proportion of, such as a control at or below 0 or a missing
#' asymptote, is excluded from the summary. The `censored` and `excluded`
#' columns give the share of all realisations in each row. A warning names
#' `censored` when a reported quantile is censored, and names `excluded` when
#' some realisations are excluded. A direction with all realisations excluded
#' does not warn when the other returned direction of the same curve and
#' proportion is not wholly excluded, even if it has no crossing within the
#' evaluated range. When it is the only requested direction, it warns.
#' A row with no reported quantile does not warn for censoring even if its
#' `censored` share is positive.
#' `extrapolate` extends a fitted model's search beyond the original grid;
#' an unresolved realisation remains censored at the supplied upper limit.
#' For `type = "range"`, the response span is taken over the original grid.
#'
#' @section Fits from bayesnec:
#' `ecx()` also accepts `bayesnecfit` and `bayesmanecfit` objects from
#' `bayesnec::bnec()`, a `bayesnecgroupfit` from `bnec_group()`, a
#' `bayesnecjointfit` from `bnec_joint()` on that grouped fit, and a
#' `bayesnechurdlefit` from `bnec_hurdle()`. A grouped fit has a separate
#' posterior for each level; a joint fit aligns the levels within one posterior.
#' A hurdle fit uses the combined expected response per unit exposed by
#' default. `which = "growth"` or `"survival"` selects one of its components.
#' A joint refit of a hurdle pair is a two-part `bayesnecfit`; `dpar = "mu"`
#' selects the positive response. Survival uses `dpar = "hu"` for a hurdle
#' family and `dpar = "zi"` for a zero-inflated family.
#' A fit is predicted again on the common grid for `pool = "mean_curve"`;
#' a stored [toxval_pred] is interpolated to it, so values can differ slightly.
#' `bayesnec` has its own
#' `ecx()`, and when both packages are loaded with `library()`, the one loaded
#' last is used. Call `toxval::ecx()` to make sure this function runs.
#' Under matching options, both functions search the same grid for an
#' inline-transformed predictor, although their numerical root calculations
#' may differ within the root-finding tolerance.
#'
#' @inheritParams toxval_params
#' @param proportion A numeric vector of effects, as proportions of the span
#'   named by `type`; 0.1 is the EC10. Each value gives its own rows. Not
#'   supplied under `type = "direct"`.
#' @param type One or more distinct values from `"absolute"`,
#'   `"relative_deviation"`, `"relative"`, `"range"` and `"direct"`.
#'   Each value gives its own rows, in the order
#'   supplied. `"direct"` must be supplied alone. See Details.
#' @param reference A number, the response value whose crossing is sought under
#'   `type = "direct"`. Supplied only under `"direct"`.
#' @param ecx_val `r lifecycle::badge("deprecated")` Use `proportion`, or
#'   `reference` under `type = "direct"`.
#'
#' @return A `toxval` tibble with one row per curve, type, proportion and
#'   requested direction, and the columns:
#'
#'   - `metric`: `"ecx"`.
#'   - `direction`: `"decreasing"` or `"increasing"`.
#'   - `group`: a fitted group or observed level, or `"pooled"` when several
#'     are pooled. A pooled one-level group retains its level.
#'   - `response`: the response of a multivariate fit.
#'   - `estimate`, `conf.low`, `conf.high`: the ECx, as the `prob_vals`
#'     quantiles of the realisations, after `xform`.
#'   - `proportion`, `type`: the arguments of the call. `proportion` is `NA`
#'     under `type = "direct"`.
#'   - `pool`: the selected method, `"none"` by default except for observed
#'     levels, which use `"mixture"`.
#'   - `control`: the predicted response at the control concentration, or
#'     `NA` under `type = "direct"`.
#'   - `reference`: the response whose crossing is the ECx.
#'   - `asymptote`: the asymptote the span is measured to, or `NA` unless `type`
#'     is `"relative"`.
#'   - `censored`: the share of realisations assigned `Inf` (or `-Inf` after a
#'     decreasing `xform`) because they do not reach a defined reference in the
#'     evaluated range, or have no span under `"range"`. A realisation placed at
#'     `x_control` is not censored.
#'   - `excluded`: the share of realisations assigned `NA` because their
#'     control is non-finite or their reference is undefined, for example from
#'     a non-positive control or missing asymptote.
#'   - `draws`: where `draws = TRUE`, a tibble per row of `.draw` and
#'     `value.draw`, the ECx of each realisation, after `xform`. A realisation
#'     that does not reach the reference is `Inf`, or `-Inf` where `xform` is
#'     decreasing, and one excluded from the summary is `NA`.
#'
#'   `control`, `reference` and `asymptote` are on the response scale, as the
#'   central `prob_vals` quantile of the realisations. The tibble prints the
#'   model class and the number of realisations above the rows.
#'
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#'
#' # EC10 and EC50, as proportions of the span from the control down to 0
#' ecx(fit, proportion = c(0.1, 0.5), seed = 42)
#'
#' # Return only the decreasing EC10
#' ecx(fit, direction = "decreasing", seed = 42)
#'
#' # EC10 of the span from the control to the lower asymptote
#' ecx(fit, type = "relative", seed = 42)
#'
#' # EC10 under two definitions from the same realisations
#' ecx(fit, type = c("absolute", "relative"), seed = 42)
#'
#' # On this continuous response, relative deviation agrees with absolute
#' ecx(fit, type = "relative_deviation", seed = 42)
#'
#' # EC10 of the span from the control to the lowest predicted response
#' ecx(fit, type = "range", seed = 42)
#'
#' # concentration at which the predicted root length falls to 4
#' ecx(fit, type = "direct", reference = 4, seed = 42)
#'
#' # per-realisation values of each row
#' res <- ecx(fit, draws = TRUE, seed = 42)
#' res$draws[[1]]
#'
#' # one estimate per herbicide
#' fit_group <- drc::drm(
#'   DryMatter ~ Dose,
#'   curveid = Herbicide,
#'   data = drc::S.alba,
#'   fct = drc::LL.4()
#' )
#' ecx(fit_group, group_var = "Herbicide", seed = 42)
#' }
#'
#' @export
ecx <- function(
  object,
  ...,
  proportion = 0.1,
  type = "absolute",
  reference = NULL,
  direction = c("decreasing", "increasing"),
  x_var = NULL,
  group_var = NULL,
  pool = "none",
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  draws = FALSE,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity,
  ecx_val = lifecycle::deprecated(),
  posterior = lifecycle::deprecated(),
  hormesis_def = lifecycle::deprecated(),
  horme = lifecycle::deprecated(),
  by_group = lifecycle::deprecated()
) {
  direction <- chk_direction(direction)
  chk_ecx_types(type)
  pool_missing <- missing(pool)
  pool <- chk_pool(pool)
  # recorded before any argument is reassigned, which `missing()` would miss
  predict_args <- c(
    x_var = !missing(x_var),
    group_var = !missing(group_var),
    resolution = !missing(resolution),
    x_range = !missing(x_range),
    x_control = !missing(x_control),
    extrapolate = !missing(extrapolate),
    ... = ...length() > 0
  )

  # arguments deprecated in 2.0.0
  if (lifecycle::is_present(ecx_val)) {
    if (!missing(proportion) || !is.null(reference)) {
      chk::abort_chk(
        "`ecx_val` must not be supplied with `proportion` or `reference`."
      )
    }
    lifecycle::deprecate_warn(
      "2.0.0",
      "ecx(ecx_val)",
      details = "Use `proportion`, a proportion rather than a percentage, or `reference` under `type = \"direct\"`."
    )
    chk::chk_number(ecx_val)
    if (identical(type, "direct")) {
      reference <- ecx_val
    } else {
      proportion <- ecx_val / 100
    }
  } else if (identical(type, "direct") && !missing(proportion)) {
    chk::abort_chk(
      "`proportion` must not be supplied when `type` is 'direct'; supply the ",
      "response value as `reference`."
    )
  }
  if (lifecycle::is_present(posterior)) {
    lifecycle::deprecate_stop(
      "2.0.0",
      "ecx(posterior)",
      "ecx(draws)",
      details = "The result is now a `toxval` tibble with the realisations in a `draws` list column, not a vector of realisations."
    )
  }
  if (lifecycle::is_present(hormesis_def)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "ecx(hormesis_def)",
      details = "Both directions are returned by default; use `direction` to select one. The argument is ignored."
    )
  }
  if (lifecycle::is_present(horme)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "ecx(horme)",
      details = "Both directions are returned by default; use `direction` to select one. The argument is ignored."
    )
  }
  if (lifecycle::is_present(by_group)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "ecx(by_group)",
      details = "Every level of `group_var` now gives its own estimate, so `by_group` is not needed."
    )
    chk::chk_flag(by_group)
    if (by_group && is_missing_value(group_var)) {
      chk::abort_chk("`group_var` must be supplied when `by_group` is TRUE.")
    }
    if (!by_group && !is_missing_value(group_var)) {
      chk::abort_chk(
        "`by_group = FALSE` with a `group_var` is no longer supported; every ",
        "level of `group_var` now gives its own estimate."
      )
    }
  }
  if (is_missing_value(group_var)) {
    group_var <- NULL
  }
  if (is_missing_value(x_range)) {
    x_range <- NULL
  }
  warn_later <- defer_relative_warning(object)
  if (!warn_later) {
    warn_relative(type)
  }
  if (inherits(object, "toxval_pred")) {
    if (any(predict_args)) {
      chk::abort_chk(
        "`object` is a `toxval_pred`, whose grid is already built, so ",
        paste0("`", names(predict_args)[predict_args], "`", collapse = ", "),
        " must not be supplied."
      )
    }
    pred <- object
  } else {
    pred <- toxval_predict(
      object,
      x_var = x_var,
      group_var = group_var,
      resolution = resolution,
      x_range = x_range,
      x_control = x_control,
      extrapolate = extrapolate,
      ...
    )
  }

  if (
    pool_missing &&
      isTRUE(pred$meta$observed_levels) &&
      is.null(pred$meta$population_group)
  ) {
    pool <- "mixture"
  }

  check_relative_available(pred, type)
  if (warn_later) {
    warn_relative(type)
  }

  if (pool != "none") {
    if (is.null(pred$meta$group_var)) {
      chk::abort_chk(
        if (pred$meta$source_class %in% c("bayesnecfit", "bayesmanecfit")) {
          "`pool` requires observed levels from a spanning group-level term in this `bnec()` fit."
        } else {
          "`group_var` must be supplied when `pool` is not 'none'."
        }
      )
    }
    counts <- pool_group_counts(object, pred)
    if (pool == "mean_curve") {
      if (
        isTRUE(pred$meta$observed_levels) ||
          pred$meta$source_class %in% c("bayesnecgroupfit", "bayesnecjointfit")
      ) {
        pred <- common_mean_prediction(
          object,
          pred,
          x_var,
          group_var,
          resolution,
          extrapolate,
          x_control = x_control,
          ...
        )
      }
      pred <- if (is.null(pred$meta$population_group)) {
        pool_mean_curve(pred, counts)
      } else {
        population_pred <- population_mixture_curves(pred)
        pool_mean_curve(
          population_pred,
          unname(population_pred$meta$group_counts)
        )
      }
    }
  }

  rows <- compute_ecx(
    pred,
    proportion = proportion,
    type = type,
    reference = reference,
    direction = direction
  )
  if (identical(pred$meta$source_class, "bayesnecgroupfit")) {
    rows <- full_bnec_group_rows(
      rows,
      pred,
      pool,
      "ecx",
      list(
        proportion = proportion,
        type = type,
        reference = reference,
        direction = direction
      )
    )
  }
  rows$.curve <- metric_curve_indices(rows, pred$keys)
  rows$pool <- pool
  if (!is.null(pred$meta$population_group)) {
    rows <- pool_population_rows(
      rows,
      pred,
      pool,
      xform,
      metric = "ecx",
      arguments = list(
        proportion = proportion,
        type = type,
        reference = reference,
        direction = direction
      )
    )
  } else if (pool %in% c("mixture", "mean_estimate")) {
    rows <- pool_metric_rows(rows, pred, counts, pool, xform)
  }
  rows <- mark_mean_curve_lower(rows, pred, xform)
  # Remove the other direction after `full_bnec_group_rows()`, which matches
  # rows by position, and before the summary, whose warnings must concern only
  # the returned rows.
  rows <- rows[rows$direction %in% direction, ]
  summarise_metric(
    rows,
    pred,
    metric = "ecx",
    prob_vals = prob_vals,
    xform = xform,
    draws = draws
  )
}

#' Whether an argument is `NULL` or `NA`
#'
#' `group_var = NA` and `x_range = NA`, the defaults before toxval 2.0.0, are
#' treated as `NULL` without a warning.
#'
#' @noRd
is_missing_value <- function(x) {
  is.null(x) || (length(x) == 1 && is.atomic(x) && is.na(x))
}

.relative_warning_state <- new.env(parent = emptyenv())
.relative_warning_state$warned <- FALSE

#' Warn once per session that `relative` has changed meaning
#'
#' `ecx()` and `nsec()` share this flag. `warn_relative()` sets it before
#' `warning()`, so a suppressed first warning still counts; tests that
#' expect the warning reset the flag first.
#'
#' @noRd
warn_relative <- function(type) {
  if ("relative" %in% type && !.relative_warning_state$warned) {
    .relative_warning_state$warned <- TRUE
    warning(
      "`type = \"relative\"` now measures from the control to the asymptote ",
      "of the curve. Before toxval 2.0.0 it measured to the extent of the ",
      "curve, which is now `type = \"range\"`; the two also differ for a ",
      "non-monotonic curve, because `range` measures from the control rather ",
      "than from the maximum.",
      call. = FALSE
    )
  }
  invisible(type)
}
