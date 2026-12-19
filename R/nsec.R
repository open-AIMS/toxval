#' Estimate NSEC values from a fitted model
#'
#' Estimates the No-Significant-Effect Concentration (NSEC), the concentration
#' at which the fitted response departs from the control by more than its
#' uncertainty allows, in the requested direction or directions, for a fitted
#' concentration-response model.
#'
#' @details
#' The model is evaluated over a grid of concentrations once per realisation,
#' by [toxval_predict()]: once per posterior draw for a Bayesian fit, and once
#' per parametric bootstrap replicate for a frequentist one.
#' For an inline-transformed `bayesnec` predictor, the grid is even on the
#' fitted scale and each crossing is interpolated there, then returned on the
#' recorded scale before `xform` is applied.
#' A list of `drc` fits to the same data gives a model average whose
#' bootstrap realisations are allocated by AIC weight; see [toxval_predict()].
#' With `group_var`, `pool = "none"` keeps one row per fitted group.
#' `"mixture"` selects one fitted group's NSEC and its effect at each
#' posterior draw or bootstrap replicate, using the same draw number across
#' all group curves. The selection follows each group's observation count.
#' It estimates the NSEC of a group drawn from those fitted and includes
#' variation between groups. For a single fit, this combines its groups, not
#' model equations. A list of `drc` fits is model averaged before its groups
#' are pooled.
#' In a `bayesnecgroupfit`, levels fitted separately are paired by draw index
#' for `"mean_estimate"`. If their posterior lengths differ, `"mixture"`
#' samples from the full posterior of each level.
#' A spanning group-level term gives one curve per observed level. These
#' levels use `"mixture"` by default, and `pool = "none"` reports each level.
#' A population-level `group_var` mixes the observed levels within each group;
#' its default `pool = "none"` returns one row per population group. Another
#' `pool` then combines those group mixtures.
#' `"mean_estimate"` takes the observation-weighted mean of the groups' NSECs
#' within each realisation, after `xform`. Its `ecnsec` is the weighted mean of
#' their effects at their own NSECs. If any group is censored, the pooled
#' concentration is censored; an excluded group excludes that realisation.
#' `"mean_curve"` averages the group curves on the response scale, including their controls, before
#' finding the NSEC. Its reference is the `sig_val` quantile of the averaged
#' control realisations, and its `ecnsec` is the effect on that averaged curve.
#' For a fit with observed levels, each level is predicted on the common grid.
#' For a supplied `toxval_pred` with differing grids, curves are interpolated
#' onto their overlap.
#' The NSEC of the average curve is not the average NSEC: averaging controls
#' reduces their variation and changes the reference quantile, and hence the
#' concentration where the averaged curve crosses it. Each method uses the
#' original grid for a `"range"` span and searches to `extrapolate` when supplied.
#'
#' The reference for the decreasing direction is the `sig_val` quantile of the
#' control realisations, the predicted response at the control concentration
#' (by default the control recorded at fitting for a `bayesnec` fit, if
#' present, and otherwise the lowest concentration in the data; see
#' [toxval_predict()]),
#' and for the increasing direction the `1 - sig_val` quantile. The NSEC is
#' found for each realisation against that reference, and the realisations are
#' summarised by `prob_vals`. Both directions are searched, and `direction`
#' selects the rows returned. A direction in which no realisation crosses is
#' returned with `NA` estimates.
#'
#' By construction, about `sig_val` of the realisations have a control already
#' past the reference. These are placed at the control concentration, unless
#' they show no effect in the tested range. A realisation that does not reach
#' the reference within the evaluated range ranks above the highest
#' concentration, and an interval limit that falls among such realisations is
#' reported as the highest concentration, with a warning. When any realisation
#' is censored, the reported quantiles are observed order statistics.
#' The `censored` and `excluded` columns give the share of all realisations in
#' each row. A warning names `censored` when a reported quantile is censored,
#' and names `excluded` when some realisations have a non-finite control. A direction
#' with all realisations excluded does not warn when the other returned
#' direction of the same curve is not wholly excluded, even if it has no
#' crossing within the evaluated range. When it is the only requested
#' direction, it warns.
#' A row with no reported quantile does not warn for censoring even if its
#' `censored` share is positive.
#' `extrapolate` extends a fitted model's search beyond the original grid;
#' an unresolved realisation remains censored at the supplied upper limit.
#' For `type = "range"`, the response span is taken over the original grid.
#'
#' `ecnsec` is each realisation's effect at its own NSEC, as a proportion of
#' the span named by `type`. A realisation assigned to the control concentration
#' has zero effect. Otherwise the signed difference from that realisation's
#' control to the reference is divided by its span. The effect can be negative
#' at a later crossing or when a realisation is censored under `"absolute"`,
#' `"relative_deviation"` or `"relative"`. Under `"range"`, a censored effect
#' is `Inf` per realisation; its summary quantile is reported at the bound, 1.
#'
#' @section Fits from bayesnec:
#' `nsec()` also accepts `bayesnecfit` and `bayesmanecfit` objects from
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
#' `nsec()`, and when both packages are loaded with `library()`, the one loaded
#' last is used. Call `toxval::nsec()` to make sure this function runs.
#'
#' Under matching options, both functions search the same fitted-scale grid
#' for an inline-transformed predictor. Their numerical root calculations may
#' differ within the root-finding tolerance, and their handling of
#' realisations that never reach the reference can differ.
#'
#' @section Multivariate fits:
#' A multivariate fit gives rows for each response, named in the `response`
#' column. This replaces [nsec_multi()], whose help page shows how to convert
#' existing calls.
#'
#' @inheritParams toxval_params
#' @param sig_val A number strictly between 0 and 0.5, the quantile of the
#'   control realisations that sets the decreasing reference; `1 - sig_val`
#'   sets the increasing one. When omitted or `NULL`, the value recorded on a
#'   `bayesnec` fit or in a [toxval_pred] is used. Each level of a `bnec_group()`
#'   fit uses its own record. A `bnec_hurdle()` fit uses the value its two
#'   components agree on, or 0.01 where they disagree. Pooling levels that
#'   record different values requires an explicit `sig_val`. The default is
#'   0.01 where no value was recorded and for other classes.
#' @param type One or more distinct values from `"absolute"`,
#'   `"relative_deviation"`, `"relative"` and `"range"`, naming the span
#'   `ecnsec` is a proportion of. Rows follow curve, type and direction order.
#'   Under `"relative_deviation"`, both directions use the control as the span.
#'   Use it for a binomial or beta-binomial fit whose trials are a normalising
#'   total, such as a gene's total count. `"absolute"`, the default, takes the
#'   increasing span from the control to 1 (extra risk) for any response on
#'   the proportion scale, which suits trials that are a ceiling, such as
#'   larvae offered. For other responses, the two types agree. The first
#'   `ecx()` or `nsec()` call with `"relative"` in an R session warns of its
#'   changed meaning. See [ecx()].
#' @param anchor For a model-averaged fit, the control the reference is taken
#'   from: `"model"` uses the control of the averaged model, and `"component"`
#'   uses the control of each component model over every draw of its fit. The
#'   default is `"component"` for a `bayesmanecfit` or a separately fitted
#'   `bayesnecgroupfit` level that is a model set, matching `bayesnec::nsec()`.
#'   It is `"model"` otherwise, including a list of `drc` fits. Both give the
#'   same result for a single model. Under `"component"`,
#'   the `reference` column reports the `prob_vals[1]` quantile of the
#'   component references across realisations, as `control` does.
#' @param curveid `r lifecycle::badge("deprecated")` Use `group_var`.
#'
#' @return A `toxval` tibble with one row per curve, type and requested
#'   direction, and the columns:
#'
#'   - `metric`: `"nsec"`.
#'   - `direction`: `"decreasing"` or `"increasing"`.
#'   - `group`: a fitted group or observed level, or `"pooled"` when several
#'     are pooled. A pooled one-level group retains its level.
#'   - `response`: the response of a multivariate fit.
#'   - `estimate`, `conf.low`, `conf.high`: the NSEC, as the `prob_vals`
#'     quantiles of the realisations, after `xform`.
#'   - `sig_val`: the value used, which may come from the fit and may differ
#'     between rows; `type` and `anchor`: the arguments of the call.
#'   - `pool`: the selected method, `"none"` by default except for observed
#'     levels, which use `"mixture"`.
#'   - `control`: the predicted response at the control concentration.
#'   - `reference`: the `sig_val` (decreasing) or `1 - sig_val` (increasing)
#'     quantile of the control realisations, whose crossing is the NSEC.
#'   - `asymptote`: the asymptote `ecnsec` is measured to, or `NA` unless `type`
#'     is `"relative"`.
#'   - `ecnsec`, `ecnsec.low`, `ecnsec.high`: the effect at each realisation's
#'     own NSEC, as a proportion of the span named by `type`, summarised by
#'     `prob_vals`. The effect is zero for a realisation assigned to the control
#'     concentration and may be negative at a later crossing or under censoring
#'     for `"absolute"`, `"relative_deviation"` and `"relative"`. Under `"range"`,
#'     a censored quantile is reported as 1. Under `"absolute"`,
#'     `"relative_deviation"` and `"relative"`, a realisation with no span has
#'     an `NA` effect and is omitted from these summaries, unless it is
#'     assigned to the control concentration. It does not count in `excluded`
#'     when its control is finite.
#'   - `censored`: the share of realisations assigned `Inf` (or `-Inf` after a
#'     decreasing `xform`) because they do not reach the reference in the
#'     evaluated range or show no effect there. A realisation placed at
#'     `x_control` is not censored.
#'   - `excluded`: the share of realisations assigned `NA` because their
#'     control is non-finite.
#'   - `draws`: where `draws = TRUE`, a tibble per row of `.draw`,
#'     `value.draw`, the NSEC of each realisation after `xform`, and
#'     `ecnsec.draw`, its effect at that NSEC. A control-assigned realisation
#'     has an effect of exactly zero. A later crossing or a censored realisation
#'     under `"absolute"`, `"relative_deviation"` or `"relative"` keeps the
#'     signed formula value.
#'     Under `"range"`, a censored effect or one above 1 is `Inf`. A realisation
#'     that does not reach the reference is `Inf` in `value.draw`, or `-Inf`
#'     where `xform` is decreasing, and one excluded from the summary is `NA`.
#'
#'   `control`, `reference` and `asymptote` are on the response scale, as the
#'   central `prob_vals` quantile of the realisations. The tibble prints the
#'   model class and the number of realisations above the rows.
#'
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#' nsec(fit, seed = 42)
#' nsec(fit, direction = "decreasing", seed = 42)
#'
#' nsec(fit, sig_val = 0.05, seed = 42)
#'
#' nsec(fit, type = "range", seed = 42)
#'
#' # On this continuous response, both types give the same rows
#' nsec(fit, type = c("absolute", "relative_deviation"), seed = 42)
#'
#' # 80% interval
#' nsec(fit, prob_vals = c(0.5, 0.1, 0.9), seed = 42)
#'
#' res <- nsec(fit, draws = TRUE, seed = 42)
#' res$draws[[1]]
#'
#' fit_group <- drc::drm(
#'   DryMatter ~ Dose,
#'   curveid = Herbicide,
#'   data = drc::S.alba,
#'   fct = drc::LL.4()
#' )
#' nsec(fit_group, group_var = "Herbicide", seed = 42)
#' }
#'
#' @export
nsec <- function(
  object,
  ...,
  sig_val = NULL,
  type = "absolute",
  anchor = NULL,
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
  posterior = lifecycle::deprecated(),
  hormesis_def = lifecycle::deprecated(),
  horme = lifecycle::deprecated(),
  by_group = lifecycle::deprecated(),
  curveid = lifecycle::deprecated()
) {
  direction <- chk_direction(direction)
  chk_ecx_types(type, allow_direct = FALSE)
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
  if (lifecycle::is_present(posterior)) {
    lifecycle::deprecate_stop(
      "2.0.0",
      "nsec(posterior)",
      "nsec(draws)",
      details = "The result is now a `toxval` tibble with the realisations in a `draws` list column, not a vector of realisations."
    )
  }
  if (lifecycle::is_present(hormesis_def)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "nsec(hormesis_def)",
      details = "Both directions are returned by default; use `direction` to select one. The argument is ignored."
    )
  }
  if (lifecycle::is_present(horme)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "nsec(horme)",
      details = "Both directions are returned by default; use `direction` to select one. The argument is ignored."
    )
  }
  if (lifecycle::is_present(curveid)) {
    lifecycle::deprecate_warn("2.0.0", "nsec(curveid)", "nsec(group_var)")
    if (!is_missing_value(curveid)) {
      if (!is_missing_value(group_var)) {
        chk::abort_chk("`curveid` must not be supplied with `group_var`.")
      }
      group_var <- curveid
      predict_args[["group_var"]] <- TRUE
    }
  }
  if (lifecycle::is_present(by_group)) {
    lifecycle::deprecate_warn(
      "2.0.0",
      "nsec(by_group)",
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
  sig_val_inherited <- is.null(sig_val)
  if (!sig_val_inherited) {
    chk_sig_val(sig_val)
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
    check_nsec_extension_size(pred, object, extrapolate, resolution)
  }

  if (sig_val_inherited) {
    sig_val <- pred$meta$sig_val
    if (is.null(sig_val)) {
      sig_val <- 0.01
    }
    for (value in sig_val) {
      tryCatch(
        chk_sig_val(value),
        error = function(e) {
          chk::abort_chk(
            "The recorded `sig_val` is ",
            format(value),
            "; supply an explicit `sig_val` below 0.5."
          )
        }
      )
    }
  }

  if (
    pool_missing &&
      isTRUE(pred$meta$observed_levels) &&
      is.null(pred$meta$population_group)
  ) {
    pool <- "mixture"
  }

  if (sig_val_inherited && length(sig_val) > 1L) {
    if (length(unique(sig_val)) == 1L) {
      sig_val <- sig_val[1L]
    } else if (pool != "none") {
      chk::abort_chk(
        "A pooled NSEC needs one `sig_val` across fitted levels; supply `sig_val` explicitly."
      )
    }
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

  if (is.null(anchor)) {
    anchor <- if (
      identical(pred$meta$source_class, "bayesmanecfit") ||
        (identical(pred$meta$source_class, "bayesnecgroupfit") &&
          !is.null(pred$meta$draw_model))
    ) {
      "component"
    } else {
      "model"
    }
  }

  rows <- compute_nsec(
    pred,
    sig_val = sig_val,
    type = type,
    anchor = anchor,
    direction = direction
  )
  if (identical(pred$meta$source_class, "bayesnecgroupfit")) {
    rows <- full_bnec_group_rows(
      rows,
      pred,
      pool,
      "nsec",
      list(
        sig_val = sig_val,
        type = type,
        anchor = anchor,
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
      metric = "nsec",
      arguments = list(
        sig_val = sig_val,
        type = type,
        anchor = anchor,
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
    metric = "nsec",
    prob_vals = prob_vals,
    xform = xform,
    draws = draws
  )
}

#' NSEC reference probability recorded by a bayesnec fit
#' @param object A bayesnec fit.
#' @return One reference probability, or 0.01 where none was recorded.
#' @noRd
bnec_nsec_sig_val <- function(object) {
  record <- function(fit) attr(fit, "bnec_expand_args")$sig_val
  pick <- function(fit) {
    value <- record(fit)
    if (is.null(value)) 0.01 else value
  }
  if (inherits(object, "bayesnechurdlefit")) {
    records <- lapply(
      list(object$growth, object$survival),
      attr,
      "bnec_expand_args"
    )
    records <- Filter(Negate(is.null), records)
    values <- unique(lapply(records, `[[`, "sig_val"))
    return(
      if (length(values) == 1L && !is.null(values[[1L]])) values[[1L]] else 0.01
    )
  }
  if (inherits(object, c("bayesnecfit", "bayesmanecfit", "bayesnecjointfit"))) {
    return(pick(object))
  }
  0.01
}
