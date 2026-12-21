#' Per-realisation ECx values from a toxval_pred
#'
#' For each realisation the reference is built from that realisation's own
#' control, the predicted response at the first value of `x_vec`. Each
#' direction is sought against its own reference, and every curve is searched
#' for both a decreasing and an increasing crossing.
#'
#' | `type` | decreasing | increasing |
#' |---|---|---|
#' | `absolute` | control to 0 | control to 1 for a proportion, otherwise control to twice the control |
#' | `relative_deviation` | control to 0 | control to twice the control |
#' | `relative` | control to the lower asymptote | control to the upper asymptote |
#' | `range` | control to the minimum of the curve | control to the maximum of the curve |
#' | `direct` | `reference`, a response value | as decreasing |
#'
#' The increasing `absolute` forms are extra risk for a proportion and relative
#' deviation otherwise: a 10 per cent increase from a control of 20 is 22. The
#' reference is `NA` where the span, the distance from the control to the bound,
#' is zero or less. Under `range` such a realisation is flagged in `no_span`, so
#' it is censored rather than excluded when summarised.
#'
#' Values are not summarised. A realisation with no crossing in a direction is
#' `NA`.
#'
#' @param pred A `toxval_pred`.
#' @param proportion The effect as a proportion of the span, one or more
#'   values. Not used under `direct`.
#' @param type One or more distinct values from `"absolute"`,
#'   `"relative_deviation"`, `"relative"`, `"range"` and `"direct"`.
#'   `"direct"` must be supplied alone.
#' @param reference The response value under `direct`, and `NULL` otherwise.
#' @param direction The directions whose undefined asymptotes warn under
#'   `relative`. Rows are returned for both directions.
#'
#' @return A tibble with one row per curve, type, proportion and direction: the
#'   columns of `keys`, `direction`, `proportion` (`NA` under `direct`), `type`,
#'   and the list columns `control`, `reference`, `asymptote` (`NA` unless
#'   `type` is `relative`), `no_span` (`FALSE` unless `type` is `range`) and
#'   `draws`, each holding one value per realisation.
#'
#' @noRd
compute_ecx <- function(
  pred,
  proportion = 0.1,
  type = "absolute",
  reference = NULL,
  direction = directions()
) {
  chk::chk_s3_class(pred, "toxval_pred")
  chk_ecx_types(type)
  if (identical(type, "direct")) {
    if (is.null(reference)) {
      chk::abort_chk("`reference` must be supplied when `type` is 'direct'.")
    }
    chk::chk_number(reference)
    proportion <- NA_real_
  } else {
    if (!is.null(reference)) {
      chk::abort_chk(
        "`reference` must be NULL unless `type` is 'direct'; the reference ",
        "is computed from `proportion`."
      )
    }
    if (length(type) == 1L) {
      chk_proportion(proportion, type)
    } else {
      chk_proportion(proportion, "absolute")
      for (one_type in type[type %in% c("range", "relative")]) {
        if (any(proportion > 1)) {
          chk::abort_chk(
            "`proportion` must be less than or equal to 1 under `type = '",
            one_type,
            "'`, not ",
            chk::cc(proportion[proportion > 1], conj = " or "),
            "."
          )
        }
      }
    }
  }
  for (one_type in type) {
    chk_asymptote_supplied(pred, one_type)
  }

  rows <- lapply(seq_along(pred$curves), function(i) {
    upper <- response_upper_bound(pred$meta, pred$keys, i)
    grid <- curve_grid(pred, i)
    original_range <- curve_meta(pred$meta, i)$x_original_range
    # row names would carry through to every per-realisation vector
    curve <- unname(pred$curves[[i]])
    range_curve <- if (is.null(original_range)) {
      curve
    } else {
      curve[, grid <= original_range[2], drop = FALSE]
    }
    control <- if (is.null(pred$control)) curve[, 1] else pred$control[[i]]
    by_type <- lapply(type, function(one_type) {
      asymptote <- curve_asymptote(pred, one_type, i)
      if (one_type == "relative") {
        warn_models_without_asymptote(
          asymptote,
          curve_draw_model(pred$meta, i),
          direction
        )
      }
      no_span <- if (one_type == "range") {
        no_span_by_direction(range_curve, one_type, upper, control = control)
      } else {
        list(
          decreasing = rep(FALSE, nrow(curve)),
          increasing = rep(FALSE, nrow(curve))
        )
      }
      by_proportion <- lapply(proportion, function(p) {
        references <- ecx_reference(
          if (one_type == "range") range_curve else curve,
          p,
          one_type,
          upper,
          reference,
          asymptote,
          control = control
        )
        draws <- lapply(directions(), function(direction) {
          crossings_by_row(
            curve,
            grid,
            references[[direction]],
            direction
          )
        })

        dplyr::bind_cols(
          keys_by_direction(pred$keys, i),
          dplyr::tibble(
            direction = directions(),
            proportion = p,
            type = one_type,
            control = list(control, control),
            reference = unname(references[directions()]),
            asymptote = unname(asymptote[directions()]),
            no_span = unname(no_span[directions()]),
            draws = unname(draws)
          )
        )
      })
      dplyr::bind_rows(by_proportion)
    })
    dplyr::bind_rows(by_type)
  })
  dplyr::bind_rows(rows)
}

#' Per-realisation NSEC values from a toxval_pred
#'
#' The reference is the `sig_val` quantile of the control realisations for the
#' decreasing direction, and the `1 - sig_val` quantile for the increasing one,
#' computed per curve. It is one value across realisations, so the NSEC
#' realisations vary only through the curve. `ecnsec` is the effect at the
#' reference, the inverse of the `compute_ecx()` reference under the same
#' `type`.
#'
#' Values are not summarised. A realisation with no crossing in a direction is
#' `NA`; `first_change_away` and `on_no_effect_side` set how such realisations
#' enter the summary in `summarise_row()` (#74).
#'
#' @param pred A `toxval_pred`.
#' @param sig_val The quantile of the control realisations that sets the
#'   decreasing reference, as one value or one value per curve in `keys` order.
#' @param type One or more distinct values from `"absolute"`,
#'   `"relative_deviation"`, `"relative"` and `"range"`, selecting the
#'   `ecnsec` definition. `"direct"` is refused: its `ecnsec` would be the
#'   reference itself, which the `reference` column already reports.
#' @param anchor One of `"model"` or `"component"`, where the reference comes
#'   from under model averaging. Under `"component"` each model of a
#'   model average, named per realisation by `meta$draw_model`, takes the
#'   quantile of its own control: over every draw of its fit, from
#'   `meta$model_control`, or over its realisations in the average where that
#'   is absent. Without `meta$draw_model` the two coincide.
#' @param direction The directions whose undefined asymptotes warn under
#'   `relative`. Rows are returned for both directions.
#'
#' @return A tibble with one row per curve, type and direction: the columns of
#'   `keys`, `direction`, `sig_val`, `type`, `anchor`, `reference` (a list
#'   column of one value per realisation under `"component"` on a model
#'   average), and the list columns `control`, `asymptote` (`NA` unless `type`
#'   is `relative`),
#'   `first_change_away`, `on_no_effect_side`, `draws` and `ecnsec`, each
#'   holding one value per realisation. `ecnsec` is a proportion.
#'
#' @noRd
compute_nsec <- function(
  pred,
  sig_val = 0.01,
  type = "absolute",
  anchor = "model",
  direction = directions()
) {
  chk::chk_s3_class(pred, "toxval_pred")
  if (length(sig_val) != 1L && length(sig_val) != length(pred$curves)) {
    chk::abort_chk("`sig_val` must give one value per curve.")
  }
  invisible(lapply(sig_val, chk_sig_val))
  # Input names would change the direction names in component_reference().
  sig_val <- unname(sig_val)
  chk_ecx_types(type, allow_direct = FALSE)
  chk_anchor(anchor)
  for (one_type in type) {
    chk_asymptote_supplied(pred, one_type)
  }

  rows <- lapply(seq_along(pred$curves), function(i) {
    curve_sig_val <- if (length(sig_val) == 1L) sig_val else sig_val[i]
    upper <- response_upper_bound(pred$meta, pred$keys, i)
    grid <- curve_grid(pred, i)
    original_range <- curve_meta(pred$meta, i)$x_original_range
    # row names would carry through to every per-realisation vector
    curve <- unname(pred$curves[[i]])
    range_curve <- if (is.null(original_range)) {
      curve
    } else {
      curve[, grid <= original_range[2], drop = FALSE]
    }
    control <- if (is.null(pred$control)) curve[, 1] else pred$control[[i]]
    # a realisation with no finite control, such as a bootstrap draw outside
    # the parameter space, has no place in the reference; it is excluded in
    # the summary, as in `compute_ecx()`
    finite_control <- control[is.finite(control)]
    reference <- c(
      decreasing = nsec_reference(finite_control, curve_sig_val),
      increasing = nsec_reference(finite_control, 1 - curve_sig_val)
    )
    reference_by_row <- lapply(reference, rep, nrow(curve))
    by_component <- anchor == "component" && !is.null(pred$meta$draw_model)
    if (by_component) {
      reference_by_row <- component_reference(
        control,
        curve_sig_val,
        curve_draw_model(pred$meta, i),
        pred$meta$model_control[[i]]
      )
    }
    draws <- lapply(directions(), function(direction) {
      crossings_by_row(
        curve,
        grid,
        reference_by_row[[direction]],
        direction
      )
    })
    first_change_away <- lapply(directions(), function(direction) {
      first_change_away_by_row(curve, direction)
    })
    on_no_effect_side <- lapply(directions(), function(direction) {
      on_no_effect_side_by_row(curve, reference_by_row[[direction]], direction)
    })
    if (by_component) {
      reference <- reference_by_row
    }

    by_type <- lapply(type, function(one_type) {
      asymptote <- curve_asymptote(pred, one_type, i)
      if (one_type == "relative") {
        warn_models_without_asymptote(
          asymptote,
          curve_draw_model(pred$meta, i),
          direction
        )
      }
      ecnsec <- ecnsec_value(
        if (one_type == "range") range_curve else curve,
        reference_by_row,
        one_type,
        upper,
        asymptote,
        control = control
      )
      dplyr::bind_cols(
        keys_by_direction(pred$keys, i),
        dplyr::tibble(
          direction = directions(),
          sig_val = curve_sig_val,
          type = one_type,
          anchor = anchor,
          reference = unname(reference[directions()]),
          control = list(control, control),
          asymptote = unname(asymptote[directions()]),
          first_change_away = first_change_away,
          on_no_effect_side = on_no_effect_side,
          draws = unname(draws),
          ecnsec = unname(ecnsec[directions()])
        )
      )
    })
    dplyr::bind_rows(by_type)
  })
  dplyr::bind_rows(rows)
}

#' Check that `relative` has an asymptote to measure to
#'
#' A `toxval_pred` has no asymptote when its method could not supply one, such
#' as a `brmsfit` predicted without `asymptote`, so `relative` is refused rather
#' than measured to an assumed bound.
#'
#' @noRd
chk_asymptote_supplied <- function(pred, type) {
  # a method can supply NA asymptotes rather than NULL, as drc does for a
  # function without lowerAs() or upperAs()
  no_asymptote <- is.null(pred$asymptote) ||
    all(is.na(unlist(pred$asymptote)))
  if (type == "relative" && no_asymptote) {
    if (identical(pred$meta$source_class, "drc_set")) {
      chk::abort_chk(
        "`type = 'relative'` needs an asymptote from every fit in a `drc` ",
        "set; at least one fit lacks `fct$lowerAs()` or `fct$upperAs()`."
      )
    }
    if (identical(pred$meta$source_class, "external")) {
      chk::abort_chk(
        "`type` must not be 'relative' when `object` supplies no asymptote; ",
        "supply `asymptote` to `new_toxval_pred()`, or use `type` ",
        "'absolute' or 'range'."
      )
    }
    chk::abort_chk(
      "`type` must not be 'relative' when `object` supplies no asymptote; ",
      "supply `asymptote` where the `toxval_predict()` method takes it, or ",
      "use `type` 'absolute' or 'range'."
    )
  }
  invisible(pred)
}

#' Select model origins for one prediction curve
#' @param meta Prediction metadata.
#' @param i Curve index.
#' @return A model name per draw, or `NULL`.
#' @noRd
curve_draw_model <- function(meta, i) {
  if (is.list(meta$draw_model)) meta$draw_model[[i]] else meta$draw_model
}

#' Identify fits whose relative warning follows a possible refusal
#' @param object A fitted model or stored prediction.
#' @return `TRUE` for a composed or two-part bayesnec response.
#' @noRd
defer_relative_warning <- function(object) {
  if (inherits(object, "toxval_pred")) {
    return(isTRUE(object$meta$relative_unavailable))
  }
  if (
    inherits(
      object,
      c("bayesnecgroupfit", "bayesnecjointfit", "bayesnechurdlefit")
    )
  ) {
    return(TRUE)
  }
  if (!inherits(object, "bayesnecfit")) {
    return(FALSE)
  }
  family <- object$fit$family$family
  length(family) == 1L && family %in% bnec_two_part_families()
}

#' Warn which models of a model average have no asymptote
#'
#' Their realisations have no span under `relative` and are excluded, so the
#' other models are averaged. A direction in which no model has an asymptote
#' has `excluded = 1` in the summary; whether it warns depends on the other
#' returned direction.
#'
#' @param asymptote The asymptotes of the curve, from `curve_asymptote()`.
#' @param draw_model The model of each realisation, or `NULL`.
#' @param direction The directions whose missing asymptotes can warn.
#'
#' @noRd
warn_models_without_asymptote <- function(
  asymptote,
  draw_model,
  direction = directions()
) {
  if (is.null(draw_model)) {
    return(invisible())
  }
  for (one_direction in direction) {
    undefined <- tapply(is.na(asymptote[[one_direction]]), draw_model, all)
    dropped <- names(undefined)[undefined]
    if (length(dropped) > 0 && length(dropped) < length(undefined)) {
      warning(
        "Under `type = \"relative\"` the ",
        one_direction,
        " asymptote is undefined for ",
        chk::cc(dropped, conj = " and "),
        ", so ",
        if (length(dropped) == 1) "its" else "their",
        " realisations are excluded and the other models are averaged.",
        call. = FALSE
      )
    }
  }
  invisible()
}

#' The asymptotes of curve `i`, or `NA` where `type` does not use them
#'
#' @return A list of two numeric vectors, `decreasing` and `increasing`, one
#'   value per realisation.
#'
#' @noRd
curve_asymptote <- function(pred, type, i) {
  if (type == "relative") {
    return(pred$asymptote[[i]])
  }
  none <- rep(NA_real_, pred$meta$n_realisation)
  list(decreasing = none, increasing = none)
}

#' The NSEC reference, a quantile of the finite control realisations
#'
#' @noRd
nsec_reference <- function(control, prob) {
  if (!length(control)) {
    return(NA_real_)
  }
  unname(stats::quantile(control, prob))
}

#' The NSEC reference of each realisation under `anchor = "component"`
#'
#' Each model of a model average takes the quantile of its finite control, so
#' the reference is constant within a model.
#'
#' @param control The control of each realisation.
#' @param sig_val The quantile that sets the decreasing reference.
#' @param draw_model The model of each realisation.
#' @param model_control A named list of the control of each model in every
#'   draw of its fit, or `NULL` to take each model's quantile over its
#'   realisations in `control`.
#'
#' @return A list of two numeric vectors with one value per realisation, named
#'   `decreasing` and `increasing`.
#'
#' @noRd
component_reference <- function(
  control,
  sig_val,
  draw_model,
  model_control = NULL
) {
  if (is.null(model_control)) {
    model_control <- split(control, draw_model)
  }
  model_control <- model_control[unique(draw_model)]
  probs <- c(decreasing = sig_val, increasing = 1 - sig_val)
  lapply(probs, function(prob) {
    by_model <- vapply(
      model_control,
      function(x) nsec_reference(x[is.finite(x)], prob),
      numeric(1)
    )
    unname(by_model[draw_model])
  })
}

#' @noRd
directions <- function() {
  c("decreasing", "increasing")
}

#' Check the requested estimate directions
#' @param direction One or both accepted directions.
#' @return The supplied directions in the package's row order.
#' @noRd
chk_direction <- function(direction) {
  accepted <- directions()
  if (
    !is.character(direction) ||
      !length(direction) ||
      anyNA(direction) ||
      anyDuplicated(direction) ||
      any(!direction %in% accepted)
  ) {
    chk::abort_chk(
      "`direction` must contain distinct values from 'decreasing' and 'increasing'."
    )
  }
  accepted[accepted %in% direction]
}

#' The row of `keys` for curve `i`, once per direction
#'
#' @noRd
keys_by_direction <- function(keys, i) {
  rows <- rep(i, length(directions()))
  dplyr::slice(dplyr::as_tibble(keys), rows)
}

#' The first crossing in one direction for every realisation of a curve
#'
#' @param curve A matrix of realisations, one per row.
#' @param x_vec The predictor grid.
#' @param reference The reference value for each realisation.
#' @param direction `"decreasing"` or `"increasing"`.
#'
#' @noRd
crossings_by_row <- function(curve, x_vec, reference, direction) {
  vapply(
    seq_len(nrow(curve)),
    function(j) find_crossings(curve[j, ], x_vec, reference[j])[[direction]],
    numeric(1)
  )
}

#' Whether the first change in each realisation's response is away from the
#' effect
#'
#' The first change is the first difference between successive finite values
#' whose absolute value exceeds `1e-8` times the largest absolute response of
#' that realisation. Away from the effect is rising when decreasing and falling
#' when increasing. A realisation with no such difference counts as away (#74).
#'
#' @inheritParams crossings_by_row
#'
#' @return A logical vector, one value per realisation.
#'
#' @noRd
first_change_away_by_row <- function(curve, direction) {
  vapply(
    seq_len(nrow(curve)),
    function(j) {
      # successive finite values, so that a non-finite value at the second
      # grid value does not hide the direction of the curve
      y <- curve[j, ]
      y <- y[is.finite(y)]
      # A `nec` plateau, or a `drc` log-logistic curve near 0, changes by
      # round-off whose sign is arbitrary, so such differences are skipped
      # rather than read as a direction.
      tolerance <- 1e-8 * max(0, abs(y))
      step <- diff(y)
      step <- step[abs(step) > tolerance]
      if (!length(step)) {
        return(TRUE)
      }
      if (direction == "decreasing") step[1] > 0 else step[1] < 0
    },
    logical(1)
  )
}

#' Whether each realisation of a curve is on the no-effect side of the
#' reference at any grid value
#'
#' The no-effect side is above the reference when decreasing and below it when
#' increasing (#74).
#'
#' @inheritParams crossings_by_row
#' @param reference The NSEC reference of the curve, one value.
#'
#' @return A logical vector, one value per realisation.
#'
#' @noRd
on_no_effect_side_by_row <- function(curve, reference, direction) {
  # a non-finite value lies on neither side, as in find_crossings()
  d <- curve - reference
  no_effect <- if (direction == "decreasing") d > 0 else d < 0
  rowSums(no_effect & is.finite(d)) > 0
}

#' The upper bound of the response, which sets the increasing `absolute` span
#'
#' A curve predicted on the proportion scale is bounded at 1, and its
#' increasing `absolute` reference is extra risk, which is Abbott's formula. Any
#' other response has no upper bound, and its increasing reference is relative
#' deviation from the control, the mirror of the decreasing form.
#'
#' @param meta The `meta` of a `toxval_pred`.
#' @param keys The `keys` of the `toxval_pred`.
#' @param i The curve, a row of `keys`.
#'
#' @return 1 for a proportion and `Inf` for a response with no upper bound.
#'
#' @noRd
response_upper_bound <- function(meta, keys, i) {
  family <- curve_family(meta$family, keys, i)
  if (is.null(family)) {
    return(Inf)
  }
  # `drc` fits a binomial response on the proportion scale, and names it by
  # `type` rather than by a `brms` family
  if (isTRUE(meta$source_class %in% c("drc", "drc_set"))) {
    return(if (family == "binomial") 1 else Inf)
  }
  if (identical(meta$source_class, "glm")) {
    return(if (family %in% c("binomial", "quasibinomial")) 1 else Inf)
  }
  switch(
    family,
    bernoulli = ,
    beta = ,
    zero_inflated_beta = ,
    zero_one_inflated_beta = ,
    # predicted at one trial by `toxval_predict()`, so a proportion whatever
    # the trials in the data; `bnec_newdata()` sets them to 1 for a
    # `bayesnec` fit
    binomial = ,
    beta_binomial = ,
    zero_inflated_binomial = 1,
    Inf
  )
}

#' The family of one curve
#'
#' `meta$family` is one string for every curve, or a vector named by response
#' for a multivariate fit whose responses differ in family.
#'
#' @noRd
curve_family <- function(family, keys, i) {
  if (is.null(family) || is.null(names(family))) {
    return(family)
  }
  family[[as.character(keys$response[i])]]
}

#' The span a proportional effect is taken of, for every realisation of a curve
#'
#' The reference is the control minus (decreasing) or plus (increasing) a
#' proportion of this span. `ecx_reference()` and `ecnsec_value()` both take the
#' span from here, so `ecnsec` stays the inverse of the `ecx` reference. A
#' span of zero or less, up to rounding error relative to the control, gives no
#' proportion, so it is returned as `NA`: under
#' `absolute` that is a control at or below 0, or at or above 1 for a
#' proportion; under `relative` a control at or beyond the asymptote; under
#' `relative_deviation` a control at or below 0; under `range` a curve with no
#' extent in that direction.
#'
#' @param curve A matrix of realisations, one per row.
#' @param type One of `"absolute"`, `"relative_deviation"`, `"relative"` or
#'   `"range"`.
#' @param upper The upper bound from `response_upper_bound()`.
#' @param asymptote The output of `curve_asymptote()`, used under `relative`.
#'
#' @return A list of two numeric vectors, `decreasing` and `increasing`, one
#'   value per realisation.
#'
#' @noRd
reference_span <- function(
  curve,
  type,
  upper,
  asymptote = NULL,
  control = curve[, 1]
) {
  span <- span_extent(curve, type, upper, asymptote, control)
  lapply(span, function(x) {
    x[no_span(x, control)] <- NA_real_
    x
  })
}

#' Whether each realisation has no span, in each direction
#'
#' Under `range` such a realisation is censored rather than excluded: its
#' curve never falls below, or rises above, its control within the evaluated
#' range.
#'
#' @inheritParams reference_span
#'
#' @return A list of two logical vectors, `decreasing` and `increasing`, one
#'   value per realisation.
#'
#' @noRd
no_span_by_direction <- function(
  curve,
  type,
  upper,
  asymptote = NULL,
  control = curve[, 1]
) {
  span <- span_extent(curve, type, upper, asymptote, control)
  lapply(span, no_span, control = control)
}

#' @noRd
span_extent <- function(
  curve,
  type,
  upper,
  asymptote = NULL,
  control = curve[, 1]
) {
  increasing_absolute <- if (is.finite(upper)) {
    upper - control
  } else {
    control
  }
  switch(
    type,
    absolute = list(
      decreasing = control,
      increasing = increasing_absolute
    ),
    relative_deviation = list(
      decreasing = control,
      increasing = control
    ),
    relative = list(
      decreasing = control - asymptote$decreasing,
      increasing = asymptote$increasing - control
    ),
    range = list(
      decreasing = control - apply(curve, 1, min),
      increasing = apply(curve, 1, max) - control
    )
  )
}

#' @noRd
no_span <- function(span, control) {
  # a span that is zero in exact arithmetic can be a few units of rounding
  # error above zero, so compare against a tolerance on the scale of the control
  tolerance <- sqrt(.Machine$double.eps) * abs(control)
  out <- span <= tolerance
  out[is.na(out)] <- FALSE
  out
}

#' The ECx reference for every realisation of a curve, in each direction
#'
#' @param proportion A single proportion of the span.
#' @param reference The response value under `direct`.
#' @inheritParams reference_span
#'
#' @noRd
ecx_reference <- function(
  curve,
  proportion,
  type,
  upper,
  reference = NULL,
  asymptote = NULL,
  control = curve[, 1]
) {
  n <- nrow(curve)
  if (type == "direct") {
    return(list(
      decreasing = rep(reference, n),
      increasing = rep(reference, n)
    ))
  }
  span <- reference_span(curve, type, upper, asymptote, control)
  list(
    decreasing = control - span$decreasing * proportion,
    increasing = control + span$increasing * proportion
  )
}

#' The effect at the NSEC reference for every realisation of a curve, in each
#' direction
#'
#' The inverse of `ecx_reference()`: the proportion of the span that the
#' reference lies from the control.
#'
#' @param reference The NSEC reference, a numeric vector named `decreasing`
#'   and `increasing`.
#' @inheritParams reference_span
#'
#' @noRd
ecnsec_value <- function(
  curve,
  reference,
  type,
  upper,
  asymptote = NULL,
  control = curve[, 1]
) {
  span <- reference_span(curve, type, upper, asymptote, control)
  list(
    decreasing = (control - reference[["decreasing"]]) / span$decreasing,
    increasing = (reference[["increasing"]] - control) / span$increasing
  )
}
#' Refuse relative metrics for a combined two-part curve without an asymptote
#' @param pred Prediction whose relative asymptote may be unavailable.
#' @param type Requested metric types.
#' @return `NULL` invisibly, or an error for an unavailable relative metric.
#' @noRd
check_relative_available <- function(pred, type) {
  if (!isTRUE(pred$meta$relative_unavailable) || !"relative" %in% type) {
    return(invisible(NULL))
  }
  chk::abort_chk(
    "`type = \"relative\"` is unavailable for the selected hurdle curve; ",
    if (identical(pred$meta$source_class, "bayesnecfit")) {
      "select a component with `dpar = \"mu\"`, `\"hu\"` or `\"zi\"`, or "
    } else {
      ""
    },
    "use `type = \"absolute\"` or `type = \"range\"`."
  )
}
