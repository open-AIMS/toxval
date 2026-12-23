#' Match metric rows to their prediction curves
#' Match metric rows to the prediction curves they came from
#' @param rows Metric rows with their key columns.
#' @param keys The prediction keys.
#' @return One curve index per metric row.
#' @noRd
metric_curve_indices <- function(rows, keys) {
  if (!ncol(keys)) {
    return(rep(1L, nrow(rows)))
  }
  label <- function(data) {
    do.call(paste, c(lapply(data[names(keys)], as.character), sep = "\r"))
  }
  match(label(rows), label(keys))
}

#' Summarise per-realisation metric values into a toxval tibble
#'
#' Takes the output of `compute_ecx()` or `compute_nsec()`, one row per curve
#' and direction with the realisations in list columns, and reduces each row to
#' an estimate and interval.
#'
#' A realisation with no crossing in a direction is placed where its crossing
#' lies:
#'
#' - one whose control already lies beyond the reference in the direction
#'   sought takes `meta$x_control`, the control concentration. For
#'   an NSEC, one whose first change in response is away from the effect and
#'   which is on the no-effect side of the reference at a later grid value
#'   shows no effect in the tested range and is censored instead. An ECx keeps
#'   the first rule for every `type` (#74);
#' - one whose reference is `NA`, a span of zero or less, or whose
#'   control is not finite, such as a bootstrap draw outside the parameter
#'   space, is excluded, except that under `range` a span of zero or less is
#'   censored, since the curve never leaves its control in that
#'   direction;
#' - any other has no crossing within the evaluated range. It ranks beyond
#'   `max(x_vec)`, so above every other realisation, or below them where
#'   `xform` is decreasing. It is given no value, so a quantile that falls
#'   among such realisations is reported as `xform(max(x_vec))`.
#'
#' Where any realisation is censored, the summary uses an observed order
#' statistic, so it does not interpolate between a known concentration and an
#' unknown one beyond the range.
#'
#' A direction in which no realisation has a crossing returns `NA`. The
#' call warns when a reported quantile is censored or realisations are partly
#' excluded. A wholly excluded direction does not warn when the other direction
#' of the same curve is not wholly excluded.
#'
#' `xform` is applied to the realisations before they are summarised. The
#' `control` column is the central quantile of the realisations not excluded
#' from that row, the same realisations as the estimate. Each direction
#' excludes its own, so `control` can differ between the two rows of one
#' curve, and it is `NA` where every realisation is excluded or under
#' `type = "direct"`. `asymptote` is summarised over the same realisations,
#' and is `NA` unless `type` is `"relative"`. `reference` is the central
#' quantile of the non-missing references, which for an NSEC is the single
#' reference of the curve.
#'
#' @param rows The output of `compute_ecx()` or `compute_nsec()`.
#' @param pred The `toxval_pred` the rows were computed on.
#' @param metric A string, the value of the `metric` column.
#' @param prob_vals The central, lower and upper quantiles.
#' @param xform A function applied to the realisations, monotone over the
#'   grid.
#' @param draws A flag. If `TRUE` a `draws` list column holds, for each row, a
#'   tibble of the realisations with columns `.draw` and `value.draw`, and
#'   `ecnsec.draw` for an NSEC. A censored realisation is `Inf`, or `-Inf`
#'   where `xform` is decreasing, and an excluded one `NA`.
#' @param capture An internal environment for the per-row censoring flags and
#'   the evaluated range bounds, or `NULL` for an ordinary estimator call.
#'
#' @return An object of class `toxval`.
#'
#' @noRd
summarise_metric <- function(
  rows,
  pred,
  metric,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity,
  draws = FALSE,
  capture = getOption("toxval.exceedance_capture")
) {
  chk::chk_s3_class(pred, "toxval_pred")
  chk::chk_string(metric)
  chk_prob_vals(prob_vals)
  chk::chk_function(xform)
  chk::chk_flag(draws)
  if (!".curve" %in% names(rows)) {
    rows$.curve <- metric_curve_indices(rows, pred$keys)
  }

  key_cols <- names(pred$keys)
  # Rank a censored realisation by the direction of xform, not by xform(Inf),
  # which need not be defined.
  censored_at <- if (xform_decreasing(xform, curve_grid(pred, 1L))) {
    -Inf
  } else {
    Inf
  }

  summaries <- lapply(seq_len(nrow(rows)), function(i) {
    curve <- rows$.curve[i]
    if (is.na(curve)) {
      curve <- 1L
    }
    grid <- curve_grid(pred, curve)
    control <- curve_meta(pred$meta, curve)$x_control
    upper <- if (
      "pool_state" %in% names(rows) && !is.null(rows$pool_state[[i]]$bounds)
    ) {
      rows$pool_state[[i]]$bounds[2]
    } else if (is.na(rows$.curve[i])) {
      min(vapply(
        seq_along(pred$curves),
        function(j) max(curve_grid(pred, j)),
        numeric(1)
      ))
    } else {
      max(grid)
    }
    summarise_row(rows[i, ], control, upper, prob_vals, xform, censored_at)
  })

  # the column groups of the result, left to right
  identifiers <- dplyr::tibble(metric = metric, direction = rows$direction)
  keys <- rows[key_cols]
  estimates <- dplyr::bind_rows(lapply(summaries, function(s) s$estimates))
  arguments <- rows[intersect(
    c("proportion", "sig_val", "type", "anchor", "pool"),
    names(rows)
  )]
  descriptors <- dplyr::bind_rows(lapply(summaries, function(s) s$descriptors))
  descriptors$censored <- vapply(summaries, function(s) s$n_censored / s$n, 0.0)
  descriptors$excluded <- vapply(summaries, function(s) s$n_excluded / s$n, 0.0)

  out <- dplyr::bind_cols(identifiers, keys, estimates, arguments, descriptors)

  if (draws) {
    out$draws <- lapply(summaries, function(s) s$draws)
  }

  if (is.null(capture)) {
    warn_censored(
      out,
      c(key_cols, names(arguments)),
      summaries,
      extrapolated = !is.null(pred$meta$x_original_range)
    )
  } else {
    capture$censoring <- lapply(summaries, function(s) s$censoring)
    capture$bounds <- lapply(seq_len(nrow(rows)), function(i) {
      curve <- rows$.curve[i]
      if (
        "pool_state" %in% names(rows) && !is.null(rows$pool_state[[i]]$bounds)
      ) {
        rows$pool_state[[i]]$bounds
      } else if (is.na(curve)) {
        c(
          max(vapply(
            seq_along(pred$curves),
            function(j) min(curve_grid(pred, j)),
            numeric(1)
          )),
          min(vapply(
            seq_along(pred$curves),
            function(j) max(curve_grid(pred, j)),
            numeric(1)
          ))
        )
      } else {
        range(curve_grid(pred, curve))
      }
    })
    capture$bounds <- lapply(capture$bounds, function(bound) sort(xform(bound)))
  }
  new_toxval(out, pred$meta)
}

#' Summarise one curve and direction
#'
#' @param row One row of the output of `compute_ecx()` or `compute_nsec()`.
#' @param x_control The concentration given to a realisation whose control is
#'   already past the reference.
#' @param x_max The highest grid value.
#' @param censored_at The value a censored realisation takes after `xform`:
#'   `Inf`, or `-Inf` where `xform` is decreasing, so that it ranks beyond
#'   `xform(x_max)`.
#' @inheritParams summarise_metric
#'
#' @return A list with `estimates`, a one-row tibble of the estimate and
#'   interval; `descriptors`, a one-row tibble of `control`, `reference`,
#'   `asymptote` and, for an NSEC, the `ecnsec` summary; `draws`, a tibble of
#'   the realisations; the counts `n`, `n_censored`, `n_excluded` and
#'   `opposite_excluded`; and `censored`, whether a reported quantile is censored.
#'
#' @noRd
summarise_row <- function(
  row,
  x_control,
  x_max,
  prob_vals,
  xform,
  censored_at
) {
  values <- row$draws[[1]]
  control <- row$control[[1]]
  # one value per realisation for an ECx, one for the curve for an NSEC
  reference <- row$reference
  if (is.list(reference)) {
    reference <- reference[[1]]
  }
  reference <- rep_len(reference, length(values))

  no_crossing <- is.na(values)
  # under `range`, a realisation with no span never leaves its control in this
  # direction, so it is censored rather than excluded
  no_span <- if ("no_span" %in% names(row)) {
    row$no_span[[1]] & is.finite(control)
  } else {
    rep(FALSE, length(values))
  }
  excluded <- no_crossing &
    !no_span &
    (is.na(reference) | !is.finite(control))
  if (row$direction == "decreasing") {
    past_reference <- control <= reference
  } else {
    past_reference <- control >= reference
  }
  # An NSEC realisation whose first change is away from the effect and which is
  # on the no-effect side at a later grid value is past the reference only
  # because its own control is in the tail. It shows no effect in the tested
  # range, so it is censored; either condition alone misplaces realisations.
  # An ECx row has no such flags, so a control past the reference takes
  # `x_control`: under `direct` the reference is a level the user supplies, so
  # a control past it is beyond that level (#74).
  no_effect <- if ("first_change_away" %in% names(row)) {
    row$first_change_away[[1]] & row$on_no_effect_side[[1]]
  } else {
    rep(FALSE, length(values))
  }
  beyond <- no_crossing & !excluded & !no_span & past_reference & !no_effect
  censored <- no_crossing & !excluded & !beyond
  if ("nec_outside" %in% names(row)) {
    outside <- row$nec_outside[[1]] & is.finite(control)
    # A censored threshold needs no NSEC reference.
    excluded[outside] <- FALSE
    beyond[outside] <- FALSE
    censored[outside] <- TRUE
  } else {
    outside <- rep(FALSE, length(values))
  }

  placed <- values
  placed[beyond] <- x_control
  if ("pool_state" %in% names(row)) {
    state <- row$pool_state[[1]]
    excluded <- state$excluded
    censored <- state$censored
    beyond <- rep(FALSE, length(placed))
  } else {
    placed <- xform(placed)
  }
  placed[censored] <- censored_at
  below <- if ("pool_state" %in% names(row)) {
    state$below
  } else if ("nec_below" %in% names(row)) {
    row$nec_below[[1]] & censored
  } else {
    rep(FALSE, length(values))
  }
  if (any(below)) {
    placed[below] <- -censored_at
  }

  quantiles <- rep(NA_real_, 3)
  quantile_censored <- FALSE
  at_lower <- rep(FALSE, 3L)
  at_upper <- rep(FALSE, 3L)
  has_crossing <- if ("pool_state" %in% names(row)) {
    state$has_crossing
  } else {
    any(!no_crossing | outside)
  }
  if (has_crossing) {
    quantiles <- stats::quantile(
      placed[!excluded],
      prob_vals,
      names = FALSE,
      type = if (any(censored)) 1 else 7
    )
    # Match the sign as well: xform can map x_control or a crossing to an
    # infinite value, such as log(0), and that quantile is not censored.
    at_censored <- quantiles == censored_at
    at_upper <- at_censored
    at_lower <- if ("pool_state" %in% names(row)) {
      quantiles == -censored_at & is.finite(state$lower_limit)
    } else {
      quantiles == -censored_at & any(below)
    }
    quantile_censored <- any(at_censored | at_lower)
    quantiles[at_censored] <- xform(x_max)
    if (any(at_lower)) {
      quantiles[at_lower] <- if ("pool_state" %in% names(row)) {
        state$lower_limit
      } else {
        xform(x_control)
      }
    }
  }

  if (identical(row$type, "direct")) {
    control_central <- NA_real_
  } else {
    control_central <- central(control[!excluded], prob_vals)
  }
  descriptors <- dplyr::tibble(
    control = control_central,
    reference = central(reference, prob_vals),
    asymptote = central(row$asymptote[[1]][!excluded], prob_vals)
  )
  draws <- dplyr::tibble(.draw = seq_along(placed), value.draw = placed)

  if ("ecnsec" %in% names(row)) {
    ecnsec <- row$ecnsec[[1]]
    # A realisation placed at `x_control` has no effect there.
    ecnsec[beyond] <- 0
    effect_censored <- rep(FALSE, length(ecnsec))
    if (identical(row$type, "range")) {
      # Rank effects beyond the searched response span above 1.
      effect_censored <- censored | (!is.na(ecnsec) & ecnsec > 1)
      ecnsec[effect_censored] <- Inf
    }
    if (all(is.na(ecnsec))) {
      ecnsec_q <- rep(NA_real_, 3)
    } else {
      ecnsec_q <- stats::quantile(
        ecnsec,
        prob_vals,
        names = FALSE,
        na.rm = TRUE,
        type = if (any(effect_censored)) 1 else 7
      )
    }
    if (identical(row$type, "range")) {
      ecnsec_q[which(ecnsec_q == Inf)] <- 1
    }
    descriptors$ecnsec <- ecnsec_q[1]
    descriptors$ecnsec.low <- ecnsec_q[2]
    descriptors$ecnsec.high <- ecnsec_q[3]
    draws$ecnsec.draw <- ecnsec
  }

  list(
    estimates = dplyr::tibble(
      estimate = quantiles[1],
      conf.low = quantiles[2],
      conf.high = quantiles[3]
    ),
    descriptors = descriptors,
    draws = draws,
    n = length(values),
    n_censored = sum(censored),
    n_excluded = sum(excluded),
    opposite_excluded = if ("pool_state" %in% names(row)) {
      sum(state$opposite_excluded)
    } else {
      0L
    },
    censoring = censored,
    censored = quantile_censored,
    lower_censored = any(at_lower),
    upper_censored = any(at_upper),
    lower_share = sum(below & !excluded) / length(values),
    upper_share = sum(censored & !below) / length(values),
    lower_groups = if ("pool_state" %in% names(row)) {
      state$lower_groups
    } else {
      character()
    },
    no_overlap = if ("pool_state" %in% names(row)) {
      state$no_overlap
    } else {
      FALSE
    },
    classified = list(
      excluded = excluded,
      censored = censored,
      crossed = !no_crossing,
      ecnsec = if ("ecnsec" %in% names(row)) ecnsec else NULL
    )
  )
}

#' @noRd
central <- function(x, prob_vals) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  stats::quantile(x, prob_vals[1], names = FALSE, na.rm = TRUE)
}

#' Whether `xform` reverses the order of concentrations over the grid
#'
#' Reads `xform` at two points strictly inside the grid, so a map that is
#' undefined or infinite at an end, such as `log` at 0, still gives an answer.
#' Where those two points give no answer, the images of the two ends decide.
#'
#' @param xform A function, monotone over the grid.
#' @param x_vec The grid of concentrations.
#'
#' @return A flag, `FALSE` unless the inner points or the ends show a
#'   decrease.
#'
#' @noRd
xform_decreasing <- function(xform, x_vec) {
  lo <- min(x_vec)
  hi <- max(x_vec)
  # Muffle the NaN warning of a map undefined at either point; the ends then
  # decide.
  probe <- suppressWarnings(xform(lo + (hi - lo) * c(1, 2) / 3))
  if (length(probe) == 2 && all(is.finite(probe)) && probe[1] != probe[2]) {
    return(probe[2] < probe[1])
  }
  ends <- suppressWarnings(xform(c(lo, hi)))
  isTRUE(length(ends) == 2 && ends[2] < ends[1])
}

#' Format a proportion as a percentage that never rounds to 0% or 100%
#' @param share A proportion between 0 and 1, inclusive.
#' @return A string such as "33.3%", "<0.1%" or ">99.9%".
#' @noRd
format_share <- function(share) {
  percent <- sprintf("%.1f", 100 * share)
  if (share > 0 && percent == "0.0") {
    return("<0.1%")
  }
  if (share < 1 && percent == "100.0") {
    return(">99.9%")
  }
  paste0(sub("\\.0$", "", percent), "%")
}

#' Format the lowest and highest of several proportions
#' @param shares Proportions between 0 and 1, inclusive.
#' @return Two formatted bounds separated by " to ", or one percentage when
#'   both bounds format alike.
#' @noRd
format_share_range <- function(shares) {
  bounds <- vapply(range(shares), format_share, character(1))
  paste(unique(bounds), collapse = " to ")
}

#' Warn once for censored quantiles and excluded realisations
#'
#' @param result The result rows, before their toxval class is assigned.
#' @param pair_cols Columns identifying the curve, type and proportion.
#' @param summaries The output of `summarise_row()` for each row.
#' @param extrapolated Whether the grid was extended to a limit.
#'
#' @noRd
warn_censored <- function(result, pair_cols, summaries, extrapolated = FALSE) {
  censored <- vapply(summaries, function(s) s$censored, logical(1))
  excluded <- result$excluded > 0 & result$excluded < 1
  groups <- vctrs::vec_group_loc(result[pair_cols])$loc
  for (indices in groups) {
    if (all(result$excluded[indices] == 1)) {
      excluded[indices] <- TRUE
    }
  }
  lines <- character()
  if (any(censored)) {
    for (bound in c("lower", "upper")) {
      affected <- censored &
        vapply(
          summaries,
          function(s) {
            flag <- s[[paste0(bound, "_censored")]]
            if (is.null(flag) && bound == "upper") {
              return(!isTRUE(s$lower_censored))
            }
            isTRUE(flag)
          },
          logical(1)
        )
      if (!any(affected)) {
        next
      }
      n <- sum(affected)
      share <- format_share_range(vapply(
        which(affected),
        function(i) {
          value <- summaries[[i]][[paste0(bound, "_share")]]
          if (is.null(value)) result$censored[i] else value
        },
        numeric(1)
      ))
      lower <- identical(bound, "lower")
      lower_groups <- unique(unlist(lapply(
        summaries[affected],
        `[[`,
        "lower_groups"
      )))
      lower_text <- if (length(lower_groups)) {
        paste0(" (set by ", paste(lower_groups, collapse = ", "), ")")
      } else {
        ""
      }
      lines <- c(
        lines,
        paste0(
          n,
          if (n == 1) " row has" else " rows have",
          " a reported interval limit at the ",
          if (extrapolated) "extrapolation" else "evaluated",
          " range boundary ",
          if (lower) {
            paste0(
              "(the lower grid bound",
              lower_text,
              ", after `xform`) because "
            )
          } else {
            "(the highest concentration, after `xform`) because "
          },
          share,
          if (n == 1) " of its realisations" else " of realisations per row",
          if (lower) {
            " fell below that bound; see the "
          } else {
            " did not cross within that range; see the "
          },
          "`censored` column. Consider ",
          if (lower && all(result$metric[affected] == "nec")) {
            "a lower control concentration."
          } else if (lower) {
            "`x_control = \"shared\"`, a numeric `x_control`, or `pool = \"none\"."
          } else if (extrapolated) {
            "a higher `extrapolate` limit."
          } else {
            "a wider `x_range`."
          }
        )
      )
    }
  }
  if (any(excluded)) {
    n <- sum(excluded)
    share <- format_share_range(result$excluded[excluded])
    reason <- if (identical(result$metric[[1]], "nsec")) {
      "their controls were non-finite"
    } else {
      "their controls were non-finite or their references were undefined"
    }
    if (
      any(vapply(
        summaries,
        function(s) {
          isTRUE(s$opposite_excluded > 0)
        },
        logical(1)
      ))
    ) {
      reason <- paste0(
        reason,
        " or their weighted means had no known bound because levels were censored at opposite ends"
      )
    }
    lines <- c(
      lines,
      paste0(
        n,
        if (n == 1) " row has" else " rows have",
        " excluded realisations (",
        share,
        if (n == 1) ") because " else " per row) because ",
        reason,
        "; see the ",
        "`excluded` column."
      )
    )
  }
  if (!length(lines)) {
    return(invisible(NULL))
  }
  warning(paste(lines, collapse = "\n"), call. = FALSE)
}
