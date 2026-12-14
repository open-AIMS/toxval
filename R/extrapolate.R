#' Check a finite extrapolation limit on the recorded predictor scale
#' @param extrapolate `FALSE`, one upper limit, or lower and upper limits.
#' @return `extrapolate`, invisibly.
#' @noRd
chk_extrapolate <- function(extrapolate) {
  if (identical(extrapolate, FALSE)) {
    return(invisible(extrapolate))
  }
  if (
    !is.numeric(extrapolate) ||
      !length(extrapolate) %in% c(1L, 2L) ||
      anyNA(extrapolate) ||
      any(!is.finite(extrapolate))
  ) {
    chk::abort_chk(
      "`extrapolate` must be FALSE, a finite upper limit, or a finite lower and upper pair."
    )
  }
  if (length(extrapolate) == 2L && extrapolate[1] >= extrapolate[2]) {
    chk::abort_chk(
      "`extrapolate` must name a lower limit below its upper limit."
    )
  }
  invisible(extrapolate)
}

#' Read the upper limit after checking it against the original grid
#' @param extrapolate The caller's limit.
#' @param base The unextended grid, starting at the control.
#' @return The upper limit, or `NULL` for `FALSE`.
#' @noRd
extrapolation_upper <- function(extrapolate, base, report_lower = TRUE) {
  chk_extrapolate(extrapolate)
  if (identical(extrapolate, FALSE)) {
    return(NULL)
  }
  if (length(extrapolate) == 2L) {
    if (extrapolate[1] > base[1]) {
      chk::abort_chk(
        "`extrapolate` cannot put its lower limit above the control concentration."
      )
    }
    if (report_lower) report_ignored_lower(extrapolate, base)
  }
  upper <- extrapolate[length(extrapolate)]
  if (upper < base[length(base)]) {
    chk::abort_chk(
      "`extrapolate` must not end inside the evaluated range, which ends at ",
      format(base[length(base)]),
      "."
    )
  }
  upper
}

#' Report a supplied lower limit that cannot extend below control
#' @param extrapolate The caller's limit.
#' @param base The original grid.
#' @return `NULL`, invisibly.
#' @noRd
report_ignored_lower <- function(extrapolate, base) {
  if (length(extrapolate) == 2L && extrapolate[1] < base[1]) {
    message(
      "The search begins at the control concentration, ",
      format(base[1]),
      "; the lower `extrapolate` limit has no effect below it."
    )
  }
  invisible(NULL)
}

#' Append nodes at the original spacing, ending at the exact limit
#' @param base The original increasing grid.
#' @param upper A finite limit at or above its last node.
#' @return The extended grid.
#' @noRd
append_grid_values <- function(base, upper) {
  if (upper == base[length(base)]) {
    return(base)
  }
  step <- (base[length(base)] - base[1]) / (length(base) - 1L)
  needed <- (upper - base[length(base)]) / step
  if (!is.finite(needed) || needed > 20000) {
    chk::abort_chk(
      "This extrapolation would add more than 20,000 grid points. Use a shorter limit or a lower resolution."
    )
  }
  above <- base[length(base)] + step * seq_len(floor(needed))
  c(base, above[above < upper], upper)
}

#' Extend a recorded-scale prediction grid
#' @param base The original grid.
#' @param extrapolate The caller's limit.
#' @return The grid, with a temporary `original_range` marker when extended.
#' @noRd
extend_prediction_grid <- function(base, extrapolate) {
  upper <- extrapolation_upper(extrapolate, base)
  if (is.null(upper)) {
    return(effect_grid_values(base))
  }
  if (upper == base[length(base)]) {
    return(effect_grid_values(base))
  }
  out <- append_grid_values(base, upper)
  attr(out, "original_range") <- range(base)
  effect_grid_values(out)
}

#' Add requested concentrations to an evaluated grid
#' @noRd
effect_grid_values <- function(grid) {
  # effect_at() sets this value only while predicting the same draws at x.
  at <- .effect_at_state$x
  if (is.null(at)) {
    return(grid)
  }
  within <- at[at >= grid[1L] & at <= utils::tail(grid, 1L)]
  original_range <- attr(grid, "original_range")
  out <- sort(unique(c(as.numeric(grid), within)))
  attr(out, "original_range") <- original_range
  out
}

#' Remove the temporary grid marker after metadata has been built
#' @param x_vec A prediction grid.
#' @return The grid without `original_range`.
#' @noRd
unmark_prediction_grid <- function(x_vec) {
  if (is.list(x_vec)) {
    return(lapply(x_vec, unmark_prediction_grid))
  }
  attr(x_vec, "original_range") <- NULL
  x_vec
}

#' Count the lower span when limiting an NSEC search
#' @param pred The extended prediction object.
#' @param object The fitted model.
#' @param extrapolate The caller's limit.
#' @param resolution The caller's original grid resolution.
#' @return `NULL`, invisibly, or an error beyond the node cap.
#' @noRd
check_nsec_extension_size <- function(pred, object, extrapolate, resolution) {
  if (is.list(pred$x_vec)) {
    for (i in seq_along(pred$x_vec)) {
      part <- pred
      part$x_vec <- curve_grid(pred, i)
      part$meta <- curve_meta(pred$meta, i)
      level <- object
      if (inherits(object, "bayesnecgroupfit")) {
        name <- if (is.null(pred$meta$population_group)) {
          as.character(pred$keys$group[i])
        } else {
          pred$meta$population_group[i]
        }
        level <- object$fits[[name]]
      }
      check_nsec_extension_size(part, level, extrapolate, resolution)
    }
    return(invisible(NULL))
  }
  if (
    !is.numeric(extrapolate) ||
      length(extrapolate) != 2L ||
      extrapolate[1] >= pred$meta$x_control
  ) {
    return(invisible(NULL))
  }
  axis <- attr(pred$x_vec, "fitted_axis")
  if (is.null(axis)) {
    original_upper <- if (is.null(pred$meta$x_original_range)) {
      max(pred$x_vec)
    } else {
      pred$meta$x_original_range[2]
    }
    step <- (original_upper - pred$meta$x_control) / (resolution - 1L)
    span <- pred$meta$x_control -
      extrapolate[1] +
      max(pred$x_vec) -
      original_upper
  } else {
    inline <- bnec_inline_call(object)
    x_var <- pred$meta$x_var
    forward <- function(x) {
      as.numeric(eval(
        inline$call,
        envir = stats::setNames(list(x), x_var),
        enclos = environment(inline$formula)
      ))
    }
    direction <- sign(diff(forward(pred$x_vec[c(1, resolution)])))
    lower <- direction * forward(extrapolate[1])
    step <- (axis$values[resolution] - axis$values[1]) / (resolution - 1L)
    span <- axis$values[1] -
      lower +
      utils::tail(axis$values, 1) -
      axis$values[resolution]
  }
  if (!is.finite(span / step) || span / step > 20000) {
    chk::abort_chk(
      "This extrapolation would add more than 20,000 grid points. Use a shorter limit or a lower resolution."
    )
  }
  invisible(NULL)
}
