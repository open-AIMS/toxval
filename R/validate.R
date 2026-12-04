#' Check `type`
#'
#' Metric arguments are checked here so every model class gets the same checks;
#' predict-level arguments are checked by `toxval_predict()`.
#'
#' @noRd
chk_type <- function(type) {
  chk::chk_string(type, x_name = "`type`")
  chk::chk_subset(
    type,
    c("absolute", "relative", "relative_deviation", "range", "direct"),
    x_name = "`type`"
  )
  invisible(type)
}

#' Check the distinct types accepted by `ecx()` or `nsec()`
#'
#' @param allow_direct Whether `"direct"` is allowed by the metric.
#'
#' @noRd
chk_ecx_types <- function(type, allow_direct = TRUE) {
  if (length(type) == 1L) {
    chk::chk_string(type, x_name = "`type`")
  } else {
    chk::chk_character(type, x_name = "`type`")
    if (!length(type)) {
      chk::abort_chk("`type` must have at least one value.")
    }
    chk::chk_not_any_na(type, x_name = "`type`")
  }
  if (!allow_direct && "direct" %in% type) {
    chk::abort_chk(
      "`type` must not be 'direct' for an NSEC; the response value at the ",
      "NSEC is reported as `reference`."
    )
  }
  allowed <- c("absolute", "relative", "relative_deviation", "range")
  if (allow_direct) {
    allowed <- c(allowed, "direct")
  }
  if (length(type) == 1L) {
    chk::chk_subset(type, allowed, x_name = "`type`")
    return(invisible(type))
  }
  invalid <- unique(type[!type %in% allowed])
  if (length(invalid)) {
    chk::abort_chk(
      "`type` must match ",
      if (allow_direct) {
        "'absolute', 'direct', 'range', 'relative' or 'relative_deviation'"
      } else {
        "'absolute', 'range', 'relative' or 'relative_deviation'"
      },
      ", not ",
      chk::cc(invalid, conj = " or "),
      "."
    )
  }
  if (anyDuplicated(type)) {
    chk::abort_chk("`type` must contain distinct values.")
  }
  if ("direct" %in% type) {
    chk::abort_chk("`type = 'direct'` must be supplied alone.")
  }
  invisible(type)
}

#' Check `proportion`
#'
#' Capped at 1 under `range` and `relative`, where the reference cannot pass the
#' curve's extent or asymptote, but not under `absolute` or
#' `relative_deviation`. Several values give one row each.
#'
#' @noRd
chk_proportion <- function(proportion, type) {
  chk::chk_numeric(proportion, x_name = "`proportion`")
  if (!length(proportion)) {
    chk::abort_chk("`proportion` must have at least one value.")
  }
  chk::chk_not_any_na(proportion, x_name = "`proportion`")
  if (!all(is.finite(proportion))) {
    chk::abort_chk("`proportion` must be finite.")
  }
  chk::chk_gt(proportion, 0, x_name = "`proportion`")
  if (type %in% c("range", "relative")) {
    chk::chk_lte(proportion, 1, x_name = "`proportion`")
  }
  invisible(proportion)
}

#' Check `anchor`
#'
#' @noRd
chk_anchor <- function(anchor) {
  chk::chk_string(anchor, x_name = "`anchor`")
  chk::chk_subset(anchor, c("model", "component"), x_name = "`anchor`")
  invisible(anchor)
}

#' Check `sig_val`
#'
#' `sig_val` must lie in (0, 0.5) so that the decreasing (`sig_val`) and
#' increasing (`1 - sig_val`) references lie either side of the median control.
#'
#' @noRd
chk_sig_val <- function(sig_val) {
  chk::chk_number(sig_val, x_name = "`sig_val`")
  chk::chk_gt(sig_val, 0, x_name = "`sig_val`")
  chk::chk_lt(sig_val, 0.5, x_name = "`sig_val`")
  invisible(sig_val)
}

#' @noRd
chk_prob_vals <- function(prob_vals) {
  chk::chk_numeric(prob_vals, x_name = "`prob_vals`")
  chk::chk_length(prob_vals, 3L, x_name = "`prob_vals`")
  chk::chk_not_any_na(prob_vals, x_name = "`prob_vals`")
  chk::chk_range(prob_vals, c(0, 1), x_name = "`prob_vals`")
  if (prob_vals[2] > prob_vals[1] || prob_vals[1] > prob_vals[3]) {
    chk::abort_chk(
      "`prob_vals` must be the central, lower and upper quantiles, in that ",
      "order, not ",
      chk::cc(prob_vals, conj = " and "),
      "."
    )
  }
  invisible(prob_vals)
}
