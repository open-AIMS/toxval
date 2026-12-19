#' Share of toxicity estimates above a threshold
#'
#' Compare the realisations of an ECx or NSEC with a threshold concentration.
#' The comparison is strict: a realisation equal to `threshold` does not exceed
#' it. The result has one row for each row returned by [ecx()] or [nsec()],
#' including each requested direction, type and group. By default, both
#' directions are included.
#'
#' @param object A fitted model accepted by [ecx()] or [nsec()], or a
#'   [toxval_pred] whose prediction grid has already been built.
#' @param threshold One finite numeric concentration, on the scale that
#'   `ecx()` or `nsec()` returns after `xform`.
#' @param estimate The estimate to compare: `"nsec"` (the default) or `"ecx"`.
#'   `"nec"` is not supported because toxval has no NEC estimator.
#' @param ... Arguments passed to [ecx()] or [nsec()], including `direction`,
#'   `proportion`, `type`, `xform`, `extrapolate`, and prediction and bootstrap
#'   settings.
#'   `draws` is set to `TRUE` internally and must not be supplied.
#'
#' @details A finite realisation exceeds the threshold when its value is
#' strictly greater. A realisation censored above the evaluated range is known
#' to exceed a threshold below that range's upper bound. At or above that bound
#' its side of the threshold is unknown. A realisation censored below the
#' range does not exceed a threshold at or above its lower bound. Below that
#' bound its side is unknown. `prob_lower` and `prob_upper` count an unknown
#' realisation as not exceeding and exceeding, respectively. `prob` is `NA`
#' when these bounds differ. Excluded realisations are omitted from `n_draws`.
#' A decreasing `xform` reverses the censoring ends.
#'
#' For Bayesian fits, `prob` is a posterior probability. For `drc` and `glm`
#' fits, including a set of `drc` fits, it is a bootstrap proportion,
#' approximately a one-sided confidence level, and is not a posterior
#' probability or a *p*-value. The tibble header names the realisation source.
#' Extending the grid with `extrapolate` may resolve censored realisations.
#'
#' A threshold exactly at a transformed range bound can fall on either side of
#' it through floating-point rounding. An undecided probability gives one
#' warning with the number of affected rows and suggests a wider `x_range` or
#' `extrapolate` limit.
#'
#' @return A `toxval` tibble. `metric` is `"exceedance"`, and `estimate_type`
#' identifies the ECx or NSEC compared. `threshold` is the supplied value.
#' `prob` is the share of realisations strictly above it, or `NA` when
#' censoring prevents one value. `prob_lower` and `prob_upper` are the smallest
#' and largest shares consistent with the censoring bounds. `n_above` and
#' `n_below` count realisations censored at the upper and lower transformed
#' bounds. `n_draws` is the number of realisations included in the comparison,
#' excluding those with no value. The `estimate`, `conf.low` and `conf.high`
#' columns repeat the probability and its bounds for the common `toxval`
#' tibble interface. An exceedance tibble cannot bind with an ECx or NSEC
#' tibble. The estimator's direction, group, response and argument columns
#' are retained where present.
#'
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#' exceedance(fit, threshold = 2, estimate = "ecx", n_boot = 30, seed = 42)
#'
#' @export
exceedance <- function(object, threshold, estimate = c("nsec", "ecx"), ...) {
  chk::chk_number(threshold)
  if (!is.finite(threshold)) {
    chk::abort_chk("`threshold` must be finite.")
  }
  if (identical(estimate, "nec")) {
    chk::abort_chk(
      "`estimate = \"nec\"` is not supported; toxval has no NEC estimator."
    )
  }
  estimate_name <- match.arg(estimate)
  dots <- list(...)
  if ("draws" %in% names(dots)) {
    chk::abort_chk(
      "`draws` is set to TRUE by exceedance() and must not be supplied."
    )
  }
  capture <- new.env(parent = emptyenv())
  result <- withr::with_options(
    list(toxval.exceedance_capture = capture),
    do.call(
      switch(estimate_name, ecx = ecx, nsec = nsec),
      c(list(object = object, draws = TRUE), dots)
    )
  )
  settings <- attr(result, "settings")
  bounds <- capture$bounds
  if (
    length(bounds) != nrow(result) ||
      any(vapply(bounds, function(x) length(x) != 2L || anyNA(x), logical(1)))
  ) {
    chk::abort_chk("The estimator did not retain the evaluated range bounds.")
  }
  probabilities <- Map(
    exceedance_row,
    result$draws,
    capture$censoring,
    lower = vapply(bounds, `[[`, numeric(1), 1L),
    upper = vapply(bounds, `[[`, numeric(1), 2L),
    threshold = threshold
  )
  probabilities <- dplyr::bind_rows(probabilities)
  undecided <- is.na(probabilities$prob) &
    probabilities$n_draws > 0 &
    probabilities$prob_lower < probabilities$prob_upper
  if (any(undecided)) {
    n <- sum(undecided)
    warning(
      n,
      if (n == 1) " row has" else " rows have",
      " an undecided exceedance probability because the threshold is at or ",
      "beyond an evaluated range bound; widen `x_range` or use `extrapolate`.",
      call. = FALSE
    )
  }
  identifiers <- result[intersect(
    c(
      "direction",
      "group",
      "response",
      "proportion",
      "sig_val",
      "type",
      "anchor"
    ),
    names(result)
  )]
  out <- dplyr::bind_cols(
    tibble::tibble(metric = "exceedance"),
    identifiers[intersect(
      c("direction", "group", "response"),
      names(identifiers)
    )],
    tibble::tibble(
      estimate = probabilities$prob,
      conf.low = probabilities$prob_lower,
      conf.high = probabilities$prob_upper,
      estimate_type = estimate_name
    ),
    identifiers[setdiff(
      names(identifiers),
      c("direction", "group", "response")
    )],
    probabilities
  )
  settings$exceedance <- TRUE
  out <- tibble::new_tibble(
    as.list(out),
    nrow = nrow(out),
    settings = settings,
    class = "toxval"
  )
  validate_toxval(out)
  out
}

#' Compare one row of realisations with a threshold
#' @param draws The estimator's per-realisation tibble.
#' @param censored The per-realisation censoring flags.
#' @param threshold,lower,upper The threshold and transformed grid bounds.
#' @return A one-row tibble of probabilities and censoring counts.
#' @noRd
exceedance_row <- function(draws, censored, threshold, lower, upper) {
  value <- draws$value.draw
  above <- censored & value == Inf
  below <- censored & value == -Inf
  kept <- !is.na(value) | censored
  lo <- hi <- value
  lo[above] <- upper
  hi[above] <- Inf
  lo[below] <- -Inf
  hi[below] <- lower
  n_draws <- sum(kept)
  if (n_draws == 0L) {
    prob_lower <- prob_upper <- NA_real_
  } else {
    prob_lower <- mean(lo[kept] > threshold)
    prob_upper <- mean(hi[kept] > threshold)
  }
  tibble::tibble(
    threshold = threshold,
    prob = if (isTRUE(prob_lower == prob_upper)) prob_lower else NA_real_,
    prob_lower = prob_lower,
    prob_upper = prob_upper,
    n_above = sum(above),
    n_below = sum(below),
    n_draws = n_draws
  )
}
