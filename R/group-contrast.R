#' Compare two groups of one fitted concentration-response model
#'
#' `group_contrast()` compares an ECx or NSEC between two groups whose
#' realisations are aligned within one fit. It takes a grouped fit and the
#' arguments of [ecx()] or [nsec()], including `direction`, or a `toxval`
#' result made with `draws = TRUE`. The first group is the numerator of the
#' ratio and the first term of the difference.
#'
#' @details
#' Each ratio and difference is calculated from values at the same posterior
#' draw or bootstrap replicate. For population groups with observed levels,
#' each group's mixture retains that draw position. Shared level keys are
#' assigned together where possible; unmatched keys are assigned independently.
#' For a `bayesnecgroupfit`, the level posteriors were fitted separately, so
#' `group_contrast()` pairs their realisations by draw index. For a
#' `bayesnecjointfit`, the same index refers to one draw of the joint posterior.
#' A censored estimate lies beyond the evaluated
#' concentration range. It is `Inf` after an increasing `xform` and `-Inf`
#' after a decreasing one. On a positive transformed scale, a censored
#' numerator puts a ratio in its upper tail; a censored denominator puts it
#' at its lower bound. The difference
#' follows subtraction, so its tails reverse under a decreasing `xform`.
#' A pair in which both estimates are censored has no determined contrast and
#' is excluded. Exclusion of either source estimate takes precedence over
#' censoring. Ratio and difference have separate `censored` and `excluded`
#' shares because a zero denominator excludes the ratio but can leave a
#' valid difference. Quantiles use observed order statistics when a contrast
#' has censored draws and interpolated quantiles otherwise. A censored
#' interval limit warns and remains at its bound because a `toxval` result
#' does not retain the transformed search boundary.
#'
#' `xform` is applied to each realisation by [ecx()] or [nsec()] before the
#' ratio and difference are calculated. A ratio is meaningful only when both
#' transformed concentrations are positive. With `xform = log`, the ratio
#' divides two log concentrations: it changes sign if the original
#' concentrations straddle 1 and is infinite when the denominator
#' concentration is 1. On a log scale, use the difference, which is the log
#' of the ratio of the original concentrations. A supplied `toxval` result
#' already contains transformed draws, so `xform` cannot be supplied again.
#'
#' A pooled result cannot be compared because its rows no longer identify
#' each fitted group. The supported fits are grouped `brmsfit`, `drc`, `glm`,
#' `bayesnecfit`, `bayesmanecfit`, `bayesnecgroupfit`, `bayesnecjointfit`
#' and `bayesnechurdlefit`
#' objects, and lists of grouped `drc` fits.
#' A [toxval_pred] made from one of these fits can also be supplied.
#' Groups with different `sig_val` values cannot be contrasted without one
#' common value.
#'
#' @param object A supported grouped fit, a grouped [toxval_pred], or a
#'   `toxval` result made with `draws = TRUE` and `pool = "none"`.
#' @param groups Two distinct group names in numerator, denominator order.
#' @param metric `"ecx"` (the default) or `"nsec"` for a fit. For a `toxval`
#'   result, the metric is read from its rows.
#' @param ... Named arguments passed to [ecx()] or [nsec()] for a fit,
#'   including `group_var` and `direction`. `draws` and `pool` are set internally.
#' @param prob_vals The central, lower and upper quantile probabilities.
#' @param xform A monotone function applied to each group realisation before
#'   comparison. Supply this with a fit, not with a `toxval` result.
#'
#' @return A `toxval` tibble with one row per direction, proportion (for an
#'   ECx), response (if present) and `contrast` (`"ratio"` or
#'   `"difference"`). `group_numerator` and `group_denominator` state the
#'   order. `estimate`, `conf.low` and `conf.high` give the contrast's
#'   `prob_vals` quantiles. `censored` and `excluded` are shares of all paired
#'   realisations for that contrast. `draws` contains `.draw` and `value.draw`.
#'   The printed header shows the model class, resolution and number of
#'   realisations. The run settings also record that this is a group contrast,
#'   so it cannot be combined with an [ecx()] or [nsec()] result.
#'
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(
#'   DryMatter ~ Dose,
#'   curveid = Herbicide,
#'   data = drc::S.alba,
#'   fct = drc::LL.4()
#' )
#' group_contrast(
#'   fit, c("Bentazone", "Glyphosate"),
#'   group_var = "Herbicide", n_boot = 100, seed = 42
#' )
#' }
#'
#' @export
group_contrast <- function(
  object,
  groups,
  metric = "ecx",
  ...,
  prob_vals = c(0.5, 0.025, 0.975),
  xform = identity
) {
  chk_prob_vals(prob_vals)
  if (
    !is.character(groups) ||
      length(groups) != 2L ||
      anyNA(groups) ||
      any(!nzchar(groups)) ||
      groups[1] == groups[2]
  ) {
    chk::abort_chk("`groups` must name two distinct fitted groups in order.")
  }
  chk::chk_function(xform)
  dots <- list(...)
  if (inherits(object, "toxval")) {
    if (length(dots) || !missing(xform)) {
      chk::abort_chk(
        "A `toxval` result already contains its metric draws; do not supply fit arguments or `xform`."
      )
    }
    result <- object
    if (
      !missing(metric) &&
        (!is.character(metric) ||
          length(metric) != 1L ||
          !identical(metric, unique(result$metric)))
    ) {
      chk::abort_chk("`metric` must match the `toxval` result.")
    }
  } else {
    if (
      !is.character(metric) ||
        length(metric) != 1L ||
        is.na(metric) ||
        !metric %in% c("ecx", "nsec")
    ) {
      chk::abort_chk("`metric` must be 'ecx' or 'nsec'.")
    }
    if (
      length(dots) &&
        (is.null(names(dots)) || any(!nzchar(names(dots))))
    ) {
      chk::abort_chk("All fit arguments in `...` must be named.")
    }
    if (any(c("draws", "pool", "prob_vals", "xform") %in% names(dots))) {
      chk::abort_chk(
        "`draws`, `pool`, `prob_vals` and `xform` are set by `group_contrast()`."
      )
    }
    if (
      !inherits(
        object,
        c(
          "brmsfit",
          "drc",
          "glm",
          "bayesnecfit",
          "bayesmanecfit",
          "bayesnecgroupfit",
          "bayesnecjointfit",
          "bayesnechurdlefit",
          "toxval_pred"
        )
      ) &&
        !(is.list(object) &&
          length(object) &&
          all(vapply(object, inherits, logical(1), "drc")))
    ) {
      chk::abort_chk(
        "`group_contrast()` needs a grouped `brmsfit`, `drc`, `glm` or `bayesnec` fit, a list of grouped `drc` fits, or their `toxval_pred`."
      )
    }
    result <- do.call(
      if (metric == "ecx") ecx else nsec,
      c(
        list(
          object = object,
          draws = TRUE,
          pool = "none",
          prob_vals = prob_vals,
          xform = xform
        ),
        dots
      )
    )
  }
  if (
    length(unique(result$metric)) != 1L ||
      !result$metric[1] %in% c("ecx", "nsec")
  ) {
    chk::abort_chk("`object` must contain one ECx or NSEC metric.")
  }
  if (!"group" %in% names(result)) {
    chk::abort_chk("`object` must contain grouped curves.")
  }
  if (
    !"pool" %in% names(result) ||
      anyNA(result$pool) ||
      any(result$pool != "none")
  ) {
    chk::abort_chk("A pooled result cannot be compared; use `pool = 'none'`.")
  }
  if (!"draws" %in% names(result)) {
    chk::abort_chk("A `toxval` result must have `draws = TRUE`.")
  }
  if (!all(c("censored", "excluded") %in% names(result))) {
    chk::abort_chk("A `toxval` result needs `censored` and `excluded` columns.")
  }
  available <- unique(as.character(result$group))
  if (length(available) < 2L) {
    chk::abort_chk("`object` must contain at least two fitted groups.")
  }
  if (!all(groups %in% available)) {
    chk::abort_chk(
      "`groups` must name groups in the fit: ",
      paste(available, collapse = ", "),
      "."
    )
  }
  if ("sig_val" %in% names(result)) {
    selected <- result$sig_val[as.character(result$group) %in% groups]
    if (length(unique(selected)) > 1L) {
      chk::abort_chk(
        "The selected groups use different `sig_val` values; supply `sig_val` for a fit, or recompute a `toxval` result with one `sig_val`."
      )
    }
  }
  key_cols <- intersect(c("group", "response"), names(result))
  keys <- unique(result[key_cols])
  paired <- collect_group_realisations(result, keys)
  out <- list()
  censored_limits <- logical()
  for (rows in paired) {
    first <- rows[match(groups[1], as.character(rows$group)), ]
    second <- rows[match(groups[2], as.character(rows$group)), ]
    a <- first$draws[[1]]
    b <- second$draws[[1]]
    if (
      !identical(a$.draw, b$.draw) &&
        identical(attr(result, "settings")$source_class, "bayesnecgroupfit")
    ) {
      paired_draws <- intersect(a$.draw, b$.draw)
      a <- a[match(paired_draws, a$.draw), , drop = FALSE]
      b <- b[match(paired_draws, b$.draw), , drop = FALSE]
    }
    if (!identical(a$.draw, b$.draw)) {
      chk::abort_chk("The selected groups must have aligned `.draw` values.")
    }
    av <- a$value.draw
    bv <- b$value.draw
    if (length(av) != length(bv) || length(av) == 0L) {
      chk::abort_chk("The selected groups must have aligned realisations.")
    }
    a_censored <- contrast_source_censored(av, first$censored)
    b_censored <- contrast_source_censored(bv, second$censored)
    # An excluded source or two censored sources cannot identify either contrast.
    pair_excluded <- is.na(av) | is.na(bv) | (a_censored & b_censored)
    ratio <- av / bv
    difference <- av - bv
    ratio_excluded <- pair_excluded | (!b_censored & bv == 0) | is.nan(ratio)
    difference_excluded <- pair_excluded | is.nan(difference)
    for (contrast in c("ratio", "difference")) {
      values <- if (contrast == "ratio") ratio else difference
      excluded <- if (contrast == "ratio") {
        ratio_excluded
      } else {
        difference_excluded
      }
      censored <- (a_censored | b_censored) & !excluded
      values[excluded] <- NA_real_
      summary <- contrast_quantiles(
        values,
        censored,
        excluded,
        prob_vals,
        !is.na(first$estimate) && !is.na(second$estimate)
      )
      # Keep the estimate columns before the descriptors, as in ecx() and
      # nsec() results, so that a printed result shows them.
      row <- first[intersect(
        c("metric", "direction", "response"),
        names(first)
      )]
      row$contrast <- contrast
      row$estimate <- summary$quantiles[1]
      row$conf.low <- summary$quantiles[2]
      row$conf.high <- summary$quantiles[3]
      for (col in intersect(
        c("proportion", "sig_val", "type", "anchor"),
        names(first)
      )) {
        row[[col]] <- first[[col]]
      }
      row$group_numerator <- groups[1]
      row$group_denominator <- groups[2]
      row$censored <- mean(censored)
      row$excluded <- mean(excluded)
      row$draws <- list(tibble::tibble(.draw = a$.draw, value.draw = values))
      out[[length(out) + 1L]] <- row
      censored_limits <- c(censored_limits, summary$censored_limit)
    }
  }
  output <- dplyr::bind_rows(out)
  warn_excluded <- output$excluded > 0 & output$excluded < 1
  pair_cols <- intersect(
    c(
      "metric",
      "response",
      "proportion",
      "sig_val",
      "type",
      "anchor",
      "contrast"
    ),
    names(output)
  )
  for (indices in vctrs::vec_group_loc(output[pair_cols])$loc) {
    if (all(output$excluded[indices] == 1)) {
      warn_excluded[indices] <- TRUE
    }
  }
  excluded_rows <- sum(warn_excluded)
  n_censored_limits <- sum(censored_limits)
  if (n_censored_limits || excluded_rows) {
    messages <- character()
    if (n_censored_limits) {
      share <- format_share_range(output$censored[censored_limits])
      messages <- c(
        messages,
        paste0(
          n_censored_limits,
          if (n_censored_limits == 1L) " row has" else " rows have",
          " a reported interval limit among censored contrasts (",
          share,
          if (n_censored_limits == 1L) {
            " of paired realisations)"
          } else {
            " of paired realisations per row)"
          },
          "; see the `censored` column. Consider a wider `x_range` or higher `extrapolate` limit."
        )
      )
    }
    if (excluded_rows) {
      share <- format_share_range(output$excluded[warn_excluded])
      messages <- c(
        messages,
        paste0(
          excluded_rows,
          if (excluded_rows == 1L) " row has" else " rows have",
          " excluded paired realisations (",
          share,
          if (excluded_rows == 1L) ")" else " per row)",
          "; see the `excluded` column."
        )
      )
    }
    warning(paste(messages, collapse = "\n"), call. = FALSE)
  }
  settings <- attr(result, "settings")
  settings$contrast <- "group_contrast"
  output <- tibble::new_tibble(output, settings = settings, class = "toxval")
  validate_toxval(output)
  output
}

#' Identify the censored tail in a row of transformed source realisations
#' @param values Transformed source realisations.
#' @param share The row's censored share.
#' @return A logical vector identifying censored source realisations.
#' @noRd
contrast_source_censored <- function(values, share) {
  n_censored <- round(share * length(values))
  if (n_censored == 0L) {
    return(rep(FALSE, length(values)))
  }
  upper <- !is.na(values) & values == Inf
  lower <- !is.na(values) & values == -Inf
  matches <- c(sum(upper) == n_censored, sum(lower) == n_censored)
  if (sum(matches) != 1L) {
    chk::abort_chk(
      "The source draws do not identify one censored tail; compare a result with distinguishable censored values."
    )
  }
  if (matches[1]) upper else lower
}

#' Summarise one paired contrast and identify censored reported limits
#' @param values Paired values, with excluded values set to `NA`.
#' @param censored,excluded Classification of each pair.
#' @param prob_vals The central, lower and upper probabilities.
#' @param has_estimate Whether both source estimates are available.
#' @return Quantiles and a flag for a reported censored limit.
#' @noRd
contrast_quantiles <- function(
  values,
  censored,
  excluded,
  prob_vals,
  has_estimate
) {
  if (!has_estimate || all(excluded)) {
    return(list(quantiles = rep(NA_real_, 3L), censored_limit = FALSE))
  }
  quantiles <- as.numeric(stats::quantile(
    values[!excluded],
    prob_vals,
    names = FALSE,
    type = if (any(censored)) 1 else 7
  ))
  censored_limit <- FALSE
  if (any(censored)) {
    kept <- which(!excluded)
    ordered <- kept[order(values[kept], censored[kept])]
    selected <- ordered[pmax(1L, ceiling(prob_vals * length(ordered)))]
    censored_limit <- any(censored[selected])
  }
  list(quantiles = quantiles, censored_limit = censored_limit)
}
