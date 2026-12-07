#' Check the grouped-fit pooling method
#' @param pool One of the four pooling methods.
#' @return The selected method.
#' @noRd
chk_pool <- function(pool) {
  chk::chk_string(pool)
  chk::chk_subset(pool, c("none", "mixture", "mean_estimate", "mean_curve"))
  pool
}

#' Count fitted observations in the order of the grouped prediction keys
#' @param observed The grouping values of fitted observations.
#' @param keys The prediction keys.
#' @return Named whole-number counts, or `NULL` without groups.
#' @noRd
fitted_group_counts <- function(observed, keys) {
  if (!"group" %in% names(keys)) {
    return(NULL)
  }
  groups <- unique(as.character(keys$group))
  counts <- table(factor(as.character(observed), levels = groups))
  stats::setNames(as.numeric(counts), groups)
}

#' Observation counts in the fitted groups, in prediction order
#' @param object A fit or a prediction object.
#' @param pred Its prediction object.
#' @return Positive counts, one per fitted group.
#' @noRd
pool_group_counts <- function(object, pred) {
  groups <- unique(as.character(pred$keys$group))
  if (
    !inherits(object, "toxval_pred") &&
      !inherits(
        object,
        c("brmsfit", "drc", "glm", "bayesnecfit", "bayesmanecfit")
      ) &&
      !(is.list(object) && all(vapply(object, inherits, logical(1), "drc")))
  ) {
    chk::abort_chk(
      "`pool` is available for a grouped `brmsfit`, `drc`, `glm` or `bayesnec` fit, or a list of `drc` fits."
    )
  }
  counts <- pred$meta$group_counts
  if (is.null(counts)) {
    chk::abort_chk(
      "`pool` requires `meta$group_counts` in the grouped prediction object."
    )
  }
  counts <- counts[groups]
  if (
    length(counts) != length(groups) ||
      anyNA(counts) ||
      any(!is.finite(counts)) ||
      any(counts <= 0)
  ) {
    chk::abort_chk(
      "Every fitted group needs a positive observation count for `pool`."
    )
  }
  unname(counts)
}

#' Allocate the exact weighted number of realisations to each group
#' @param weights Positive observation counts.
#' @param n Number of aligned realisations.
#' @return Integer counts summing to `n`.
#' @noRd
mixture_counts <- function(weights, n) {
  expected <- n * weights / sum(weights)
  counts <- floor(expected)
  remainder <- n - sum(counts)
  if (remainder > 0L) {
    ord <- order(expected - counts, decreasing = TRUE)
    counts[ord[seq_len(remainder)]] <- counts[ord[seq_len(remainder)]] + 1L
  }
  as.integer(counts)
}

#' Assign each aligned realisation position to one fitted group
#' @param lengths Available realisations per group.
#' @param weights Positive observation counts.
#' @param n Number of positions to assign.
#' @param seed The fixed assignment seed.
#' @return Sorted integer positions, one vector per group.
#' @noRd
mixture_draw_indices <- function(lengths, weights, n, seed = 216) {
  if (n > min(lengths)) {
    stop(
      "A mixture cannot keep more draws than its shortest level holds.",
      call. = FALSE
    )
  }
  counts <- mixture_counts(weights, n)
  shuffled <- withr::with_seed(
    as.integer(seed %% .Machine$integer.max),
    sample.int(n),
    .rng_sample_kind = "Rejection"
  )
  owner <- factor(rep(seq_along(lengths), counts), levels = seq_along(lengths))
  unname(lapply(split(shuffled, owner), sort))
}

#' Assign observed levels with bayesnec's single-fit draw sequence
#' @param weights Positive observation counts in level order.
#' @param n Number of aligned draws.
#' @param seed Fixed seed used by bayesnec.
#' @return The selected level at each draw.
#' @noRd
observed_mixture_owner <- function(weights, n, seed = 216) {
  counts <- mixture_counts(weights, n)
  withr::with_seed(
    as.integer(seed),
    {
      # These discarded calls reproduce bayesnec's assignment sequence.
      sample.int(n)
      sample.int(n)
      permutation <- sample.int(n)
      owner <- integer(n)
      owner[permutation] <- rep(seq_along(weights), counts)
      owner
    },
    .rng_sample_kind = "Rejection"
  )
}

#' Assign levels in population groups while pairing shared level keys
#' @param spec Observed-level specification with population and group columns.
#' @param n Number of aligned draws.
#' @param seed The fixed assignment seed.
#' @return One level-index vector per population group, in group order.
#' @noRd
population_level_owners <- function(spec, n, seed = 216) {
  population <- as.character(spec$combinations[[spec$population_var]])
  groups <- unique(population)
  indices <- lapply(groups, function(group) which(population == group))
  weights <- lapply(indices, function(i) spec$counts[i])
  keys <- lapply(indices, function(i) {
    observed_level_labels(spec$combinations[i, spec$group_vars, drop = FALSE])
  })
  key_set <- unique(unlist(keys, use.names = FALSE))
  bytes <- key_set
  Encoding(bytes) <- "bytes"
  key_set <- key_set[order(bytes, method = "radix")]
  keys <- lapply(keys, match, table = key_set)
  left <- do.call(
    rbind,
    lapply(seq_along(groups), function(j) {
      mixture_counts(
        vapply(
          seq_along(key_set),
          function(k) {
            sum(weights[[j]][keys[[j]] == k])
          },
          numeric(1)
        ),
        n
      )
    })
  )
  out <- withr::with_seed(
    as.integer(seed),
    {
      position <- sample.int(n)
      key_at <- matrix(0L, nrow = n, ncol = length(groups))
      repeat {
        holders <- colSums(left > 0L)
        matched <- 0L
        for (k in order(-holders, seq_along(key_set))) {
          who <- which(left[, k] > 0L)
          if (length(who) < 2L) {
            next
          }
          free <- position[rowSums(key_at[position, who, drop = FALSE]) == 0L]
          take <- free[seq_len(min(left[who, k], length(free)))]
          key_at[take, who] <- k
          left[who, k] <- left[who, k] - length(take)
          matched <- matched + length(take)
        }
        if (matched == 0L) break
      }
      lapply(seq_along(groups), function(j) {
        open <- which(key_at[, j] == 0L)
        key_at[open[sample.int(length(open))], j] <-
          rep(seq_along(key_set), left[j, ])
        combination <- integer(n)
        for (k in seq_along(key_set)) {
          draws <- which(key_at[, j] == k)
          if (!length(draws)) {
            next
          }
          own <- which(keys[[j]] == k)
          counts <- mixture_counts(weights[[j]][own], length(draws))
          combination[draws[sample.int(length(draws))]] <- rep(own, counts)
        }
        combination
      })
    },
    .rng_sample_kind = "Rejection"
  )
  stats::setNames(out, groups)
}

#' Match each group's rows on the other keys and metric settings
#' @param rows Rows whose per-group realisations share draw positions.
#' @param keys The prediction keys with a `group` column.
#' @return A list of row tables, one per combination other than group. Within
#'   each table, rows follow the group order of `keys` and their list-column
#'   realisations remain aligned by draw.
#' @noRd
collect_group_realisations <- function(rows, keys) {
  groups <- unique(as.character(keys$group))
  match_cols <- intersect(
    c(
      setdiff(names(keys), "group"),
      "direction",
      "proportion",
      "sig_val",
      "type",
      "anchor"
    ),
    names(rows)
  )
  locations <- if (length(match_cols)) {
    vctrs::vec_group_loc(rows[match_cols])$loc
  } else {
    list(seq_len(nrow(rows)))
  }
  lapply(locations, function(loc) {
    group_rows <- rows[loc, , drop = FALSE]
    order <- match(groups, as.character(group_rows$group))
    if (length(loc) != length(groups) || anyNA(order)) {
      chk::abort_chk(
        "Every combination of prediction keys must contain each fitted group once."
      )
    }
    group_rows[order, , drop = FALSE]
  })
}

#' Pool group rows while retaining each realisation's classification
#' @param rows Aligned rows from `compute_ecx()` or `compute_nsec()`.
#' @param pred The grouped prediction object.
#' @param counts Observation counts in key order.
#' @param pool `"mixture"` or `"mean_estimate"`.
#' @param xform The concentration transformation.
#' @return Rows suitable for `summarise_metric()`.
#' @noRd
pool_metric_rows <- function(
  rows,
  pred,
  counts,
  pool,
  xform,
  owner_seed = 216
) {
  n_group <- length(counts)
  n <- pred$meta$n_realisation
  row_sets <- collect_group_realisations(rows, pred$keys)
  weights <- counts / sum(counts)
  censored_at <- if (xform_decreasing(xform, curve_grid(pred, 1L))) {
    -Inf
  } else {
    Inf
  }
  slots <- if (pool == "mixture" && !isTRUE(pred$meta$observed_levels)) {
    mixture_draw_indices(rep(n, n_group), counts, n)
  }
  owner <- if (pool == "mixture") {
    if (isTRUE(pred$meta$observed_levels)) {
      if (is.null(pred$meta$observed_owner)) {
        observed_mixture_owner(counts, n, owner_seed)
      } else {
        pred$meta$observed_owner
      }
    } else {
      rep(seq_len(n_group), lengths(slots))[order(unlist(
        slots,
        use.names = FALSE
      ))]
    }
  }
  label <- if (n_group == 1L) as.character(pred$keys$group[1]) else "pooled"

  no_overlap <- any(vapply(
    row_sets,
    function(group_rows) {
      max(vapply(
        group_rows$.curve,
        function(i) min(curve_grid(pred, i)),
        numeric(1)
      )) >=
        min(vapply(
          group_rows$.curve,
          function(i) max(curve_grid(pred, i)),
          numeric(1)
        ))
    },
    logical(1)
  ))
  if (no_overlap) {
    warning(
      "The observed levels or groups have no overlapping ",
      if (is.null(pred$meta$x_original_range)) "tested" else "evaluated",
      " predictor ranges; pooled estimates cannot be read on a common range. Consider `x_control = \"shared\"`, a numeric `x_control`, or `pool = \"none\".",
      call. = FALSE
    )
  }

  out <- lapply(row_sets, function(group_rows) {
    bounds <- c(
      max(vapply(
        group_rows$.curve,
        function(i) min(curve_grid(pred, i)),
        numeric(1)
      )),
      min(vapply(
        group_rows$.curve,
        function(i) max(curve_grid(pred, i)),
        numeric(1)
      ))
    )
    summaries <- lapply(seq_len(n_group), function(g) {
      curve <- group_rows$.curve[g]
      summarise_row(
        group_rows[g, ],
        curve_meta(pred$meta, curve)$x_control,
        max(curve_grid(pred, curve)),
        c(0.5, 0.025, 0.975),
        xform,
        censored_at
      )
    })
    classified <- lapply(summaries, `[[`, "classified")
    combine <- function(values) {
      values <- do.call(cbind, values)
      if (pool == "mixture") {
        values[cbind(seq_len(n), owner)]
      } else {
        as.vector(values %*% weights)
      }
    }
    placed <- combine(lapply(summaries, function(s) s$draws$value.draw))
    excluded <- do.call(cbind, lapply(classified, `[[`, "excluded"))
    censored <- do.call(cbind, lapply(classified, `[[`, "censored"))
    crossed <- do.call(cbind, lapply(classified, `[[`, "crossed"))
    lower_limit <- xform(bounds[1])
    upper_limit <- xform(bounds[2])
    placed_by_group <- do.call(
      cbind,
      lapply(summaries, function(s) s$draws$value.draw)
    )
    beyond <- if (censored_at > 0) {
      placed_by_group > upper_limit
    } else {
      placed_by_group < upper_limit
    }
    below_by_group <- if (censored_at > 0) {
      placed_by_group < lower_limit
    } else {
      placed_by_group > lower_limit
    }
    beyond[is.na(beyond)] <- FALSE
    below_by_group[is.na(below_by_group)] <- FALSE
    censored <- censored | beyond | below_by_group
    lower_groups <- as.character(group_rows$group)[vapply(
      group_rows$.curve,
      function(i) min(curve_grid(pred, i)) == bounds[1],
      logical(1)
    )]
    if (pool == "mixture") {
      placed_by_group[beyond] <- censored_at
      placed_by_group[below_by_group] <- -censored_at
      placed <- placed_by_group[cbind(seq_len(n), owner)]
      below <- below_by_group[cbind(seq_len(n), owner)]
      excluded <- excluded[cbind(seq_len(n), owner)]
      censored <- censored[cbind(seq_len(n), owner)]
      crossed <- crossed[cbind(seq_len(n), owner)]
    } else {
      excluded <- rowSums(excluded) > 0
      above <- rowSums(censored & !below_by_group) > 0
      below <- rowSums(below_by_group) > 0
      # Opposite-end censoring leaves no ordered bound for the weighted mean.
      opposite <- above & below & !excluded
      excluded <- excluded | opposite
      below <- below & !excluded
      censored <- (above | below) & !excluded
      crossed <- rowSums(crossed) > 0
      placed[excluded] <- NA_real_
      placed[above & !excluded] <- censored_at
      placed[below & !excluded] <- -censored_at
    }
    row <- group_rows[1, ]
    row$.curve <- NA_integer_
    row$group <- factor(label, levels = label)
    row$pool <- pool
    row$control[[1]] <- combine(lapply(group_rows$control, rep_len, n))
    row$reference <- list(combine(lapply(group_rows$reference, rep_len, n)))
    row$asymptote[[1]] <- combine(lapply(group_rows$asymptote, rep_len, n))
    row$draws[[1]] <- placed
    if ("ecnsec" %in% names(row)) {
      row$ecnsec[[1]] <- combine(lapply(classified, `[[`, "ecnsec"))
    }
    row$pool_state <- list(list(
      excluded = excluded,
      censored = censored,
      below = below,
      lower_limit = lower_limit,
      bounds = bounds,
      lower_groups = lower_groups,
      lower_censored = any(below & !excluded),
      no_overlap = bounds[1] >= bounds[2],
      opposite_excluded = if (pool == "mean_estimate") {
        opposite
      } else {
        rep(FALSE, n)
      },
      has_crossing = any(crossed & !excluded & !censored)
    ))
    row
  })
  dplyr::bind_rows(out)
}

#' Pool observed levels within each population group
#' @param rows Aligned metric rows for the observed levels.
#' @param pred Their prediction object.
#' @param pool Requested pooling across population groups.
#' @param xform Concentration transformation.
#' @return Per-group mixture rows, or one row pooled across those groups.
#' @noRd
pool_population_rows <- function(rows, pred, pool, xform) {
  population <- pred$meta$population_group
  labels <- unique(population)
  out <- lapply(seq_along(labels), function(j) {
    label <- labels[j]
    indices <- which(population == label)
    subpred <- pred
    subpred$keys <- pred$keys[indices, , drop = FALSE]
    subpred$keys$group <- factor(
      as.character(subpred$keys$group),
      levels = as.character(subpred$keys$group)
    )
    subrows <- rows[
      as.character(rows$group) %in% as.character(subpred$keys$group),
      ,
      drop = FALSE
    ]
    counts <- pred$meta$group_counts[as.character(subpred$keys$group)]
    subpred$meta$observed_owner <- if (is.null(pred$meta$population_owner)) {
      NULL
    } else {
      pred$meta$population_owner[[label]]
    }
    pooled <- pool_metric_rows(
      subrows,
      subpred,
      unname(counts),
      "mixture",
      xform,
      owner_seed = 216 + j - 1L
    )
    pooled$group <- factor(label, levels = labels)
    pooled$pool <- "mixture"
    pooled
  })
  inner <- dplyr::bind_rows(out)
  if (pool == "none") {
    inner$pool <- "none"
    return(inner)
  }
  population_counts <- stats::setNames(
    vapply(
      labels,
      function(label) {
        sum(pred$meta$group_counts[population == label])
      },
      numeric(1)
    ),
    labels
  )
  bounds <- lapply(out, function(part) part$pool_state[[1]]$bounds)
  outer <- pred
  outer$keys <- group_keys(labels)
  outer$x_vec <- lapply(bounds, function(bound) {
    if (bound[1] >= bound[2]) c(bound[1], bound[1]) else bound
  })
  outer$meta$group_counts <- population_counts
  outer$meta$observed_levels <- FALSE
  outer$meta$observed_owner <- NULL
  inner$.curve <- match(as.character(inner$group), labels)
  result <- pool_metric_rows(
    inner,
    outer,
    unname(population_counts),
    pool,
    xform
  )
  result$pool <- pool
  result
}

#' Put each population group's observed-level mixture on a common grid
#' @param pred An observed-level prediction with population groups.
#' @return A prediction with one mixture curve per population group.
#' @noRd
population_mixture_curves <- function(pred) {
  population <- pred$meta$population_group
  labels <- unique(population)
  grids <- lapply(seq_along(pred$curves), function(i) curve_grid(pred, i))
  lower <- max(vapply(grids, min, numeric(1)))
  upper <- min(vapply(grids, max, numeric(1)))
  if (lower >= upper) {
    chk::abort_chk(
      "The observed levels have no overlapping tested predictor ranges for `mean_curve`."
    )
  }
  original <- pred$meta$x_original_range
  original_upper <- if (is.list(original)) {
    min(vapply(original, `[[`, numeric(1), 2L))
  } else {
    upper
  }
  if (lower >= original_upper) {
    chk::abort_chk(
      "The observed levels have no overlapping tested predictor ranges for `mean_curve`."
    )
  }
  base <- seq(lower, original_upper, length.out = min(pred$meta$resolution))
  common <- if (all(vapply(grids[-1], identical, logical(1), grids[[1]]))) {
    grids[[1]]
  } else if (upper > original_upper) {
    extend_prediction_grid(base, upper)
  } else {
    base
  }
  if (
    is.null(attr(common, "fitted_axis")) &&
      identical(pred$meta$x_axis, "fitted")
  ) {
    common <- mark_interpolated_axis(common, grids[[1]])
  }
  values <- lapply(seq_along(pred$curves), function(i) {
    curve <- pred$curves[[i]]
    grid <- grids[[i]]
    if (identical(as.numeric(grid), as.numeric(common))) {
      return(curve)
    }
    t(vapply(
      seq_len(nrow(curve)),
      function(draw) {
        stats::approx(grid, curve[draw, ], xout = common)$y
      },
      numeric(length(common))
    ))
  })
  n <- pred$meta$n_realisation
  parts <- lapply(seq_along(labels), function(j) {
    label <- labels[j]
    indices <- which(population == label)
    counts <- pred$meta$group_counts[as.character(pred$keys$group[indices])]
    owner <- if (is.null(pred$meta$population_owner)) {
      observed_mixture_owner(unname(counts), n, 216 + j - 1L)
    } else {
      pred$meta$population_owner[[label]]
    }
    curve <- matrix(NA_real_, nrow = n, ncol = length(common))
    control <- numeric(n)
    asymptote <- lapply(directions(), function(direction) numeric(n))
    names(asymptote) <- directions()
    for (k in seq_along(indices)) {
      take <- which(owner == k)
      if (!length(take)) {
        next
      }
      i <- indices[k]
      curve[take, ] <- values[[i]][take, , drop = FALSE]
      control[take] <- if (is.null(pred$control)) {
        pred$curves[[i]][take, 1L]
      } else {
        pred$control[[i]][take]
      }
      if (!is.null(pred$asymptote)) {
        for (direction in directions()) {
          asymptote[[direction]][take] <- pred$asymptote[[i]][[direction]][take]
        }
      }
    }
    list(curve = curve, control = control, asymptote = asymptote)
  })
  meta <- pred$meta
  meta$group_counts <- stats::setNames(
    vapply(
      labels,
      function(label) {
        sum(pred$meta$group_counts[population == label])
      },
      numeric(1)
    ),
    labels
  )
  meta$observed_levels <- FALSE
  meta$observed_owner <- NULL
  meta$population_owner <- NULL
  meta$population_group <- NULL
  meta$resolution <- length(common)
  meta$x_range <- range(common)
  meta$x_control <- common[1L]
  meta$x_original_range <- if (is.list(original)) {
    c(common[1L], original_upper)
  } else {
    attr(common, "original_range")
  }
  meta$x_original_resolution <- if (is.null(meta$x_original_range)) {
    NULL
  } else {
    sum(common <= meta$x_original_range[2L])
  }
  meta$model_control <- NULL
  new_toxval_pred(
    curves = lapply(parts, `[[`, "curve"),
    keys = group_keys(labels),
    x_vec = unmark_prediction_grid(common),
    control = lapply(parts, `[[`, "control"),
    asymptote = if (is.null(pred$asymptote)) {
      NULL
    } else {
      lapply(parts, `[[`, "asymptote")
    },
    meta = meta
  )
}

#' Retain fitted-scale coordinates on an interpolated common grid
#' @param common A recorded-scale grid within `source`.
#' @param source A grid carrying its fitted-axis mapping.
#' @return `common` with an aligned fitted-axis attribute.
#' @noRd
mark_interpolated_axis <- function(common, source) {
  fitted <- attr(source, "fitted_axis")
  if (is.null(fitted)) {
    return(common)
  }
  values <- stats::approx(source, fitted$values, xout = common)$y
  attr(common, "fitted_axis") <- list(
    values = values,
    inverse = list(values = values, recorded = as.numeric(common))
  )
  common
}

#' Predict observed levels at the shared search nodes of a mean curve
#' @param object A fitted model or an existing prediction.
#' @param pred The initial per-level prediction.
#' @param x_var,group_var Predictor and optional population grouping names.
#' @param resolution Grid resolution before extrapolation.
#' @param extrapolate Requested extension.
#' @param ... Prediction method arguments.
#' @return `pred` for a prediction object, or levels predicted on a common grid.
#' @noRd
common_mean_prediction <- function(
  object,
  pred,
  x_var,
  group_var,
  resolution,
  extrapolate,
  ...
) {
  if (inherits(object, "toxval_pred") || !is.list(pred$x_vec)) {
    return(pred)
  }
  lower <- max(vapply(pred$x_vec, `[`, numeric(1), 1L))
  original <- pred$meta$x_original_range
  upper <- if (is.list(original)) {
    min(vapply(original, `[[`, numeric(1), 2L))
  } else {
    min(vapply(pred$x_vec, max, numeric(1)))
  }
  if (lower >= upper) {
    chk::abort_chk(
      "The observed levels have no overlapping tested predictor ranges for `mean_curve`."
    )
  }
  repred <- withCallingHandlers(
    toxval_predict(
      object,
      x_var = x_var,
      group_var = group_var,
      resolution = resolution,
      x_range = c(lower, upper),
      x_control = lower,
      extrapolate = extrapolate,
      ...
    ),
    warning = function(w) {
      if (
        grepl(
          "No observation at the shared control concentration",
          conditionMessage(w),
          fixed = TRUE
        )
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
  repred$control <- if (is.null(pred$control)) {
    lapply(pred$curves, function(curve) curve[, 1L])
  } else {
    pred$control
  }
  repred$asymptote <- pred$asymptote
  repred$meta$model_control <- pred$meta$model_control
  repred
}

#' Average aligned group curves before finding a crossing
#' @param pred A grouped prediction object.
#' @param counts Observation counts in key order.
#' @return A prediction object with one averaged curve per response.
#' @noRd
pool_mean_curve <- function(pred, counts) {
  weights <- counts / sum(counts)
  common_grid <- pred$x_vec
  curve_values <- pred$curves
  if (is.list(pred$x_vec)) {
    if (all(vapply(pred$x_vec[-1], identical, logical(1), pred$x_vec[[1]]))) {
      common_grid <- pred$x_vec[[1]]
    } else {
      lower <- max(vapply(pred$x_vec, `[`, numeric(1), 1L))
      upper <- min(vapply(
        pred$x_vec,
        function(grid) utils::tail(grid, 1L),
        numeric(1)
      ))
      if (lower >= upper) {
        chk::abort_chk(
          "The curves have no common predictor range for `mean_curve`."
        )
      }
      original <- pred$meta$x_original_range
      original_upper <- if (is.list(original)) {
        min(vapply(original, `[[`, numeric(1), 2L))
      } else {
        upper
      }
      if (lower >= original_upper) {
        chk::abort_chk(
          "The curves have no common tested range for `mean_curve`."
        )
      }
      base <- seq(lower, original_upper, length.out = min(pred$meta$resolution))
      common_grid <- if (upper > original_upper) {
        extend_prediction_grid(base, upper)
      } else {
        base
      }
      if (identical(pred$meta$x_axis, "fitted")) {
        common_grid <- mark_interpolated_axis(common_grid, curve_grid(pred, 1L))
      }
      curve_values <- lapply(seq_along(pred$curves), function(i) {
        grid <- curve_grid(pred, i)
        curve <- pred$curves[[i]]
        t(vapply(
          seq_len(nrow(curve)),
          function(draw) {
            stats::approx(grid, curve[draw, ], xout = common_grid)$y
          },
          numeric(length(common_grid))
        ))
      })
    }
  }
  responses <- if ("response" %in% names(pred$keys)) {
    unique(as.character(pred$keys$response))
  } else {
    NA_character_
  }
  label <- if (length(counts) == 1L) {
    as.character(pred$keys$group[1])
  } else {
    "pooled"
  }
  key_rows <- dplyr::as_tibble(pred$keys)
  key_rows$.curve <- seq_len(nrow(key_rows))
  selected <- lapply(
    collect_group_realisations(key_rows, pred$keys),
    function(rows) rows$.curve
  )
  average <- function(values, indices) {
    Reduce(`+`, Map(function(i, w) values[[i]] * w, indices, weights))
  }
  curves <- lapply(selected, function(indices) average(curve_values, indices))
  controls <- lapply(selected, function(indices) {
    source <- if (is.null(pred$control)) {
      lapply(pred$curves, function(curve) curve[, 1])
    } else {
      pred$control
    }
    average(source, indices)
  })
  asymptote <- if (is.null(pred$asymptote)) {
    NULL
  } else {
    lapply(selected, function(indices) {
      lapply(directions(), function(direction) {
        average(lapply(pred$asymptote, `[[`, direction), indices)
      }) |>
        stats::setNames(directions())
    })
  }
  keys <- data.frame(
    group = factor(rep(label, length(selected)), levels = label)
  )
  if (!is.na(responses[1])) {
    keys$response <- factor(responses, levels = responses)
  }
  meta <- pred$meta
  meta$model_control <- NULL
  meta$group_counts <- stats::setNames(sum(counts), label)
  if (is.list(pred$x_vec)) {
    meta$resolution <- length(common_grid)
    meta$x_range <- range(common_grid)
    meta$x_control <- common_grid[1]
    meta$x_original_range <- if (is.list(pred$meta$x_original_range)) {
      c(
        common_grid[1L],
        min(vapply(
          pred$meta$x_original_range,
          `[[`,
          numeric(1),
          2L
        ))
      )
    } else {
      attr(common_grid, "original_range")
    }
    meta$x_original_resolution <- if (is.null(meta$x_original_range)) {
      NULL
    } else {
      sum(common_grid <= meta$x_original_range[2])
    }
  }
  meta$observed_levels <- FALSE
  meta$population_group <- NULL
  new_toxval_pred(
    curves = curves,
    keys = keys,
    x_vec = unmark_prediction_grid(common_grid),
    control = controls,
    meta = meta,
    asymptote = asymptote
  )
}
