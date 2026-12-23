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
#' @param object A fit or prediction object.
#' @param pred Its grouped prediction object.
#' @return Positive counts, one per fitted group.
#' @noRd
pool_group_counts <- function(object, pred) {
  groups <- unique(as.character(pred$keys$group))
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

#' Place grouped mixture draws and sample unequal full posteriors
#' @param draw_lengths Number of available draws in each group.
#' @param counts Fitted observation counts in group order.
#' @param n Number of aligned output draws.
#' @param seed Assignment and sampling seed.
#' @return A list of output slots and source draw indices per group.
#' @noRd
group_mixture_selection <- function(draw_lengths, counts, n, seed) {
  slots <- mixture_draw_indices(draw_lengths, counts, n, seed)
  selected <- if (all(draw_lengths == n)) {
    slots
  } else {
    withr::with_seed(
      as.integer(seed %% .Machine$integer.max),
      Map(
        function(length, count) sample.int(length, count),
        draw_lengths,
        base::lengths(slots)
      ),
      .rng_sample_kind = "Rejection"
    )
  }
  list(slots = slots, selected = selected)
}

#' Keep only posterior rows beyond the aligned group length
#' @param parts Full prediction objects for separate fitted levels.
#' @param n Number of draws already retained in the grouped prediction.
#' @return Compact parts holding metadata and extra posterior rows.
#' @noRd
pack_bnec_parts <- function(parts, n) {
  starts <- cumsum(c(
    1L,
    utils::head(lengths(lapply(parts, `[[`, "curves")), -1L)
  ))
  lapply(seq_along(parts), function(i) {
    part <- parts[[i]]
    indices <- starts[i] + seq_along(part$curves) - 1L
    extra <- if (n < part$meta$n_realisation) {
      seq.int(n + 1L, part$meta$n_realisation)
    } else {
      integer()
    }
    list(
      indices = indices,
      keys = part$keys,
      meta = part$meta,
      had_control = !is.null(part$control),
      had_asymptote = !is.null(part$asymptote),
      curves = lapply(part$curves, function(curve) {
        curve[extra, , drop = FALSE]
      }),
      threshold = lapply(part$threshold, `[`, extra),
      control = if (is.null(part$control)) {
        NULL
      } else {
        lapply(part$control, `[`, extra)
      },
      asymptote = if (is.null(part$asymptote)) {
        NULL
      } else {
        lapply(part$asymptote, function(value) lapply(value, `[`, extra))
      }
    )
  })
}

#' Reconstruct one level posterior from aligned and extra draws
#' @param packed Compact part created by `pack_bnec_parts()`.
#' @param pred The grouped prediction with the aligned rows.
#' @return A full prediction object for one separately fitted level.
#' @noRd
unpack_bnec_part <- function(packed, pred) {
  indices <- packed$indices
  grids <- pred$x_vec[indices]
  curves <- Map(rbind, pred$curves[indices], packed$curves)
  controls <- if (packed$had_control) {
    Map(c, pred$control[indices], packed$control)
  } else {
    NULL
  }
  asymptote <- if (packed$had_asymptote) {
    Map(
      function(aligned, extra) {
        Map(c, aligned, extra)
      },
      pred$asymptote[indices],
      packed$asymptote
    )
  } else {
    NULL
  }
  new_toxval_pred(
    curves = curves,
    keys = packed$keys,
    threshold = if (length(packed$threshold)) {
      Map(c, pred$threshold[indices], packed$threshold)
    },
    x_vec = if (is.list(packed$meta$x_range)) grids else grids[[1L]],
    control = controls,
    asymptote = asymptote,
    meta = packed$meta
  )
}

#' Use full level posteriors for a grouped bayesnec metric
#' @param rows Metric rows computed from the aligned prediction.
#' @param pred A grouped prediction with full level predictions in its metadata.
#' @param pool The requested pooling method.
#' @param metric `"ecx"` or `"nsec"`.
#' @param arguments Arguments forwarded to the metric calculation.
#' @return Metric rows with each level read from its full posterior before pooling.
#' @noRd
full_bnec_group_rows <- function(rows, pred, pool, metric, arguments) {
  packed <- pred$meta$full_parts
  if (
    is.null(packed) ||
      pool == "mean_curve" ||
      !is.null(pred$meta$population_group)
  ) {
    return(rows)
  }
  parts <- lapply(packed, unpack_bnec_part, pred = pred)
  lengths <- pred$meta$draw_lengths
  n <- pred$meta$n_realisation
  seed <- pred$meta$mixture_seed
  if (is.null(seed)) {
    seed <- 216
  }
  if (pool == "mixture") {
    counts <- pred$meta$group_counts
    level_counts <- if (is.null(pred$meta$population_group)) {
      unname(counts)
    } else {
      as.numeric(tapply(counts, pred$meta$population_group, sum)[
        unique(pred$meta$population_group)
      ])
    }
    selection <- group_mixture_selection(lengths, level_counts, n, seed)
    slots <- selection$slots
    selected <- selection$selected
  }
  row_index <- 0L
  columns <- intersect(
    c(
      "control",
      "reference",
      "asymptote",
      "no_span",
      "draws",
      "first_change_away",
      "on_no_effect_side",
      "ecnsec"
    ),
    names(rows)
  )
  for (i in seq_along(parts)) {
    indices <- if (pool == "none") seq_len(lengths[i]) else seq_len(n)
    if (pool == "mixture") {
      indices[slots[[i]]] <- selected[[i]]
    }
    part <- parts[[i]]
    part_arguments <- arguments
    if (metric == "nsec" && length(arguments$sig_val) > 1L) {
      part_arguments$sig_val <- arguments$sig_val[packed[[i]]$indices]
    }
    full <- if (metric == "ecx") {
      do.call(compute_ecx, c(list(pred = part), part_arguments))
    } else {
      do.call(compute_nsec, c(list(pred = part), part_arguments))
    }
    for (j in seq_len(nrow(full))) {
      row_index <- row_index + 1L
      for (column in columns) {
        value <- full[[column]][[j]]
        if (length(value) == lengths[i]) {
          value <- value[indices]
        }
        rows[[column]][[row_index]] <- value
      }
    }
  }
  rows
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
  stats::setNames(coupled_level_owners(keys, weights, n, seed), groups)
}

#' Couple observed-level assignments across fitted groups
#' @param keys Character key vectors, one per fitted group.
#' @param weights Observed-level counts corresponding to each key vector.
#' @param n Number of posterior draws to assign.
#' @param seed Seed used for repeatable assignment.
#' @return One vector of observed-level indices per fitted group.
#' @noRd
coupled_level_owners <- function(keys, weights, n, seed = 216) {
  key_set <- unique(unlist(keys, use.names = FALSE))
  bytes <- key_set
  Encoding(bytes) <- "bytes"
  key_set <- key_set[order(bytes, method = "radix")]
  keys <- lapply(keys, match, table = key_set)
  left <- do.call(
    rbind,
    lapply(seq_along(keys), function(j) {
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
      key_at <- matrix(0L, nrow = n, ncol = length(keys))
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
      lapply(seq_along(keys), function(j) {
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
  out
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
      "anchor",
      ".x_index"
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
#' @param owner_seed Seed for an observed-level assignment without stored owners.
#' @param common_bounds Whether to censor each group's estimate at the shared
#'   grid bounds before outer pooling.
#' @return Rows suitable for `summarise_metric()`.
#' @noRd
pool_metric_rows <- function(
  rows,
  pred,
  counts,
  pool,
  xform,
  owner_seed = 216,
  common_bounds = TRUE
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
    seed <- if (is.null(pred$meta$mixture_seed)) {
      owner_seed
    } else {
      pred$meta$mixture_seed
    }
    group_mixture_selection(rep(n, n_group), counts, n, seed)$slots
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
    beyond <- if (common_bounds) {
      if (censored_at > 0) {
        placed_by_group > upper_limit
      } else {
        placed_by_group < upper_limit
      }
    } else {
      censored & placed_by_group == censored_at
    }
    below_by_group <- if (common_bounds) {
      # Extended fitted grids can round a crossing onto the lower bound.
      # The bayesnec grouped estimators place those draws below it.
      at_lower <- pred$meta$source_class %in%
        c("bayesnecgroupfit", "bayesnecjointfit") &&
        identical(pred$meta$x_axis, "fitted") &&
        !is.null(pred$meta$x_original_range) &&
        all(pred$meta$x_control == pred$meta$x_control[1L])
      if (censored_at > 0) {
        if (at_lower) {
          placed_by_group <= lower_limit
        } else {
          placed_by_group < lower_limit
        }
      } else {
        if (at_lower) {
          placed_by_group >= lower_limit
        } else {
          placed_by_group > lower_limit
        }
      }
    } else {
      censored & placed_by_group == -censored_at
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
pool_population_rows <- function(
  rows,
  pred,
  pool,
  xform,
  metric = NULL,
  arguments = NULL
) {
  if (!is.null(pred$meta$full_parts) && !is.null(metric)) {
    return(pool_full_bnec_population_rows(
      pred,
      pool,
      xform,
      metric,
      arguments
    ))
  }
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

#' Pool nested levels before selecting from unequal group posteriors
#' @param pred A grouped bayesnec prediction carrying full level parts.
#' @param pool Outer group pooling choice.
#' @param xform Concentration reporting transform.
#' @param metric `"ecx"` or `"nsec"`.
#' @param arguments Arguments for the metric calculation.
#' @return Per-group or pooled metric rows with source draws preserved.
#' @noRd
pool_full_bnec_population_rows <- function(
  pred,
  pool,
  xform,
  metric,
  arguments
) {
  parts <- lapply(pred$meta$full_parts, unpack_bnec_part, pred = pred)
  names(parts) <- names(pred$meta$full_parts)
  labels <- names(parts)
  lengths <- pred$meta$draw_lengths
  n <- pred$meta$n_realisation
  counts <- vapply(
    labels,
    function(label) {
      sum(pred$meta$group_counts[pred$meta$population_group == label])
    },
    numeric(1)
  )
  if (pool == "mixture") {
    seed <- pred$meta$mixture_seed
    if (is.null(seed)) {
      seed <- 216
    }
    selection <- group_mixture_selection(lengths, counts, n, seed)
    slots <- selection$slots
    selected <- selection$selected
  }
  inner <- lapply(seq_along(parts), function(i) {
    part <- parts[[i]]
    part_arguments <- arguments
    if (metric == "nsec" && length(arguments$sig_val) > 1L) {
      part_arguments$sig_val <- arguments$sig_val[
        pred$meta$full_parts[[i]]$indices
      ]
    }
    raw <- if (metric == "ecx") {
      do.call(compute_ecx, c(list(pred = part), part_arguments))
    } else {
      do.call(compute_nsec, c(list(pred = part), part_arguments))
    }
    if (isTRUE(part$meta$observed_levels)) {
      raw$.curve <- metric_curve_indices(raw, part$keys)
      if (is.null(part$meta$observed_owner)) {
        part$meta$observed_owner <- observed_mixture_owner(
          unname(part$meta$group_counts),
          lengths[i]
        )
      }
      raw <- pool_metric_rows(
        raw,
        part,
        unname(part$meta$group_counts),
        "mixture",
        xform
      )
    } else {
      part$keys <- group_keys(labels[i])
      part$meta$group_var <- pred$meta$group_var
      part$meta$group_counts <- stats::setNames(counts[i], labels[i])
      raw$group <- factor(labels[i], levels = labels[i])
      raw$.curve <- metric_curve_indices(raw, part$keys)
      raw <- pool_metric_rows(raw, part, counts[i], "mixture", xform)
    }
    raw$group <- factor(labels[i], levels = labels)
    raw$pool <- "none"
    if (pool != "none") {
      indices <- seq_len(n)
      if (pool == "mixture") {
        indices[slots[[i]]] <- selected[[i]]
      }
      fields <- intersect(
        c(
          "control",
          "reference",
          "asymptote",
          "no_span",
          "draws",
          "first_change_away",
          "on_no_effect_side",
          "ecnsec"
        ),
        names(raw)
      )
      for (field in fields) {
        raw[[field]] <- lapply(raw[[field]], function(value) {
          if (length(value) == lengths[i]) value[indices] else value
        })
      }
      if ("pool_state" %in% names(raw)) {
        raw$pool_state <- lapply(seq_len(nrow(raw)), function(j) {
          state <- raw$pool_state[[j]]
          for (field in c(
            "excluded",
            "censored",
            "below",
            "opposite_excluded"
          )) {
            if (length(state[[field]]) == lengths[i]) {
              state[[field]] <- state[[field]][indices]
            }
          }
          state$has_crossing <- any(is.finite(raw$draws[[j]]))
          state$lower_censored <- any(state$below & !state$excluded)
          state
        })
      }
    }
    raw
  })
  rows <- dplyr::bind_rows(inner)
  if (pool == "none") {
    return(rows)
  }
  outer <- pred
  outer$keys <- group_keys(labels)
  outer$x_vec <- lapply(seq_along(parts), function(i) {
    if (isTRUE(parts[[i]]$meta$observed_levels)) {
      inner[[i]]$pool_state[[1]]$bounds
    } else {
      range(parts[[i]]$x_vec)
    }
  })
  outer$meta$group_counts <- stats::setNames(counts, labels)
  outer$meta$observed_levels <- FALSE
  outer$meta$observed_owner <- NULL
  rows$.curve <- match(as.character(rows$group), labels)
  pool_metric_rows(
    rows,
    outer,
    counts,
    pool,
    xform,
    common_bounds = TRUE
  )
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
    effect_grid_values(base)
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
  meta$draw_model <- NULL
  meta$smooth_levels <- NULL
  meta$nec_set <- NULL
  meta$nec_observed_set <- NULL
  meta$draw_lengths <- NULL
  meta$full_parts <- NULL
  meta$mixture_seed <- NULL
  if (!is.null(pred$meta$sig_val)) {
    curve_values <- rep_len(pred$meta$sig_val, length(pred$curves))
    meta$sig_val <- unname(vapply(
      labels,
      function(label) {
        unique(curve_values[population == label])[1L]
      },
      numeric(1)
    ))
  }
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
#' @param x_control Control choice for the original prediction.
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
  x_control = "own",
  ...
) {
  if (inherits(object, "toxval_pred") || !is.list(pred$x_vec)) {
    return(pred)
  }
  starts <- vapply(pred$x_vec, `[`, numeric(1), 1L)
  lower <- max(starts)
  original <- pred$meta$x_original_range
  upper <- if (is.list(original)) {
    min(vapply(original, `[[`, numeric(1), 2L))
  } else {
    min(vapply(pred$x_vec, max, numeric(1)))
  }
  if (
    identical(x_control, "own") &&
      inherits(object, c("bayesnecgroupfit", "bayesnecjointfit"))
  ) {
    levels <- if (inherits(object, "bayesnecgroupfit")) {
      lapply(object$fits, bnec_level_data)
    } else {
      split(object$data, object$data[[object$group_var]])[object$levels]
    }
    upper <- min(
      upper,
      vapply(
        levels,
        function(data) max(data[[pred$meta$x_var]]),
        numeric(1)
      )
    )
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
      # Existing observed-level fits keep their internal reprediction warning
      # hidden; composed fits report the shared control used for their levels.
      if (
        !inherits(
          object,
          c("bayesnecgroupfit", "bayesnecjointfit", "bayesnechurdlefit")
        ) &&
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
  repred$meta$mean_curve_lower_groups <- as.character(pred$keys$group)[
    starts == lower
  ]
  if (any(starts < lower)) {
    repred$meta$mean_curve_lower <- TRUE
  }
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
        effect_grid_values(base)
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
  meta$draw_model <- NULL
  meta$smooth_levels <- NULL
  meta$nec_set <- NULL
  meta$nec_observed_set <- NULL
  meta$draw_lengths <- NULL
  meta$full_parts <- NULL
  meta$mixture_seed <- NULL
  if (!is.null(pred$meta$sig_val)) {
    values <- unique(unname(pred$meta$sig_val))
    meta$sig_val <- if (length(values) == 1L) values else NULL
  }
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
  if (identical(pred$meta$source_class, "bayesnechurdlefit")) {
    meta$observed_owner <- NULL
    meta$population_owner <- NULL
  }
  meta$population_group <- NULL
  lower_needed <- isTRUE(pred$meta$mean_curve_lower)
  lower_groups <- pred$meta$mean_curve_lower_groups
  meta$mean_curve_lower <- NULL
  meta$mean_curve_lower_groups <- NULL
  if (is.list(pred$x_vec)) {
    starts <- vapply(pred$x_vec, `[`, numeric(1), 1L)
    if (is.null(lower_groups)) {
      lower_groups <- as.character(pred$keys$group)[
        starts == common_grid[1L]
      ]
    }
    lower_needed <- lower_needed || any(starts < common_grid[1L])
  }
  if (lower_needed) {
    meta$mean_curve_lower <- TRUE
    meta$mean_curve_lower_groups <- lower_groups
  }
  new_toxval_pred(
    curves = curves,
    keys = keys,
    x_vec = unmark_prediction_grid(common_grid),
    control = controls,
    meta = meta,
    asymptote = asymptote
  )
}

#' Classify a pooled crossing below the common curve grid
#' @param rows Metric rows from a mean curve.
#' @param pred Its pooled prediction object.
#' @param xform Concentration transformation.
#' @return Rows with lower censoring and transformed draws recorded.
#' @noRd
mark_mean_curve_lower <- function(rows, pred, xform) {
  if (!isTRUE(pred$meta$mean_curve_lower)) {
    return(rows)
  }
  grid <- curve_grid(pred, 1L)
  lower <- xform(grid[1L])
  rows$pool_state <- vector("list", nrow(rows))
  for (i in seq_len(nrow(rows))) {
    curve <- pred$curves[[1L]]
    reference <- rows$reference[[i]]
    reference <- rep_len(reference, nrow(curve))
    control <- rows$control[[i]]
    below <- if (rows$direction[i] == "decreasing") {
      curve[, 1L] <= reference
    } else {
      curve[, 1L] >= reference
    }
    if ("sig_val" %in% names(rows)) {
      below <- below &
        if (rows$direction[i] == "decreasing") {
          control > reference
        } else {
          control < reference
        }
    }
    below[is.na(below)] <- FALSE
    values <- rows$draws[[i]]
    if ("sig_val" %in% names(rows)) {
      already_past <- if (rows$direction[i] == "decreasing") {
        control <= reference
      } else {
        control >= reference
      }
      already_past <- already_past &
        !(rows$first_change_away[[i]] & rows$on_no_effect_side[[i]])
      at_control <- already_past & is.na(values)
      values[at_control] <- grid[1L]
      rows$ecnsec[[i]][at_control] <- 0
    }
    excluded <- !is.finite(control) | is.na(reference)
    below <- below & !excluded
    censored <- (is.na(values) & !excluded) | below
    values[below] <- -Inf
    finite <- is.finite(values)
    values[finite] <- xform(values[finite])
    rows$draws[[i]] <- values
    rows$pool_state[[i]] <- list(
      excluded = excluded,
      censored = censored,
      below = below,
      lower_limit = lower,
      bounds = range(grid),
      lower_groups = pred$meta$mean_curve_lower_groups,
      lower_censored = any(below),
      no_overlap = FALSE,
      opposite_excluded = rep(FALSE, length(values)),
      has_crossing = any(finite | below)
    )
  }
  rows
}
