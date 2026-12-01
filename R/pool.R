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
      !inherits(object, c("brmsfit", "drc", "glm")) &&
      !(is.list(object) && all(vapply(object, inherits, logical(1), "drc")))
  ) {
    chk::abort_chk(
      "`pool` is available for a grouped `brmsfit`, `drc` or `glm` fit, or a list of `drc` fits."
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
pool_metric_rows <- function(rows, pred, counts, pool, xform) {
  n_group <- length(counts)
  n <- pred$meta$n_realisation
  row_sets <- collect_group_realisations(rows, pred$keys)
  weights <- counts / sum(counts)
  censored_at <- if (xform_decreasing(xform, pred$x_vec)) -Inf else Inf
  slots <- if (pool == "mixture") {
    mixture_draw_indices(rep(n, n_group), counts, n)
  }
  owner <- if (pool == "mixture") {
    rep(seq_len(n_group), lengths(slots))[order(unlist(
      slots,
      use.names = FALSE
    ))]
  }
  label <- if (n_group == 1L) as.character(pred$keys$group[1]) else "pooled"

  out <- lapply(row_sets, function(group_rows) {
    summaries <- lapply(seq_len(n_group), function(g) {
      summarise_row(
        group_rows[g, ],
        pred$meta$x_control,
        max(pred$x_vec),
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
    if (pool == "mixture") {
      excluded <- excluded[cbind(seq_len(n), owner)]
      censored <- censored[cbind(seq_len(n), owner)]
      crossed <- crossed[cbind(seq_len(n), owner)]
    } else {
      excluded <- rowSums(excluded) > 0
      censored <- rowSums(censored) > 0 & !excluded
      crossed <- rowSums(crossed) > 0
      placed[excluded] <- NA_real_
      placed[censored] <- censored_at
    }
    row <- group_rows[1, ]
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
      has_crossing = any(crossed & !excluded & !censored)
    ))
    row
  })
  dplyr::bind_rows(out)
}

#' Average aligned group curves before finding a crossing
#' @param pred A grouped prediction object.
#' @param counts Observation counts in key order.
#' @return A prediction object with one averaged curve per response.
#' @noRd
pool_mean_curve <- function(pred, counts) {
  weights <- counts / sum(counts)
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
  curves <- lapply(selected, function(indices) average(pred$curves, indices))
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
  new_toxval_pred(
    curves = curves,
    keys = keys,
    x_vec = pred$x_vec,
    meta = meta,
    asymptote = asymptote
  )
}
