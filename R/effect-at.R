#' Effect relative to control at supplied concentrations
#'
#' Returns the change from each realisation's control response at the
#' supplied concentration, divided by the response span named by `type`.
#' This is the inverse of [ecx()].
#'
#' @details
#' The fitted model is first predicted on the grid used by [ecx()]. Its control,
#' asymptote and original-range response span are retained. The same
#' realisations are predicted again at `x`, so a fitted response does not
#' depend on grid interpolation. For a method supplied by another package
#' that does not add `x` to its grid, the response is interpolated on that
#' grid instead. One warning per call names the class and grid resolution.
#' A supplied [toxval_pred] has no fitted model and is interpolated on its grid
#' without a warning.
#'
#' A concentration below a curve's control returns `NA`. With
#' `extrapolate = FALSE`, one above its evaluated range returns `NA`;
#' a fitted-model call warns once with the number of such concentrations.
#' A numeric `extrapolate` extends the evaluated range as in [ecx()];
#' `TRUE` extends it to the largest supplied concentration when needed.
#' A supplied [toxval_pred] returns `NA` beyond its stored grid.
#' Missing, infinite and non-numeric concentrations are refused. Values
#' outside 0–1 are returned unchanged.
#'
#' The types use [ecx()]'s per-realisation spans:
#'
#' - `"absolute"`: decreasing, from the control to 0; increasing, from the
#'   control to 1 for a response on the proportion scale, or by the control
#'   otherwise. Thus an increasing proportion uses `1 - control` as its span.
#' - `"relative_deviation"`: the control in both directions.
#' - `"relative"`: from the control to the corresponding fitted asymptote.
#' - `"range"`: from the control to the minimum or maximum response on the
#'   original evaluated grid.
#'
#' Under `"range"`, a realisation whose curve does not change in a direction
#' on the original range has a span of zero. Its effect there is 0 and it
#' contributes to `censored`, as [ecx()] censors its ECx. Under the other
#' types a zero span, like a missing or non-finite one, gives `NA` and
#' contributes to `excluded`.
#' Group and observed-level mixtures select the same realisation positions
#' as [ecx()]. A mean curve averages responses before calculating the effect.
#'
#' @inheritParams toxval_params
#' @param object A fitted model accepted by [ecx()], or a [toxval_pred].
#'   A stored prediction fixes its grid; prediction arguments must not be
#'   supplied again.
#' @param x A non-empty numeric vector of finite concentrations on the
#'   recorded predictor scale. Values may be unsorted or repeated.
#' @param type One or more distinct values from `"absolute"`,
#'   `"relative_deviation"`, `"relative"` and `"range"`.
#' @param pool As in [ecx()], except `"mean_estimate"` is refused:
#'   averaging ECx concentrations does not define an effect at a supplied
#'   concentration. Observed levels default to `"mixture"`.
#' @param resolution The original prediction grid resolution, used to define
#'   the `"range"` span. For toxval's own model classes the fitted responses
#'   at `x` are evaluated exactly; for a class from another package they are
#'   interpolated on this grid.
#' @param extrapolate `FALSE`, `TRUE`, or a finite limit as in [ecx()].
#'   `TRUE` extends to the largest supplied concentration when needed. The
#'   grid is extended at its own spacing, so an extension of more than 20,000
#'   values stops with an error; a lower `resolution` or limit avoids it.
#'   A [toxval_pred] already has a fixed grid and does not accept this argument.
#' @param ... Additional arguments passed to [toxval_predict()], including
#'   `n_boot` and `seed` for frequentist fits.
#'
#' @return A `toxval` tibble with rows ordered by curve, type,
#'   concentration in the supplied order, then requested direction. Its
#'   columns are:
#'
#'   - `metric`: `"effect_at"`.
#'   - `direction`: `"decreasing"` or `"increasing"`.
#'   - `group` and `response`: fitted group or response where present;
#'     a mixture or mean curve uses `"pooled"` when several groups contribute.
#'   - `estimate`, `conf.low`, `conf.high`: the `prob_vals`
#'     quantiles of the per-realisation effects.
#'   - `x`, `type`, `pool`: the supplied concentration,
#'     response span and pooling method.
#'   - `control` and `asymptote`: central response-scale quantiles
#'     of realisations used in that row; the asymptote is `NA` outside
#'     `type = "relative"`.
#'   - `censored`: the share assigned zero because no change in that
#'     direction defined a zero span on the original range.
#'   - `excluded`: the share with an undefined effect.
#'   - `draws`: when `draws = TRUE`, a tibble per row with `.draw`
#'     and `value.draw`.
#'
#'   Realisation `k` of each row is realisation `k` of the
#'   corresponding [ecx()] row with `draws = TRUE` when both calls use
#'   the same model, prediction arguments and `seed`.
#'
#' @seealso [ecx()]
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#' effect_at(fit, x = c(1, 5, 10), seed = 42)
#' effect_at(fit, x = 5, direction = "decreasing", seed = 42)
#' }
#' @export
effect_at <- function(
  object,
  x,
  ...,
  type = "absolute",
  direction = c("decreasing", "increasing"),
  x_var = NULL,
  group_var = NULL,
  pool = "none",
  resolution = 500,
  x_range = NULL,
  x_control = "own",
  extrapolate = FALSE,
  draws = FALSE,
  prob_vals = c(0.5, 0.025, 0.975)
) {
  direction <- chk_direction(direction)
  supplied <- c(
    x_var = !missing(x_var),
    group_var = !missing(group_var),
    resolution = !missing(resolution),
    x_range = !missing(x_range),
    x_control = !missing(x_control),
    extrapolate = !missing(extrapolate),
    ... = ...length() > 0
  )
  pool_missing <- missing(pool)
  pool <- chk_pool(pool)
  if (pool == "mean_estimate") {
    chk::abort_chk(
      "The inverse of pool = 'mean_estimate' is undefined: the mean of group ECx concentrations does not determine an effect at one concentration."
    )
  }
  if ("direct" %in% type) {
    chk::abort_chk(
      "`type` must not be \"direct\" for `effect_at()`, which needs a span."
    )
  }
  chk_ecx_types(type, allow_direct = FALSE)
  chk::chk_numeric(x)
  if (!length(x) || any(!is.finite(x))) {
    chk::abort_chk(
      "x must contain only finite concentrations and have at least one value."
    )
  }
  chk::chk_flag(draws)
  chk_prob_vals(prob_vals)
  if (is_missing_value(group_var)) {
    group_var <- NULL
  }
  if (is_missing_value(x_range)) {
    x_range <- NULL
  }
  warn_later <- defer_relative_warning(object)
  if (!warn_later) {
    warn_relative(type)
  }

  if (inherits(object, "toxval_pred")) {
    if (any(supplied)) {
      chk::abort_chk(
        "object is a toxval_pred; prediction arguments must not be supplied."
      )
    }
    pred <- object
    exact <- NULL
  } else {
    if (!exists(".Random.seed", envir = .GlobalEnv)) {
      stats::runif(1)
    }
    rng_before <- get(".Random.seed", envir = .GlobalEnv)
    predict_once <- function(limit) {
      toxval_predict(
        object,
        x_var = x_var,
        group_var = group_var,
        resolution = resolution,
        x_range = x_range,
        x_control = x_control,
        extrapolate = limit,
        ...
      )
    }
    if (identical(extrapolate, TRUE)) {
      probe <- predict_once(FALSE)
      upper <- max(vapply(
        seq_along(probe$curves),
        function(i) max(curve_grid(probe, i)),
        numeric(1)
      ))
      extrapolate <- if (max(x) > upper) max(x) else FALSE
      assign(".Random.seed", rng_before, envir = .GlobalEnv)
    }
    pred <- predict_once(extrapolate)
    exact <- withr::with_preserve_seed({
      # Replay the first draw sequence before adding x to its prediction grid.
      assign(".Random.seed", rng_before, envir = .GlobalEnv)
      with_effect_at_x(unique(x), predict_once(extrapolate))
    })
    effect_check_alignment(pred, exact)
    above <- vapply(
      x,
      function(at) {
        any(vapply(
          seq_along(pred$curves),
          function(i) at > max(curve_grid(pred, i)),
          logical(1)
        ))
      },
      logical(1)
    )
    if (any(above)) {
      warning(
        sum(above),
        " supplied concentration(s) exceed an evaluated range and return NA.",
        call. = FALSE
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
  check_relative_available(pred, type)
  if (warn_later) {
    warn_relative(type)
  }
  for (one_type in type) {
    chk_asymptote_supplied(pred, one_type)
  }

  if (pool != "none") {
    if (is.null(pred$meta$group_var)) {
      chk::abort_chk(
        "pool requires fitted groups or observed levels in object."
      )
    }
    counts <- pool_group_counts(object, pred)
    if (pool == "mean_curve") {
      if (
        isTRUE(pred$meta$observed_levels) ||
          pred$meta$source_class %in% c("bayesnecgroupfit", "bayesnecjointfit")
      ) {
        original_pred <- pred
        original_exact <- exact
        common_before <- if (exists(".Random.seed", envir = .GlobalEnv)) {
          get(".Random.seed", envir = .GlobalEnv)
        } else {
          NULL
        }
        pred <- common_mean_prediction(
          object,
          original_pred,
          x_var,
          group_var,
          resolution,
          extrapolate,
          x_control = x_control,
          ...
        )
        if (!is.null(exact)) {
          exact <- withr::with_preserve_seed({
            # Replay the mean-curve prediction before inserting x.
            if (!is.null(common_before)) {
              assign(".Random.seed", common_before, envir = .GlobalEnv)
            }
            with_effect_at_x(
              unique(x),
              common_mean_prediction(
                object,
                original_exact,
                x_var,
                group_var,
                resolution,
                extrapolate,
                x_control = x_control,
                ...
              )
            )
          })
        }
      }
      if (!is.null(pred$meta$population_group)) {
        pred <- population_mixture_curves(pred)
        if (!is.null(exact)) {
          # A common grid built for groups with different grids must keep x.
          exact <- with_effect_at_x(unique(x), population_mixture_curves(exact))
        }
        counts <- unname(pred$meta$group_counts)
      }
      pred <- pool_mean_curve(pred, counts)
      if (!is.null(exact)) {
        exact <- with_effect_at_x(unique(x), pool_mean_curve(exact, counts))
      }
    }
  }

  state <- new.env(parent = emptyenv())
  state$interpolated <- FALSE
  state$no_overlap <- FALSE
  rows <- effect_raw_rows(pred, exact, x, type, direction, state)
  rows$pool <- pool
  if (pool == "mixture" || !is.null(pred$meta$population_group)) {
    rows <- effect_pool_rows(rows, pred, pool, state)
  }
  if (state$interpolated) {
    warning(
      "The ",
      pred$meta$source_class,
      " method did not evaluate the supplied concentrations; values were interpolated on a grid of ",
      max(pred$meta$resolution),
      " points.",
      call. = FALSE
    )
  }
  if (state$no_overlap) {
    warning(
      "The observed levels or groups have no overlapping evaluated predictor range for pooled effects.",
      call. = FALSE
    )
  }
  # Remove the other direction before the summary, whose warnings must concern
  # only the returned rows.
  rows <- rows[rows$direction %in% direction, ]
  effect_summarise_rows(rows, pred, prob_vals, draws)
}

.effect_at_state <- new.env(parent = emptyenv())
.effect_at_state$x <- NULL

#' Evaluate one model on a grid containing the requested concentrations
#' @noRd
with_effect_at_x <- function(x, code) {
  previous <- .effect_at_state$x
  .effect_at_state$x <- x
  on.exit(.effect_at_state$x <- previous)
  force(code)
}

#' Check that the second prediction retains each original realisation
#' @noRd
effect_check_alignment <- function(pred, exact) {
  source <- pred$meta$source_class
  if (
    !identical(pred$keys, exact$keys) ||
      !identical(pred$meta$n_realisation, exact$meta$n_realisation) ||
      !identical(pred$meta$draw_model, exact$meta$draw_model)
  ) {
    chk::abort_chk(
      "The ",
      source,
      " method changed its realisation layout when evaluating x."
    )
  }
  for (i in seq_along(pred$curves)) {
    if (
      !identical(
        unname(pred$curves[[i]][, 1L]),
        unname(exact$curves[[i]][, 1L])
      )
    ) {
      chk::abort_chk(
        "The ",
        source,
        " method changed its control realisations when evaluating x."
      )
    }
  }
  invisible(NULL)
}

#' Read full level posteriors where ECx uses more than the aligned rows
#' @noRd
effect_sources <- function(pred, exact) {
  sources <- lapply(seq_along(pred$curves), function(i) {
    list(
      pred = pred,
      exact = exact,
      curve = i,
      key = pred$keys[i, , drop = FALSE]
    )
  })
  packed <- pred$meta$full_parts
  if (is.null(packed)) {
    return(sources)
  }
  for (j in seq_along(packed)) {
    part <- unpack_bnec_part(packed[[j]], pred)
    exact_part <- if (is.null(exact)) {
      NULL
    } else {
      unpack_bnec_part(exact$meta$full_parts[[j]], exact)
    }
    for (k in seq_along(packed[[j]]$indices)) {
      i <- packed[[j]]$indices[k]
      sources[[i]]$pred <- part
      sources[[i]]$exact <- exact_part
      sources[[i]]$curve <- k
    }
  }
  sources
}

#' Build effect vectors once per curve and type
#'
#' Rows are built for both directions; `direction` limits only the asymptote
#' warning.
#' @noRd
effect_raw_rows <- function(pred, exact, x, type, direction, state) {
  sources <- effect_sources(pred, exact)
  rows <- lapply(seq_along(sources), function(source_index) {
    source <- sources[[source_index]]
    p <- source$pred
    i <- source$curve
    grid <- curve_grid(p, i)
    curve <- unname(p$curves[[i]])
    original_range <- curve_meta(p$meta, i)$x_original_range
    original_upper <- if (is.null(original_range)) {
      max(grid)
    } else {
      original_range[2]
    }
    range_curve <- if (is.null(original_range)) {
      curve
    } else {
      curve[, grid <= original_upper, drop = FALSE]
    }
    control <- if (is.null(p$control)) curve[, 1L] else p$control[[i]]
    upper <- response_upper_bound(p$meta, p$keys, i)
    no_change <- no_span_by_direction(
      range_curve,
      "range",
      upper,
      control = control
    )
    responses <- lapply(x, function(at) {
      effect_at_response(p, source$exact, i, at, state)
    })
    by_type <- lapply(type, function(one_type) {
      asymptote <- curve_asymptote(p, one_type, i)
      if (one_type == "relative") {
        warn_models_without_asymptote(
          asymptote,
          curve_draw_model(p$meta, i),
          direction
        )
      }
      span_curve <- if (one_type == "range") range_curve else curve
      span <- reference_span(
        span_curve,
        one_type,
        upper,
        asymptote,
        control
      )
      extent <- span_extent(
        span_curve,
        one_type,
        upper,
        asymptote,
        control
      )
      by_x <- lapply(seq_along(x), function(j) {
        at <- x[j]
        response <- responses[[j]]
        by_direction <- lapply(directions(), function(direction) {
          denominator <- span[[direction]]
          denominator[!is.finite(denominator)] <- NA_real_
          value <- if (direction == "decreasing") {
            (control - response) / denominator
          } else {
            (response - control) / denominator
          }
          value[!is.finite(value)] <- NA_real_
          tolerance <- sqrt(.Machine$double.eps) * abs(control)
          # `ecx()` censors a zero span only under "range"; elsewhere it
          # excludes the realisation.
          zero_span <- one_type == "range" &
            is.finite(extent[[direction]]) &
            abs(extent[[direction]]) <= tolerance &
            no_change[[direction]] &
            is.finite(control) &
            is.finite(response) &
            at <= original_upper
          zero_span[is.na(zero_span)] <- FALSE
          value[zero_span] <- 0
          dplyr::bind_cols(
            source$key,
            tibble::tibble(
              direction = direction,
              type = one_type,
              x = at,
              .x_index = j,
              .source = source_index,
              .lower = min(grid),
              .upper = max(grid),
              control = list(control),
              asymptote = list(asymptote[[direction]]),
              draws = list(value),
              censored_draw = list(zero_span)
            )
          )
        })
        dplyr::bind_rows(by_direction)
      })
      dplyr::bind_rows(by_x)
    })
    dplyr::bind_rows(by_type)
  })
  dplyr::bind_rows(rows)
}

#' Interpolate only when a prediction method did not add x to its grid
#' @noRd
effect_at_response <- function(pred, exact, i, x, state) {
  grid <- curve_grid(pred, i)
  if (x < grid[1L] || x > max(grid)) {
    return(rep(NA_real_, nrow(pred$curves[[i]])))
  }
  if (!is.null(exact)) {
    exact_grid <- curve_grid(exact, i)
    column <- match(x, exact_grid)
    if (!is.na(column)) {
      return(unname(exact$curves[[i]][, column]))
    }
    if (
      pred$meta$source_class %in%
        c(
          "brmsfit",
          "drc",
          "glm",
          "drc_set",
          "bayesnecfit",
          "bayesmanecfit",
          "bayesnecgroupfit",
          "bayesnecjointfit",
          "bayesnechurdlefit"
        )
    ) {
      chk::abort_chk(
        "The ",
        pred$meta$source_class,
        " curve was not evaluated at x."
      )
    }
    state$interpolated <- TRUE
  }
  apply(pred$curves[[i]], 1L, function(y) {
    stats::approx(grid, y, xout = x, rule = 1, na.rm = FALSE)$y
  })
}

#' Use the same draw positions as grouped ECx mixtures
#' @noRd
effect_pool_rows <- function(rows, pred, pool, state) {
  population <- pred$meta$population_group
  if (!is.null(population)) {
    labels <- unique(population)
    inner <- lapply(seq_along(labels), function(j) {
      indices <- which(population == labels[j])
      keys <- pred$keys[indices, , drop = FALSE]
      selected <- rows[rows$.source %in% indices, , drop = FALSE]
      counts <- unname(pred$meta$group_counts[as.character(keys$group)])
      owner <- if (is.null(pred$meta$population_owner)) {
        observed_mixture_owner(counts, pred$meta$n_realisation, 216 + j - 1L)
      } else {
        pred$meta$population_owner[[labels[j]]]
      }
      effect_mix_rows(
        selected,
        keys,
        counts,
        pred$meta$n_realisation,
        owner = owner,
        label = labels[j],
        state = state
      )
    })
    rows <- dplyr::bind_rows(inner)
    if (pool == "none") {
      rows$pool <- "none"
      return(rows)
    }
    counts <- vapply(
      labels,
      function(label) {
        sum(pred$meta$group_counts[population == label])
      },
      numeric(1)
    )
    keys <- unique(rows[names(pred$keys)])
    seed <- if (is.null(pred$meta$mixture_seed)) 216 else pred$meta$mixture_seed
    return(effect_mix_rows(
      rows,
      keys,
      counts,
      pred$meta$n_realisation,
      seed = seed,
      label = if (length(labels) == 1L) labels else "pooled",
      state = state
    ))
  }
  if (pool == "none") {
    return(rows)
  }
  counts <- pool_group_counts(pred, pred)
  seed <- if (is.null(pred$meta$mixture_seed)) 216 else pred$meta$mixture_seed
  owner <- if (
    isTRUE(pred$meta$observed_levels) &&
      is.null(pred$meta$full_parts)
  ) {
    if (is.null(pred$meta$observed_owner)) {
      observed_mixture_owner(counts, pred$meta$n_realisation)
    } else {
      pred$meta$observed_owner
    }
  } else {
    NULL
  }
  effect_mix_rows(
    rows,
    pred$keys,
    counts,
    pred$meta$n_realisation,
    owner = owner,
    seed = seed,
    label = if (length(counts) == 1L) {
      as.character(pred$keys$group[1L])
    } else {
      "pooled"
    },
    state = state
  )
}

#' Select one group's effect at each aligned draw position
#' @noRd
effect_mix_rows <- function(
  rows,
  keys,
  counts,
  n,
  owner = NULL,
  seed = 216,
  label = "pooled",
  state
) {
  sets <- collect_group_realisations(rows, keys)
  out <- lapply(sets, function(group_rows) {
    lengths <- vapply(group_rows$draws, length, integer(1))
    selection <- if (is.null(owner)) {
      group_mixture_selection(lengths, counts, n, seed)
    } else {
      list(
        slots = lapply(seq_along(counts), function(g) which(owner == g)),
        selected = lapply(seq_along(counts), function(g) which(owner == g))
      )
    }
    combine <- function(column) {
      value <- rep(NA, n)
      for (g in seq_along(counts)) {
        value[selection$slots[[g]]] <-
          group_rows[[column]][[g]][selection$selected[[g]]]
      }
      value
    }
    lower <- max(group_rows$.lower)
    upper <- min(group_rows$.upper)
    value <- as.numeric(combine("draws"))
    censored <- as.logical(combine("censored_draw"))
    if (lower >= upper) {
      state$no_overlap <- TRUE
    }
    if (group_rows$x[1L] < lower || group_rows$x[1L] > upper) {
      value[] <- NA_real_
      censored[] <- FALSE
    }
    row <- group_rows[1L, , drop = FALSE]
    row$group <- factor(label, levels = label)
    row$pool <- "mixture"
    row$.source <- NA_integer_
    row$.lower <- lower
    row$.upper <- upper
    row$control[[1L]] <- as.numeric(combine("control"))
    row$asymptote[[1L]] <- as.numeric(combine("asymptote"))
    row$draws[[1L]] <- value
    row$censored_draw[[1L]] <- censored
    row
  })
  dplyr::bind_rows(out)
}

#' Summarise effect realisations in the standard toxval columns
#' @noRd
effect_summarise_rows <- function(rows, pred, prob_vals, draws) {
  key_cols <- names(pred$keys)
  summaries <- lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, , drop = FALSE]
    value <- row$draws[[1L]]
    valid <- is.finite(value)
    q <- if (any(valid)) {
      unname(stats::quantile(value[valid], prob_vals))
    } else {
      rep(NA_real_, 3L)
    }
    centre <- function(values) {
      values <- values[valid & is.finite(values)]
      if (length(values)) {
        unname(stats::quantile(values, prob_vals[1L]))
      } else {
        NA_real_
      }
    }
    out <- dplyr::bind_cols(
      tibble::tibble(metric = "effect_at", direction = row$direction),
      row[key_cols],
      tibble::tibble(
        estimate = q[1L],
        conf.low = q[2L],
        conf.high = q[3L],
        x = row$x,
        type = row$type,
        pool = row$pool,
        control = centre(row$control[[1L]]),
        asymptote = centre(row$asymptote[[1L]]),
        censored = mean(row$censored_draw[[1L]]),
        excluded = mean(!valid)
      )
    )
    if (draws) {
      out$draws <- list(tibble::tibble(
        .draw = seq_along(value),
        value.draw = value
      ))
    }
    out
  })
  new_toxval(dplyr::bind_rows(summaries), pred$meta)
}
