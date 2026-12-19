#' Distributional formulas of each fitted response
#' @param fit A brms fit.
#' @return The response formulas as a list.
#' @noRd
fitted_response_formulas <- function(fit) {
  if (brms::is.mvbrmsformula(fit$formula)) {
    fit$formula$forms
  } else {
    list(fit$formula)
  }
}

#' Grouping expressions in a fitted brms formula
#' @param fit A brms fit.
#' @return Group expressions with the fitted terms attached.
#' @noRd
fitted_group_terms <- function(fit) {
  walk <- function(expr) {
    if (!is.call(expr)) {
      return(list())
    }
    if (
      identical(expr[[1]], as.name("|")) ||
        identical(expr[[1]], as.name("||"))
    ) {
      return(list(expr))
    }
    unlist(lapply(as.list(expr)[-1], walk), recursive = FALSE)
  }
  forms <- unlist(
    lapply(fitted_response_formulas(fit), function(response) {
      c(list(response$formula), response$pforms)
    }),
    recursive = FALSE
  )
  terms <- unlist(lapply(forms, function(f) walk(f[[3]])), recursive = FALSE)
  groups <- lapply(terms, `[[`, 3L)
  labels <- vapply(groups, deparse1, character(1))
  out <- groups[!duplicated(labels)]
  attr(out, "re_terms") <- terms
  out
}

#' Observed combinations of terms that span concentrations
#' @param fit A brms fit or an object carrying its formula.
#' @param data The fitted observations.
#' @param x_var Predictor column name.
#' @param population_var Optional population grouping column.
#' @return Retained combinations, counts, controls and prediction formula, or `NULL`.
#' @noRd
observed_level_spec <- function(fit, data, x_var, population_var = NULL) {
  groups <- fitted_group_terms(fit)
  if (!length(groups)) {
    return(NULL)
  }
  spanning <- vapply(
    groups,
    function(group) {
      vars <- all.vars(group)
      if (!length(vars) || !all(vars %in% names(data))) {
        stop(
          "The fitted group term ",
          deparse1(group),
          " cannot be matched to its data columns.",
          call. = FALSE
        )
      }
      keys <- interaction(data[vars], drop = TRUE, lex.order = TRUE)
      any(vapply(
        split(data[[x_var]], keys),
        function(x) {
          length(unique(x[is.finite(x)])) > 1L
        },
        logical(1)
      ))
    },
    logical(1)
  )
  if (!any(spanning)) {
    return(NULL)
  }
  re_terms <- attr(groups, "re_terms")
  re_terms <- re_terms[vapply(
    re_terms,
    function(term) {
      deparse1(term[[3]]) %in% vapply(groups[spanning], deparse1, character(1))
    },
    logical(1)
  )]
  re_terms <- re_terms[!duplicated(vapply(re_terms, deparse1, character(1)))]
  groups <- groups[spanning]
  group_vars <- unique(unlist(lapply(groups, all.vars), use.names = FALSE))
  vars <- unique(c(population_var, group_vars))
  combinations <- unique(data[vars])
  rownames(combinations) <- NULL
  n <- integer(nrow(combinations))
  x <- vector("list", nrow(combinations))
  constants <- vector("list", nrow(combinations))
  response_vars <- unique(unlist(
    lapply(fitted_response_formulas(fit), function(response) {
      all.vars(response$formula[[2]])
    }),
    use.names = FALSE
  ))
  for (i in seq_len(nrow(combinations))) {
    keep <- rep(TRUE, nrow(data))
    for (v in vars) {
      keep <- keep & data[[v]] == combinations[[v]][i]
    }
    n[i] <- sum(keep)
    x[[i]] <- data[[x_var]][keep]
    candidates <- setdiff(names(data), c(x_var, response_vars))
    candidates <- candidates[vapply(
      data[candidates],
      function(values) {
        length(unique(values[keep])) == 1L
      },
      logical(1)
    )]
    constants[[i]] <- data[which(keep)[1], candidates, drop = FALSE]
  }
  spans <- vapply(
    x,
    function(v) length(unique(v[is.finite(v)])) > 1L,
    logical(1)
  )
  if (!any(spans)) {
    return(NULL)
  }
  excluded <- observed_level_labels(combinations[!spans, , drop = FALSE])
  combinations <- combinations[spans, , drop = FALSE]
  rownames(combinations) <- NULL
  rhs <- paste(
    vapply(
      re_terms,
      function(term) paste0("(", deparse1(term), ")"),
      character(1)
    ),
    collapse = " + "
  )
  re_formula <- stats::as.formula(
    paste("~", rhs),
    env = environment(fitted_response_formulas(fit)[[1]]$formula)
  )
  list(
    combinations = combinations,
    counts = n[spans],
    x = x[spans],
    constants = constants[spans],
    group_vars = group_vars,
    population_var = population_var,
    re_formula = re_formula,
    excluded = excluded,
    labels = observed_level_labels(combinations)
  )
}

#' Label observed combinations as bayesnec labels them
#' @param combinations Data frame with one row per combination.
#' @return Character labels in row order.
#' @noRd
observed_level_labels <- function(combinations) {
  vapply(
    seq_len(nrow(combinations)),
    function(i) {
      paste(
        paste0(
          names(combinations),
          "=",
          vapply(combinations[i, , drop = FALSE], as.character, character(1))
        ),
        collapse = ", "
      )
    },
    character(1)
  )
}

#' Grouping factors implied by one fitted group expression
#' @param expression A fitted group expression, possibly nested with `/`.
#' @return A list of variable sets for its grouping factors.
#' @noRd
observed_term_vars <- function(expression) {
  if (is.call(expression) && identical(expression[[1]], as.name("/"))) {
    outer <- observed_term_vars(expression[[2]])
    inner <- unique(c(outer[[length(outer)]], all.vars(expression[[3]])))
    return(c(outer, list(inner)))
  }
  list(all.vars(expression))
}

#' Assign observed levels of a joint refit with shared grouping terms paired
#' @param specs Observed-level specifications in joint level order.
#' @param fit The shared fitted brms model.
#' @param n Number of posterior draws.
#' @return One observed-level index vector per joint level.
#' @noRd
joint_observed_owners <- function(specs, fit, n) {
  terms <- lapply(specs, function(spec) {
    if (is.null(spec)) {
      return(NULL)
    }
    expressions <- fitted_group_terms(fit)
    vars <- unique(unlist(
      lapply(expressions, observed_term_vars),
      recursive = FALSE
    ))
    vars <- vars[vapply(
      vars,
      function(v) {
        all(v %in% spec$group_vars)
      },
      logical(1)
    )]
    out <- lapply(vars, function(v) {
      observed_level_labels(spec$combinations[v])
    })
    names(out) <- vapply(vars, paste, character(1), collapse = ":")
    out
  })
  term_names <- unique(unlist(lapply(terms, names), use.names = FALSE))
  shared <- term_names[vapply(
    term_names,
    function(term) {
      labels <- unlist(lapply(terms, `[[`, term), use.names = FALSE)
      anyDuplicated(labels) > 0L
    },
    logical(1)
  )]
  keys <- lapply(seq_along(specs), function(j) {
    if (is.null(specs[[j]])) {
      return(NULL)
    }
    parts <- lapply(shared, function(term) {
      value <- terms[[j]][[term]]
      if (is.null(value)) {
        rep(paste0("\001", j), length(specs[[j]]$counts))
      } else {
        value
      }
    })
    if (length(parts)) {
      do.call(paste, c(parts, sep = "\n"))
    } else {
      rep("", length(specs[[j]]$counts))
    }
  })
  weights <- lapply(specs, function(spec) {
    if (is.null(spec)) NULL else spec$counts
  })
  present <- which(!vapply(weights, is.null, logical(1)))
  owner <- coupled_level_owners(keys[present], weights[present], n)
  result <- vector("list", length(specs))
  result[present] <- owner
  result
}

#' Report combinations that occur at only one concentration
#' @param spec Observed-level specification.
#' @return `NULL`, invisibly.
#' @noRd
note_excluded_levels <- function(spec) {
  if (!length(spec$excluded)) {
    return(invisible(NULL))
  }
  message(
    "Group level(s) ",
    paste(spec$excluded, collapse = "; "),
    " were observed at one concentration, so they have no curve of their own and are left out of the estimate."
  )
  invisible(NULL)
}

#' Build one tested grid per observed level
#' @param spec Observed-level specification.
#' @param data_x Predictor values in the fitted data.
#' @param x_range Optional requested grid range.
#' @param resolution Number of grid nodes.
#' @param x_control `"own"`, `"shared"` or one number.
#' @param recorded_control A control recorded in a bayesnec fit, or `NULL`.
#' @return A shared numeric grid or a list of grids in level order.
#' @noRd
observed_level_grids <- function(
  spec,
  data_x,
  x_range,
  resolution,
  x_control,
  recorded_control = NULL
) {
  own <- is.null(x_control) || identical(x_control, "own")
  shared <- identical(x_control, "shared")
  global <- if (shared) {
    if (is.null(recorded_control)) {
      min(vapply(spec$x, min, numeric(1)))
    } else {
      recorded_control
    }
  } else if (own) {
    NULL
  } else {
    x_control
  }
  if (!own) {
    absent <- spec$labels[
      !vapply(spec$x, function(x) global %in% x, logical(1))
    ]
    if (length(absent)) {
      warning(
        "No observation at the shared control concentration, ",
        format(global),
        ", for group(s): ",
        paste(absent, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    # Validate the shared control once against the full fitted data.
    predict_grid(x_range, data_x, resolution, global)
  }
  controls <- if (own) {
    rep_len(
      if (is.null(recorded_control)) NA_real_ else recorded_control,
      length(spec$x)
    )
  } else {
    rep(global, length(spec$x))
  }
  if (own) {
    missing <- is.na(controls)
    controls[missing] <- vapply(spec$x[missing], min, numeric(1))
    # Validate the recorded control once against the full fitted data.
    predict_grid(
      x_range,
      data_x,
      resolution,
      if (is.null(recorded_control)) NULL else recorded_control
    )
  }
  grids <- lapply(seq_along(spec$x), function(i) {
    upper <- if (is.null(x_range)) {
      if (own) max(spec$x[[i]]) else max(data_x)
    } else {
      x_range[2]
    }
    grid <- function() {
      predict_grid(
        c(controls[i], upper),
        spec$x[[i]],
        resolution,
        controls[i],
        control_from_fit = own && !is.null(recorded_control)
      )
    }
    suppressWarnings(grid())
  })
  if (all(vapply(grids[-1], identical, logical(1), grids[[1]]))) {
    grids[[1]]
  } else {
    grids
  }
}

#' Predict one curve per observed level of a bayesnec fit
#' @param object A bayesnec single fit or model set.
#' @param spec Observed-level specification.
#' @param x_var Predictor column name.
#' @param group_var Optional spanning or population grouping name.
#' @param resolution Number of grid nodes.
#' @param x_range Optional requested grid range.
#' @param x_control `"own"`, `"shared"` or one number.
#' @param extrapolate Optional upper extension.
#' @param dpar Distributional component for a two-part fit, or `NULL`.
#' @return A prediction object with one curve per observed level.
#' @noRd
predict_bnec_observed <- function(
  object,
  spec,
  x_var,
  group_var,
  resolution,
  x_range,
  x_control,
  extrapolate,
  dpar = NULL
) {
  note_excluded_levels(spec)
  recorded <- bnec_recorded_x_control(object)
  source <- if (inherits(object, "bayesmanecfit")) {
    object$mod_fits[[1]]$fit$data
  } else {
    object$fit$data
  }
  grids <- observed_level_grids(
    spec,
    source[[x_var]],
    x_range,
    resolution,
    x_control,
    recorded
  )
  if (!is.list(grids)) {
    grids <- rep(list(grids), length(spec$x))
  }
  parts <- lapply(seq_along(spec$x), function(i) {
    level <- object
    level$observed_group <- spec$combinations[i, , drop = FALSE]
    level$level_x <- spec$x[[i]]
    level$re_formula <- spec$re_formula
    args <- list(
      object = level,
      x_var = x_var,
      group_var = NULL,
      resolution = resolution,
      x_range = range(grids[[i]]),
      x_control = grids[[i]][1],
      extrapolate = extrapolate
    )
    if (!is.null(dpar)) {
      args$dpar <- dpar
    }
    withCallingHandlers(
      if (inherits(object, "bayesmanecfit")) {
        do.call(toxval_predict.bayesmanecfit, args)
      } else {
        do.call(toxval_predict.bayesnecfit, args)
      },
      warning = function(w) {
        if (
          grepl(
            "lies outside the range of the data",
            conditionMessage(w),
            fixed = TRUE
          )
        ) {
          invokeRestart("muffleWarning")
        }
      }
    )
  })
  curve_grids <- lapply(parts, `[[`, "x_vec")
  curves <- lapply(parts, function(part) part$curves[[1]])
  meta <- parts[[1]]$meta
  if (!is.null(meta$sig_val)) {
    meta$sig_val <- rep(meta$sig_val, length(curves))
  }
  meta$resolution <- lengths(curve_grids)
  meta$x_range <- lapply(curve_grids, range)
  meta$x_control <- vapply(curve_grids, `[[`, numeric(1), 1L)
  if (
    any(vapply(
      parts,
      function(part) !is.null(part$meta$x_original_range),
      logical(1)
    ))
  ) {
    meta$x_original_range <- lapply(parts, function(part) {
      part$meta$x_original_range
    })
    meta$x_original_resolution <- vapply(
      parts,
      function(part) part$meta$x_original_resolution,
      numeric(1)
    )
  }
  meta$group_var <- if (is.null(group_var)) {
    paste(spec$group_vars, collapse = ":")
  } else {
    group_var
  }
  meta$group_counts <- stats::setNames(as.numeric(spec$counts), spec$labels)
  meta$observed_levels <- TRUE
  if (inherits(object, "bayesmanecfit")) {
    models <- names(object$mod_fits)
    weights <- stats::setNames(object$mod_stats[models, "wi"], models)
    n_full <- min(vapply(
      object$mod_fits,
      function(part) {
        brms::ndraws(part$fit)
      },
      numeric(1)
    ))
    index <- bnec_draw_index(object, models, weights, n_full)
    per_equation <- observed_mixture_owner(spec$counts, n_full)
    meta$observed_owner <- unlist(
      lapply(models, function(model) {
        per_equation[index$rows[[model]]]
      }),
      use.names = FALSE
    )
  }
  if (!is.null(spec$population_var)) {
    if (inherits(object, "bayesmanecfit")) {
      owners <- population_level_owners(spec, n_full)
      meta$population_owner <- lapply(owners, function(owner) {
        unlist(
          lapply(models, function(model) {
            owner[index$rows[[model]]]
          }),
          use.names = FALSE
        )
      })
    } else {
      meta$population_owner <- population_level_owners(spec, nrow(curves[[1]]))
    }
  }
  meta$population_group <- if (!is.null(spec$population_var)) {
    as.character(spec$combinations[[spec$population_var]])
  } else {
    NULL
  }
  if (!is.null(meta$model_control)) {
    meta$model_control <- lapply(parts, function(part) {
      part$meta$model_control[[1]]
    })
  }
  new_toxval_pred(
    curves = curves,
    keys = group_keys(spec$labels),
    x_vec = curve_grids,
    threshold = if (
      all(vapply(parts, function(part) is.null(part$threshold), logical(1)))
    ) {
      NULL
    } else {
      lapply(parts, function(part) part$threshold[[1]])
    },
    asymptote = lapply(parts, function(part) part$asymptote[[1]]),
    meta = meta
  )
}
