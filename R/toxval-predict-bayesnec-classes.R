#' Observation data for one fitted bayesnec level
#' @param fit A single fit or model average.
#' @return The data used by its first equation.
#' @noRd
bnec_level_data <- function(fit) {
  if (inherits(fit, "bayesmanecfit")) {
    return(fit$mod_fits[[1]]$fit$data)
  }
  fit$fit$data
}

#' Control of one fitted bayesnec level
#' @param fit A single fit or model average.
#' @param x_var Name of the predictor column.
#' @return The recorded control, or the lowest observed concentration.
#' @noRd
bnec_level_control <- function(fit, x_var) {
  recorded <- bnec_recorded_x_control(fit)
  if (is.null(recorded)) min(bnec_level_data(fit)[[x_var]]) else recorded
}

#' Extend a bayesnec level grid on the fitted predictor scale when needed
#' @param object A fit whose formula describes the predictor.
#' @param base The recorded, unextended grid.
#' @param x_var Name of the recorded predictor.
#' @param extrapolate Requested extension.
#' @return A recorded grid with its fitted axis and original range marked.
#' @noRd
bnec_level_grid <- function(object, base, x_var, extrapolate) {
  upper <- extrapolation_upper(extrapolate, base, report_lower = FALSE)
  if (!identical(extrapolate, FALSE)) {
    report_ignored_lower(extrapolate, base)
  }
  extending <- !is.null(upper) && upper > utils::tail(base, 1L)
  fitted <- bnec_fitted_grid(
    object,
    base,
    x_var,
    upper = if (extending) upper else NULL,
    limits = if (identical(extrapolate, FALSE)) NULL else extrapolate
  )
  x_vec <- if (!is.null(fitted)) {
    fitted$recorded
  } else if (extending) {
    extend_prediction_grid(base, upper)
  } else {
    base
  }
  if (extending) {
    attr(x_vec, "original_range") <- range(base)
  }
  if (is.null(fitted)) {
    x_vec <- effect_grid_values(x_vec)
  }
  if (!is.null(fitted)) {
    attr(x_vec, "fitted_axis") <- fitted$axis
  }
  x_vec
}

#' Assemble predictions of separately identified bayesnec levels
#' @param object The grouped or joint fit.
#' @param parts One prediction object per fitted level.
#' @param x_var Name of the predictor column.
#' @param family Name of the response family.
#' @return One grouped `toxval_pred` with level draws paired by index.
#' @noRd
assemble_bnec_levels <- function(object, parts, x_var, family) {
  n <- min(vapply(parts, function(part) part$meta$n_realisation, integer(1)))
  nested <- any(vapply(
    parts,
    function(part) {
      isTRUE(part$meta$observed_levels)
    },
    logical(1)
  ))
  labels <- unlist(
    Map(
      function(part, level) {
        if (isTRUE(part$meta$observed_levels)) {
          paste0(level, ": ", as.character(part$keys$group))
        } else {
          level
        }
      },
      parts,
      object$levels
    ),
    use.names = FALSE
  )
  population <- rep(object$levels, lengths(lapply(parts, `[[`, "curves")))
  curves <- unlist(
    lapply(parts, function(part) {
      lapply(part$curves, function(curve) curve[seq_len(n), , drop = FALSE])
    }),
    recursive = FALSE
  )
  grids <- unlist(
    lapply(parts, function(part) {
      if (is.list(part$x_vec)) part$x_vec else list(part$x_vec)
    }),
    recursive = FALSE
  )
  asymptote <- unlist(
    lapply(parts, function(part) {
      lapply(part$asymptote, function(value) {
        if (is.null(value)) {
          return(NULL)
        }
        lapply(value, `[`, seq_len(n))
      })
    }),
    recursive = FALSE
  )
  controls <- unlist(
    lapply(parts, function(part) {
      if (is.null(part$control)) {
        return(rep(list(NULL), length(part$curves)))
      }
      lapply(part$control, `[`, seq_len(n))
    }),
    recursive = FALSE
  )
  counts <- unlist(
    lapply(seq_along(parts), function(i) {
      part <- parts[[i]]
      if (isTRUE(part$meta$observed_levels)) {
        unname(part$meta$group_counts)
      } else {
        object$n[i]
      }
    }),
    use.names = FALSE
  )
  owners <- if (nested) {
    stats::setNames(
      lapply(parts, function(part) {
        if (isTRUE(part$meta$observed_levels)) {
          owner <- part$meta$observed_owner
          if (is.null(owner)) {
            owner <- observed_mixture_owner(
              unname(part$meta$group_counts),
              part$meta$n_realisation
            )
          }
          return(owner[seq_len(n)])
        }
        rep(1L, n)
      }),
      object$levels
    )
  } else {
    NULL
  }
  model_control <- unlist(
    lapply(parts, function(part) {
      if (is.null(part$meta$model_control)) {
        return(rep(list(NULL), length(part$curves)))
      }
      part$meta$model_control
    }),
    recursive = FALSE
  )
  if (all(vapply(model_control, is.null, logical(1)))) {
    model_control <- NULL
  }
  draw_model <- if (is.null(model_control)) {
    NULL
  } else {
    unlist(
      lapply(parts, function(part) {
        source <- part$meta$draw_model
        if (is.null(source)) {
          source <- rep("single", part$meta$n_realisation)
        }
        rep(list(source[seq_len(n)]), length(part$curves))
      }),
      recursive = FALSE
    )
  }
  if (!is.null(draw_model)) {
    for (i in seq_along(model_control)) {
      if (is.null(model_control[[i]])) {
        model_control[[i]] <- list(
          single = if (is.null(controls[[i]])) {
            curves[[i]][, 1L]
          } else {
            controls[[i]]
          }
        )
      }
    }
  }
  meta <- build_meta(
    object,
    grids,
    x_var,
    curves,
    group_var = object$group_var,
    realisation = "draws",
    family = family,
    group_counts = stats::setNames(counts, labels),
    observed_levels = nested,
    population_group = if (nested) population else NULL,
    population_owner = owners,
    # A two-part fit with one threshold supplies an all-NA vector. Only
    # a missing vector identifies a level fitted to a smooth equation.
    smooth_levels = unname(rep(
      vapply(parts, function(part) is.null(part$threshold), logical(1)),
      lengths(lapply(parts, `[[`, "curves"))
    )),
    model_control = model_control,
    draw_model = draw_model,
    draw_lengths = vapply(
      parts,
      function(part) part$meta$n_realisation,
      integer(1)
    ),
    mixture_seed = if (
      inherits(object, "bayesnecgroupfit") && !is.null(object$level_seeds)
    ) {
      sum(object$level_seeds)
    } else {
      NULL
    }
  )
  meta$sig_val <- unlist(
    lapply(parts, function(part) {
      rep_len(part$meta$sig_val, length(part$curves))
    }),
    use.names = FALSE
  )
  if (
    inherits(object, "bayesnecgroupfit") &&
      any(meta$draw_lengths != n)
  ) {
    meta$full_parts <- stats::setNames(pack_bnec_parts(parts, n), object$levels)
  }
  if (
    any(vapply(
      parts,
      function(part) {
        !is.null(part$meta$x_original_range)
      },
      logical(1)
    ))
  ) {
    ranges <- unlist(
      lapply(parts, function(part) {
        if (is.list(part$x_vec)) {
          Map(
            function(grid, original) {
              if (is.null(original)) range(grid) else original
            },
            part$x_vec,
            part$meta$x_original_range
          )
        } else {
          list(
            if (is.null(part$meta$x_original_range)) {
              range(part$x_vec)
            } else {
              part$meta$x_original_range
            }
          )
        }
      }),
      recursive = FALSE
    )
    meta$x_original_range <- ranges
    meta$x_original_resolution <- vapply(
      seq_along(grids),
      function(i) {
        sum(grids[[i]] <= ranges[[i]][2L])
      },
      integer(1)
    )
  }
  new_toxval_pred(
    curves = curves,
    keys = group_keys(labels),
    threshold = unname(unlist(
      lapply(parts, function(part) {
        if (is.null(part$threshold)) {
          return(rep(list(rep(NA_real_, n)), length(part$curves)))
        }
        lapply(part$threshold, `[`, seq_len(n))
      }),
      recursive = FALSE
    )),
    x_vec = grids,
    control = if (all(vapply(controls, is.null, logical(1)))) {
      NULL
    } else {
      controls
    },
    asymptote = if (all(vapply(asymptote, is.null, logical(1)))) {
      NULL
    } else {
      asymptote
    },
    meta = meta
  )
}

#' Predict the separately fitted levels of a bayesnec group
#' @param object A `bayesnecgroupfit`.
#' @param x_var Optional predictor name.
#' @param group_var Optional grouping name, which must match the fit.
#' @param resolution Number of grid values.
#' @param x_range Optional search range.
#' @param x_control Control choice for the levels.
#' @param extrapolate Optional upper extension.
#' @return A grouped `toxval_pred`.
#' @noRd
predict_bnec_group <- function(
  object,
  x_var,
  group_var,
  resolution,
  x_range,
  x_control,
  extrapolate
) {
  if (!is.null(group_var) && !identical(group_var, object$group_var)) {
    chk::abort_chk(
      "`group_var` must name the fitted grouping variable, ",
      chk::cc(object$group_var),
      "."
    )
  }
  x_var <- bnec_x_var(object$formula, object$data, x_var)
  controls <- vapply(object$fits, bnec_level_control, numeric(1), x_var)
  control <- if (identical(x_control, "shared")) min(controls) else x_control
  if (identical(control, "own") && !is.null(x_range)) {
    predict_grid(x_range, object$data[[x_var]], resolution, min(controls))
  }
  if (is.numeric(control)) {
    absent <- object$levels[
      !vapply(
        object$fits,
        function(fit) {
          control %in% bnec_level_data(fit)[[x_var]]
        },
        logical(1)
      )
    ]
    if (length(absent)) {
      warning(
        "No observation at the shared control concentration, ",
        format(control),
        ", for group(s): ",
        paste(absent, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  parts <- lapply(seq_along(object$fits), function(i) {
    tryCatch(
      {
        fit <- object$fits[[i]]
        level_control <- if (identical(control, "own")) {
          unname(controls[i])
        } else {
          control
        }
        range_i <- if (identical(control, "own")) {
          if (is.null(x_range)) NULL else c(level_control, x_range[2L])
        } else if (is.null(x_range)) {
          c(level_control, max(object$data[[x_var]]))
        } else {
          x_range
        }
        withCallingHandlers(
          toxval_predict(
            fit,
            x_var = x_var,
            resolution = resolution,
            x_range = range_i,
            x_control = if (identical(control, "own")) {
              "own"
            } else {
              level_control
            },
            extrapolate = extrapolate
          ),
          warning = function(w) {
            if (
              !identical(control, "own") &&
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
      },
      error = function(e) {
        chk::abort_chk(
          "Level ",
          chk::cc(object$levels[i]),
          ": ",
          conditionMessage(e)
        )
      }
    )
  })
  assemble_bnec_levels(object, parts, x_var, object$family$family)
}

#' Prediction data for one level of a joint bayesnec refit
#' @param object A `bayesnecjointfit`.
#' @param level A fitted level name.
#' @param x_vec Predictor grid for that level.
#' @param x_var Name of the predictor column.
#' @return A data frame with one row per grid value at the named level.
#' @noRd
bnec_joint_grid <- function(object, level, x_vec, x_var) {
  newdata <- bayesnec::bnec_newdata(
    object,
    resolution = length(x_vec),
    x_range = range(x_vec)
  )
  newdata <- newdata[
    as.character(newdata[[object$group_var]]) == level,
    ,
    drop = FALSE
  ]
  if (nrow(newdata) != length(x_vec)) {
    chk::abort_chk(
      "The joint refit did not provide one prediction row per grid value for level ",
      chk::cc(level),
      "."
    )
  }
  newdata[[x_var]] <- as.numeric(x_vec)
  newdata
}

#' Asymptotes of one level of a joint bayesnec refit
#' @param object A `bayesnecjointfit`.
#' @param level A fitted level name.
#' @param newdata Prediction data for the level.
#' @param re_formula Formula selecting the spanning group terms.
#' @return Lower and upper asymptote vectors, one value per posterior draw.
#' @noRd
bnec_joint_asymptote <- function(
  object,
  level,
  newdata,
  re_formula = NA
) {
  tryCatch(
    bnec_asymptote(object$fit, newdata, re_formula, level = TRUE),
    error = function(e) {
      chk::abort_chk(
        "Cannot read the asymptote for level ",
        chk::cc(level),
        ": ",
        conditionMessage(e)
      )
    }
  )
}

#' Predict one observed curve in a joint bayesnec level
#' @param object A `bayesnecjointfit`.
#' @param level A fitted level name.
#' @param x_vec Its prediction grid.
#' @param x_var Name of the predictor column.
#' @param observed_group Optional observed group values.
#' @param re_formula Formula selecting the spanning group terms.
#' @return One ungrouped `toxval_pred`.
#' @noRd
bnec_joint_level_curve <- function(
  object,
  level,
  x_vec,
  x_var,
  observed_group = NULL,
  re_formula = NA
) {
  newdata <- bnec_joint_grid(object, level, x_vec, x_var)
  if (!is.null(observed_group)) {
    for (name in names(observed_group)) {
      newdata[[name]] <- rep(observed_group[[name]], nrow(newdata))
    }
  }
  curve <- brms::posterior_epred(
    object,
    newdata = newdata,
    re_formula = re_formula
  )
  chk_defined_grid(list(curve), x_vec)
  new_toxval_pred(
    curves = list(curve),
    keys = group_keys(),
    x_vec = unmark_prediction_grid(x_vec),
    threshold = bnec_threshold(
      object,
      newdata,
      x_vec,
      re_formula,
      level = level
    ),
    asymptote = list(bnec_joint_asymptote(
      object,
      level,
      newdata,
      re_formula
    )),
    meta = build_meta(
      object,
      x_vec,
      x_var,
      list(curve),
      realisation = "draws",
      family = object$fit$family$family
    )
  )
}

#' Predict levels of a joint bayesnec refit
#' @param object A `bayesnecjointfit`.
#' @param x_var Optional predictor name.
#' @param group_var Optional grouping name, which must match the fit.
#' @param resolution Number of grid values.
#' @param x_range Optional search range.
#' @param x_control Control choice for the levels.
#' @param extrapolate Optional upper extension.
#' @return A grouped `toxval_pred` with aligned posterior draws.
#' @noRd
predict_bnec_joint <- function(
  object,
  x_var,
  group_var,
  resolution,
  x_range,
  x_control,
  extrapolate
) {
  if (!is.null(group_var) && !identical(group_var, object$group_var)) {
    chk::abort_chk(
      "`group_var` must name the fitted grouping variable, ",
      chk::cc(object$group_var),
      "."
    )
  }
  x_var <- bnec_x_var(object$bayesnecformula, object$data, x_var)
  data_x <- split(
    object$data[[x_var]],
    factor(
      object$data[[object$group_var]],
      levels = object$levels
    )
  )
  recorded <- bnec_recorded_x_control(object)
  controls <- if (is.null(recorded)) {
    vapply(data_x, min, numeric(1))
  } else {
    rep(recorded, length(object$levels))
  }
  control <- if (identical(x_control, "shared")) min(controls) else x_control
  if (identical(control, "own") && !is.null(x_range)) {
    predict_grid(x_range, object$data[[x_var]], resolution, min(controls))
  }
  if (is.numeric(control)) {
    absent <- object$levels[
      !vapply(data_x, function(x) control %in% x, logical(1))
    ]
    if (length(absent)) {
      warning(
        "No observation at the shared control concentration, ",
        format(control),
        ", for group(s): ",
        paste(absent, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
  }
  level_data <- lapply(object$levels, function(level) {
    object$data[
      as.character(object$data[[object$group_var]]) == level,
      ,
      drop = FALSE
    ]
  })
  specs <- lapply(level_data, function(data) {
    observed_level_spec(object$fit, data, x_var)
  })
  coupled_owner <- if (all(vapply(specs, is.null, logical(1)))) {
    NULL
  } else {
    stats::setNames(
      joint_observed_owners(specs, object$fit, brms::ndraws(object$fit)),
      object$levels
    )
  }
  parts <- lapply(seq_along(object$levels), function(i) {
    tryCatch(
      {
        level <- object$levels[i]
        spec <- specs[[i]]
        range_i <- if (identical(control, "own") && !is.null(x_range)) {
          c(unname(controls[i]), x_range[2L])
        } else {
          x_range
        }
        if (!is.null(spec)) {
          note_excluded_levels(spec)
          grids <- observed_level_grids(
            spec,
            data_x[[i]],
            range_i,
            resolution,
            control,
            recorded_control = if (identical(control, "own")) {
              recorded
            } else {
              NULL
            }
          )
          if (!is.list(grids)) {
            grids <- rep(list(grids), length(spec$x))
          }
          grids <- lapply(grids, function(grid) {
            bnec_level_grid(object, grid, x_var, extrapolate)
          })
          curves <- lapply(seq_along(grids), function(j) {
            bnec_joint_level_curve(
              object,
              level,
              grids[[j]],
              x_var,
              spec$combinations[j, , drop = FALSE],
              spec$re_formula
            )
          })
          values <- lapply(curves, function(curve) curve$curves[[1]])
          meta <- build_meta(
            object,
            grids,
            x_var,
            values,
            group_var = paste(spec$group_vars, collapse = ":"),
            realisation = "draws",
            family = object$fit$family$family,
            group_counts = stats::setNames(
              as.numeric(spec$counts),
              spec$labels
            ),
            observed_levels = TRUE,
            observed_owner = if (is.null(coupled_owner)) {
              observed_mixture_owner(spec$counts, nrow(values[[1]]))
            } else {
              coupled_owner[[level]]
            }
          )
          return(new_toxval_pred(
            curves = values,
            keys = group_keys(spec$labels),
            x_vec = unmark_prediction_grid(grids),
            threshold = if (!is.null(curves[[1]]$threshold)) {
              lapply(curves, function(curve) curve$threshold[[1]])
            },
            asymptote = lapply(curves, function(curve) curve$asymptote[[1]]),
            meta = meta
          ))
        }
        start <- if (identical(control, "own")) {
          unname(controls[i])
        } else {
          control
        }
        grid <- withCallingHandlers(
          predict_grid(
            if (is.null(x_range)) {
              if (identical(control, "own")) {
                NULL
              } else {
                c(start, max(object$data[[x_var]]))
              }
            } else {
              range_i
            },
            data_x[[i]],
            resolution,
            start,
            control_from_fit = identical(control, "own") && !is.null(recorded)
          ),
          warning = function(w) {
            if (
              !identical(control, "own") &&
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
        x_vec <- bnec_level_grid(object, grid, x_var, extrapolate)
        bnec_joint_level_curve(object, level, x_vec, x_var)
      },
      error = function(e) {
        chk::abort_chk(
          "Level ",
          chk::cc(object$levels[i]),
          ": ",
          conditionMessage(e)
        )
      }
    )
  })
  object$n <- as.numeric(table(factor(
    object$data[[object$group_var]],
    levels = object$levels
  )))
  assemble_bnec_levels(
    object,
    parts,
    x_var,
    object$fit$family$family
  )
}

#' Closed-form expectation of a positive count
#' @param mu Draws of the untruncated mean.
#' @param family Count family name.
#' @param shape Negative-binomial shape draws, if needed.
#' @return A matrix of conditional positive means.
#' @noRd
bnec_positive_count_mean <- function(mu, family, shape = NULL) {
  nonzero <- if (family == "poisson") {
    -expm1(-mu)
  } else {
    -expm1(-shape * log1p(mu / shape))
  }
  out <- mu / nonzero
  out[nonzero == 0] <- 1
  out
}

#' Name the zero block of a two-part family
#' @param family Family name of a two-part bayesnec fit.
#' @return `"zi"` for a zero-inflated family, or `"hu"` for a hurdle family.
#' @noRd
bnec_zero_dpar <- function(family) {
  if (startsWith(family, "zero_inflated_")) "zi" else "hu"
}

#' Read a two-part family without private bayesnec helpers
#' @param object A two-part bayesnec fit.
#' @param newdata Prediction rows.
#' @param dpar Selected block, or `NULL` for the combined mean.
#' @param re_formula Formula for a spanning group term.
#' @return A draws-by-grid expected-response matrix.
#' @noRd
bnec_two_part_curve <- function(object, newdata, dpar, re_formula) {
  family <- object$fit$family$family
  zero <- bnec_zero_dpar(family)
  if (!is.null(dpar) && dpar == zero) {
    return(
      1 -
        brms::posterior_epred(
          object$fit,
          newdata = newdata,
          dpar = zero,
          re_formula = re_formula
        )
    )
  }
  count <- family %in% c("hurdle_poisson", "hurdle_negbinomial")
  if (!count && is.null(dpar)) {
    return(brms::posterior_epred(
      object,
      newdata = newdata,
      re_formula = re_formula
    ))
  }
  mu <- brms::posterior_epred(
    object$fit,
    newdata = newdata,
    dpar = "mu",
    re_formula = re_formula
  )
  if (count) {
    shape <- if (family == "hurdle_negbinomial") {
      brms::posterior_epred(
        object$fit,
        newdata = newdata,
        dpar = "shape",
        re_formula = re_formula
      )
    } else {
      NULL
    }
    mu <- bnec_positive_count_mean(
      mu,
      sub("^hurdle_", "", family),
      shape
    )
  }
  if (!is.null(dpar)) {
    return(mu)
  }
  survival <- 1 -
    brms::posterior_epred(
      object$fit,
      newdata = newdata,
      dpar = zero,
      re_formula = re_formula
    )
  mu * survival
}

#' Asymptote for one block of a two-part family
#' @param object A two-part bayesnec fit.
#' @param dpar The mean or zero-block name.
#' @param newdata Prediction rows for shape and level effects.
#' @param re_formula Formula for a spanning group term.
#' @return Lower and upper asymptote vectors.
#' @noRd
bnec_two_part_asymptote <- function(object, dpar, newdata, re_formula) {
  n <- brms::ndraws(object$fit)
  if (dpar %in% c("hu", "zi")) {
    parameter <- paste0(dpar, "bot")
    coefficient <- paste0("b_", parameter, "_Intercept")
    lower <- if (
      parameter %in%
        names(object$fit$formula$pforms) &&
        !is.null(object$observed_group)
    ) {
      unname(brms::posterior_linpred(
        object$fit,
        newdata = newdata[1, , drop = FALSE],
        nlpar = parameter,
        re_formula = re_formula,
        transform = TRUE
      )[, 1])
    } else if (coefficient %in% brms::variables(object$fit)) {
      unname(as.matrix(object$fit, variable = coefficient)[, 1])
    } else {
      rep(0, n)
    }
    return(list(decreasing = lower, increasing = rep(1, n)))
  }
  out <- bnec_asymptote(object$fit, newdata, re_formula)
  family <- object$fit$family$family
  if (
    family %in%
      c("hurdle_poisson", "hurdle_negbinomial") &&
      any(!is.na(out$decreasing))
  ) {
    shape <- if (family == "hurdle_negbinomial") {
      unname(brms::posterior_epred(
        object$fit,
        newdata = newdata[1, , drop = FALSE],
        dpar = "shape",
        re_formula = re_formula
      )[, 1])
    } else {
      NULL
    }
    out$decreasing <- bnec_positive_count_mean(
      out$decreasing,
      sub("^hurdle_", "", family),
      shape
    )
  }
  out
}

#' Predict one component of a hurdle pair
#' @param fit A component's bayesnec fit.
#' @param newdata Data on the desired predictor grid.
#' @param re_formula Formula for a spanning group term.
#' @return A draws-by-grid expected-response matrix.
#' @noRd
bnec_hurdle_part <- function(fit, newdata, re_formula) {
  if (
    !inherits(fit, "bayesmanecfit") &&
      isTRUE(attr(fit$bayesnecformula, "bayesnec_internal_truncation")) &&
      fit$fit$family$family %in% c("poisson", "negbinomial")
  ) {
    family <- fit$fit$family$family
    mu <- brms::posterior_epred(
      fit$fit,
      newdata = newdata,
      dpar = "mu",
      re_formula = re_formula
    )
    shape <- if (family == "negbinomial") {
      brms::posterior_epred(
        fit$fit,
        newdata = newdata,
        dpar = "shape",
        re_formula = re_formula
      )
    } else {
      NULL
    }
    return(bnec_positive_count_mean(mu, family, shape))
  }
  brms::posterior_epred(
    if (inherits(fit, "prebayesnecfit")) fit$fit else fit,
    newdata = newdata,
    re_formula = re_formula
  )
}

#' Read one paired hurdle curve at its observed level
#' @param object A hurdle fit.
#' @param x_vec Recorded prediction grid.
#' @param x_var Predictor column name.
#' @param which Selected component or combined response.
#' @param observed_group Observed group values, or `NULL`.
#' @param re_formula Formula for the observed group terms.
#' @return The selected curve matrix and separately predicted control draws.
#' @noRd
bnec_hurdle_curve <- function(
  object,
  x_vec,
  x_var,
  which,
  observed_group = NULL,
  re_formula = NA
) {
  prediction_data <- function(fit, values) {
    single <- length(values) == 1L
    span <- if (single) x_vec[1:2] else values
    newdata <- bayesnec::bnec_newdata(
      fit,
      resolution = length(span),
      x_range = range(span)
    )
    if (single) {
      newdata <- newdata[1L, , drop = FALSE]
    }
    newdata[[x_var]] <- as.numeric(values)
    if (!is.null(observed_group)) {
      for (name in names(observed_group)) {
        newdata[[name]] <- rep(observed_group[[name]], nrow(newdata))
      }
    }
    newdata
  }
  component <- function(fit) {
    data <- prediction_data(fit, x_vec)
    nd <- prediction_data(fit, x_vec[1])
    list(
      curve = bnec_hurdle_part(fit, data, re_formula),
      control = bnec_hurdle_part(fit, nd, re_formula)[, 1],
      nd = nd
    )
  }
  if (which == "combined") {
    g <- component(object$growth)
    s <- component(object$survival)
    idx <- seq_len(min(nrow(g$curve), nrow(s$curve)))
    curve <- g$curve[idx, , drop = FALSE] * s$curve[idx, , drop = FALSE]
    chk_defined_grid(list(curve), x_vec)
    return(list(curve = curve, control = g$control[idx] * s$control[idx]))
  }
  fit <- object[[which]]
  selected <- component(fit)
  curve <- selected$curve
  control <- selected$control
  nd <- selected$nd
  chk_defined_grid(list(curve), x_vec)
  if (inherits(fit, "bayesmanecfit")) {
    models <- names(fit$mod_fits)
    controls <- lapply(fit$mod_fits, function(model) {
      bnec_hurdle_part(model, nd, re_formula)[, 1]
    })
    weights <- stats::setNames(fit$mod_stats[models, "wi"], models)
    index <- bnec_draw_index(fit, models, weights, min(lengths(controls)))
    return(list(
      curve = curve,
      control = control,
      threshold = bnec_set_threshold(
        fit$mod_fits,
        index$rows,
        nd,
        x_vec,
        re_formula
      ),
      nec_set = list(
        draw_model = rep(models, lengths(index$rows)),
        model_control = list(controls)
      )
    ))
  }
  threshold <- bnec_threshold(fit, nd, x_vec, re_formula)
  list(
    curve = curve,
    control = control,
    threshold = if (is.null(threshold)) {
      rep(NA_real_, nrow(curve))
    } else {
      threshold[[1]]
    }
  )
}

#' Predict the paired parts of a bayesnec hurdle fit
#' @param object A `bayesnechurdlefit`.
#' @param x_var Optional predictor name.
#' @param group_var Optional grouping name.
#' @param resolution Number of grid values.
#' @param x_range Optional search range.
#' @param x_control Control choice.
#' @param extrapolate Optional upper extension.
#' @param which `"combined"`, `"growth"` or `"survival"`.
#' @return A `toxval_pred` of the selected expected response.
#' @noRd
predict_bnec_hurdle <- function(
  object,
  x_var,
  group_var,
  resolution,
  x_range,
  x_control,
  extrapolate,
  which
) {
  if (!is.null(group_var)) {
    chk::abort_chk(
      "`group_var` is unavailable for a hurdle pair; the fitted parts share one response curve."
    )
  }
  which <- match.arg(which, c("combined", "growth", "survival"))
  x_var <- bnec_x_var(object$formula, object$data, x_var)
  recorded <- bnec_recorded_x_control(object$survival)
  family <- if (which == "survival") {
    "bernoulli"
  } else {
    fit <- if (inherits(object$growth, "bayesmanecfit")) {
      object$growth$mod_fits[[1]]
    } else {
      object$growth
    }
    fit$fit$family$family
  }
  spec <- observed_level_spec(
    object$survival$fit,
    object$survival$fit$data,
    x_var
  )
  if (!is.null(spec)) {
    note_excluded_levels(spec)
    grids <- observed_level_grids(
      spec,
      object$data[[x_var]],
      x_range,
      resolution,
      x_control,
      recorded
    )
    if (!is.list(grids)) {
      grids <- rep(list(grids), length(spec$x))
    }
    grids <- lapply(grids, function(grid) {
      bnec_level_grid(object$survival, grid, x_var, extrapolate)
    })
    parts <- lapply(seq_along(grids), function(i) {
      bnec_hurdle_curve(
        object,
        grids[[i]],
        x_var,
        which,
        spec$combinations[i, , drop = FALSE],
        spec$re_formula
      )
    })
    curves <- lapply(parts, `[[`, "curve")
    meta <- build_meta(
      object,
      grids,
      x_var,
      curves,
      group_var = paste(spec$group_vars, collapse = ":"),
      realisation = "draws",
      family = family,
      group_counts = stats::setNames(spec$counts, spec$labels),
      observed_levels = TRUE,
      observed_owner = observed_mixture_owner(spec$counts, nrow(curves[[1]])),
      component = which,
      relative_unavailable = TRUE
    )
    if (!is.null(parts[[1]]$nec_set)) {
      meta$nec_set <- list(
        draw_model = parts[[1]]$nec_set$draw_model,
        model_control = lapply(parts, function(part) {
          part$nec_set$model_control[[1]]
        })
      )
    }
    return(new_toxval_pred(
      curves = curves,
      keys = group_keys(spec$labels),
      x_vec = unmark_prediction_grid(grids),
      threshold = if (which != "combined") lapply(parts, `[[`, "threshold"),
      control = lapply(parts, `[[`, "control"),
      meta = meta
    ))
  }
  control <- if (is.numeric(x_control)) {
    x_control
  } else if (identical(x_control, "shared")) {
    if (is.null(recorded)) min(object$data[[x_var]]) else recorded
  } else {
    recorded
  }
  base <- predict_grid(
    x_range,
    object$data[[x_var]],
    resolution,
    control,
    control_from_fit = identical(x_control, "own") && !is.null(recorded)
  )
  x_vec <- bnec_level_grid(object$survival, base, x_var, extrapolate)
  part <- bnec_hurdle_curve(object, x_vec, x_var, which)
  # Survival determines the grid even for growth alone. A survival model
  # set has no direct brms fit, so check its first equation for group terms.
  observed_set <- function(fit) {
    if (!inherits(fit, "bayesmanecfit")) {
      return(FALSE)
    }
    first <- fit$mod_fits[[1]]$fit
    !is.null(observed_level_spec(first, first$data, x_var))
  }
  curve <- part$curve
  new_toxval_pred(
    curves = list(curve),
    keys = group_keys(),
    x_vec = unmark_prediction_grid(x_vec),
    threshold = if (which != "combined") list(part$threshold),
    control = list(part$control),
    meta = build_meta(
      object,
      x_vec,
      x_var,
      list(curve),
      realisation = "draws",
      family = family,
      component = which,
      nec_set = part$nec_set,
      nec_observed_set = which != "combined" &&
        (observed_set(object$survival) ||
          (which == "growth" && observed_set(object$growth))),
      relative_unavailable = TRUE
    )
  )
}
