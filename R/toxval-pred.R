#' Realisations of a fitted curve over a predictor grid
#'
#' A `toxval_pred` holds realisations of one or more fitted curves (posterior
#' draws for a Bayesian fit, parametric bootstrap replicates for a frequentist
#' one) evaluated over a predictor grid for each curve. It is returned by
#' [toxval_predict()] and can be passed to [ecx()] and [nsec()] in place of
#' the fitted model.
#'
#' Use `new_toxval_pred()` to build a prediction from realisations computed
#' outside toxval, or when writing a `toxval_predict()` method for a new model
#' class. See `vignette("toxval-predict-method")` for a worked method and tests.
#'
#' @section Identifying curves:
#' Row *i* of `keys` identifies element *i* of `curves`, and of `threshold`,
#' `control` and `asymptote` when they are supplied. The columns of `keys` are
#' drawn from `group` and `response`, and become the descriptor columns of the
#' result:
#'
#' \describe{
#'   \item{Ungrouped}{One row and no columns, such as
#'     `data.frame(row.names = 1L)`.}
#'   \item{Grouped}{A `group` column, a factor with one row per level.}
#'   \item{Multivariate}{A `response` column, a factor with one row per
#'     response.}
#'   \item{Grouped multivariate}{Both columns, with one row per combination of
#'     group and response.}
#' }
#'
#' Rows of `keys` are unique and contain no missing values.
#'
#' @section Realisation alignment:
#' Realisation *i* is the same posterior draw or bootstrap replicate in every
#' slot: row *i* of every matrix in `curves`, and element *i* of every element
#' of `threshold`, `control` and `asymptote`. `new_toxval_pred()` checks that
#' the dimensions agree with `meta$n_realisation` and the corresponding grid,
#' but cannot check that the realisations themselves are aligned.
#'
#' @section Metadata:
#' `new_toxval_pred()` fills the following fields unless `meta` supplies them.
#' Supplied values must agree with the grid and curves. A partial `meta` accepts
#' the fields listed here; a complete `meta` may also contain fields defined
#' by another package.
#'
#' \describe{
#'   \item{`source_class`}{String, the class of the fitted object the
#'     realisations came from, or `"drc_set"` for a list of `drc` fits.
#'     Defaults to `"external"` for realisations computed outside toxval.}
#'   \item{`x_var`}{String, the name of the predictor variable. Defaults to
#'     `"x"`; supply the recorded predictor name for output and plots.}
#'   \item{`group_var`}{String naming the grouping variable. Required when
#'     `keys` has a `group` column, and `NULL` otherwise.}
#'   \item{`multi_var`}{Character vector of the response names of a
#'     multivariate fit, including every level of `keys$response`. Inferred
#'     from `keys$response` when present, and `NULL` otherwise.}
#'   \item{`resolution`}{Whole number, the number of values in `x_vec`, or
#'     one whole number per curve for a list of grids.}
#'   \item{`x_range`}{Numeric of length 2, the range of `x_vec`, or one
#'     such range per curve.}
#'   \item{`x_axis`}{Inferred as `"fitted"` for a grid with a
#'     `fitted_axis` attribute. For an ordinary grid it is omitted, which has
#'     the same meaning as `"recorded"`.}
#'   \item{`x_control`}{The control concentration, or one number per curve.
#'     Each number must equal the first value of its curve's grid.}
#'   \item{`family`}{String naming the response distribution, such as the
#'     `brms` or `glm` family or the `type` of a `drc` fit. Defaults to `NULL`.
#'     For a proportion response, supply `"bernoulli"`, `"beta"`,
#'     `"binomial"`, `"beta_binomial"`, `"zero_inflated_beta"`,
#'     `"zero_one_inflated_beta"` or `"zero_inflated_binomial"`.
#'     When `source_class` is `"glm"`, only `"binomial"` and `"quasibinomial"`
#'     specify a proportion. For `"drc"` and `"drc_set"`, only `"binomial"` does.
#'     `NULL` or any other value treats the response as unbounded, which
#'     changes increasing absolute ECx, [effect_at()] and the `ecnsec` column
#'     of [nsec()].
#'     A multivariate fit whose responses differ in family gives a character
#'     vector with one entry named for each response.}
#'   \item{`realisation`}{Either `"draws"` (the default) or `"bootstrap"`.
#'     Supply `"bootstrap"` for bootstrap replicates.}
#'   \item{`n_realisation`}{Whole number, the number of realisations.}
#'   \item{`seed`}{Whole number, the seed used to generate bootstrap
#'     realisations or to choose the realisations of a model average, or
#'     `NULL`.}
#' }
#'
#' The following elements are optional, and are checked when they are present.
#' A model average records them.
#'
#' \describe{
#'   \item{`sig_val`}{Optional NSEC reference probability, as one value or one
#'     per curve in `keys` order, each strictly between 0 and 1. [nsec()] uses
#'     0.01 when it is absent and refuses an inherited value of 0.5 or more.}
#'   \item{`x_original_range`}{The unextended range of the grid when
#'     `extrapolate` appended nodes. `type = "range"` takes its response span
#'     over this range.}
#'   \item{`x_original_resolution`}{The number of nodes in the unextended
#'     grid. Present with `x_original_range` for a numeric `extrapolate` that
#'     widens the range.}
#'   \item{`model_weights`}{Named numeric, the weight of each model in a model
#'     average, each between 0 and 1 and summing to 1. A model whose weight
#'     gives it no realisation is still listed.}
#'   \item{`draw_model`}{Character, one value per realisation, naming the model
#'     the realisation came from. A grouped fit with separate model sets may
#'     give one such vector per curve. Each value is a name in `model_weights`
#'     when that is present.}
#'   \item{`model_control`}{An unnamed list, one element per row of `keys`, of
#'     named lists of numeric vectors. Each vector holds the control response
#'     of one model in every draw of its own fit, including draws left out of
#'     the average, so its length can differ from `n_realisation`. It requires
#'     `draw_model` for that curve, and every model named there has a vector. Under
#'     `anchor = "component"`, [nsec()] takes each model's reference from it.}
#'   \item{`group_counts`}{Optional named non-negative whole-number observation counts for
#'     grouped predictions passed directly to [ecx()] or [nsec()] with
#'     `pool` other than `"none"`. Names match the levels of `keys$group`.}
#'   \item{`trials_var`}{The names of trials columns used to predict a
#'     binomial `brms` response; recorded for method metadata.}
#'   \item{`observed_levels`}{Logical flag marking curves of observed levels
#'     of a spanning group-level term. These levels default to mixture pooling.}
#'   \item{`population_group`}{Character vector naming the population group
#'     of each observed-level curve, in `keys` order. A population group is
#'     first mixed over its own observed levels.}
#'   \item{`observed_owner`}{For a model set, the one-based observed-level
#'     index selected at each averaged draw. This preserves each equation's
#'     level assignment when its draws are selected for model averaging.}
#'   \item{`population_owner`}{Named list with one integer vector per
#'     population group. Each vector selects that group's observed level at
#'     each aligned draw. Shared level keys are paired across groups.}
#'   \item{`draw_lengths`}{For a separately fitted bayesnec group, the full
#'     posterior length of each fitted level, in level order. Each is at least
#'     `n_realisation`.}
#'   \item{`mixture_seed`}{Whole-number seed used to assign and sample draws
#'     when separately fitted levels have different posterior lengths.}
#'   \item{`full_parts`}{Compact metadata and posterior rows beyond
#'     `n_realisation` for each separately fitted level. The grouped curves
#'     already hold the aligned rows. Estimators reconstruct the full level
#'     posteriors before pooling.}
#'   \item{`component`}{A hurdle component selected by `which`, or a
#'     distributional block selected by `dpar`.}
#'   \item{`smooth_levels`}{One logical value per grouped or joint curve.
#'     It is true for a single equation without a threshold in any block.}
#'   \item{`nec_set`}{For a hurdle component model set, the `draw_model` and
#'     `model_control` values used by [nec()] to calculate the reference
#'     for each equation.}
#'   \item{`nec_observed_set`}{Logical flag for a hurdle component whose
#'     prediction or shared grid depends on a model set with observed levels.}
#'   \item{`relative_unavailable`}{Logical flag for a combined hurdle curve
#'     without a finite fitted asymptote.}
#'   \item{`mean_curve_lower`}{Logical flag that a pooled mean curve begins
#'     above a member's control. At that common start, a response already
#'     beyond its reference is lower-censored rather than upper-censored.}
#'   \item{`mean_curve_lower_groups`}{Names of the members whose control sets
#'     that pooled curve's lower bound.}
#' }
#'
#' @aliases toxval_pred
#'
#' @param curves An unnamed list of numeric matrices, one element per row of
#'   `keys`. Each matrix has one row per realisation and one column per value
#'   of `x_vec`. Its first column gives the response at the control
#'   concentration, the first value of that curve's grid.
#' @param keys A data frame identifying the curves, one row per element of
#'   `curves`. Defaults to one ungrouped curve. See Identifying curves.
#' @param x_vec A numeric vector, or an unnamed list with one vector per row
#'   of `keys`. Each grid has at least two finite, strictly increasing
#'   predictor values. The first value must be the control concentration;
#'   the response there is taken from the first column of each curve matrix.
#'   For an inline-transformed `bayesnec` predictor, its
#'   `fitted_axis` attribute is a list of increasing fitted-scale coordinates
#'   (`values`) and an `inverse` mapping them to recorded concentration. The
#'   optional flag `reversed` indicates a decreasing transformation. The
#'   inverse is a function for a closed form or a numeric lookup table for
#'   another monotone transformation. Crossings are interpolated on that axis.
#' @param meta A named list of metadata to override the inferred fields.
#'   For grouped curves supply `group_var`; also supply `source_class`,
#'   `x_var`, `family`, or `realisation` when their defaults do not describe
#'   the realisations. Partial lists accept the fields in Metadata; complete
#'   lists may include fields defined by another package. See Metadata.
#' @param threshold An unnamed list of numeric vectors of per-realisation
#'   values of the `nec` parameter of a threshold `brmsfit` or `bayesnecfit`,
#'   or the `e` parameter of a `drc` NEC fit. In a model set, `NA` marks a
#'   realisation from an equation without a threshold; `NaN` marks a `drc` NEC
#'   parameter whose position could not be identified, which [nec()] refuses.
#'   Each element aligns with one
#'   curve in `keys` order, and each value aligns with the same numbered draw
#'   or bootstrap replicate in that curve. For a two-part fit the threshold
#'   is the smaller one on the fitted scale, or `NA` if only one is present.
#'   For a decreasing transformation or a numerical inverse limited to the
#'   grid, `-Inf` and `Inf` mark thresholds
#'   below and above the recorded grid respectively.
#'   `NULL` means the prediction supplies no threshold vector. [nec()]
#'   checks each realisation against its curve.
#' @param control An unnamed list of numeric vectors, one per row of `keys`,
#'   giving the control response for each realisation. When supplied, [ecx()]
#'   and [nsec()] use it in place of the first column of `curves`. Each vector
#'   must have `meta$n_realisation` values. Use `NULL` to read the first column.
#' @param asymptote An unnamed list, one element per row of `keys`, of lists
#'   of two numeric vectors of per-realisation asymptotes named `decreasing`
#'   (the lower asymptote) and `increasing` (the upper one), or `NULL` where
#'   the model supplies none. Used by `type = "relative"`.
#'
#' @return An object of class `toxval_pred`, a list with elements `curves`,
#'   `keys`, `x_vec`, `threshold`, `control`, `asymptote` and `meta`.
#'
#' @examples
#' x <- c(0, 1, 2, 3)
#' curves <- list(rbind(10 - x, 11 - 2 * x))
#' pred <- new_toxval_pred(curves, x_vec = x, meta = list(family = "gaussian"))
#' ecx(pred, proportion = 0.1)
#' nsec(pred)
#'
#' @export
new_toxval_pred <- function(
  curves,
  keys = data.frame(row.names = 1L),
  x_vec,
  meta = list(),
  threshold = NULL,
  control = NULL,
  asymptote = NULL
) {
  chk::chk_list(meta)
  if (is.list(x_vec) && !length(x_vec)) {
    chk::abort_chk("`x_vec` must contain at least one grid.")
  }
  complete_meta <- all(meta_required() %in% names(meta))
  if (!complete_meta) {
    chk_partial_meta_names(meta)
    chk_curve_inputs(curves)
    if (is.list(x_vec) && !is.null(names(x_vec))) {
      chk::abort_chk("A list of grids in `x_vec` must be unnamed.")
    }
    grids <- if (is.list(x_vec)) x_vec else list(x_vec)
    invisible(lapply(grids, chk_x_vec))
    first <- grids[[1]]
    grid_meta <- pred_grid_meta(curves, x_vec)
    defaults <- list(
      source_class = "external",
      x_var = "x",
      group_var = NULL,
      multi_var = if ("response" %in% names(keys)) {
        unique(as.character(keys$response))
      } else {
        NULL
      },
      resolution = grid_meta$resolution,
      x_range = grid_meta$x_range
    )
    if (!is.null(attr(first, "fitted_axis"))) {
      defaults$x_axis <- "fitted"
    }
    defaults <- c(
      defaults,
      list(
        x_control = grid_meta$x_control,
        family = NULL,
        realisation = "draws",
        n_realisation = grid_meta$n_realisation,
        seed = NULL
      )
    )
    defaults[names(meta)] <- meta
    meta <- defaults
  } else if (!"x_axis" %in% names(meta)) {
    first <- if (is.list(x_vec)) x_vec[[1]] else x_vec
    if (!is.null(attr(first, "fitted_axis"))) {
      meta$x_axis <- "fitted"
    }
  }
  x <- structure(
    list(
      curves = curves,
      keys = keys,
      x_vec = x_vec,
      threshold = threshold,
      control = control,
      asymptote = asymptote,
      meta = meta
    ),
    class = "toxval_pred"
  )
  validate_toxval_pred(x)
  x
}

#' @noRd
chk_curve_inputs <- function(curves) {
  if (is.matrix(curves)) {
    chk::abort_chk(
      "`curves` must be a list of matrices; wrap one matrix in `list()`."
    )
  }
  if (is.data.frame(curves)) {
    chk::abort_chk("`curves` must be a list of matrices, not a data frame.")
  }
  chk::chk_list(curves, x_name = "`curves`")
  if (!length(curves)) {
    chk::abort_chk("`curves` must contain at least one matrix.")
  }
  for (i in seq_along(curves)) {
    nm <- element_name("curves", i)
    chk::chk_matrix(curves[[i]], x_name = nm)
    chk::chk_numeric(curves[[i]], x_name = nm)
  }
  invisible(curves)
}

#' @noRd
pred_grid_meta <- function(curves, x_vec) {
  per_curve <- is.list(x_vec)
  grids <- if (per_curve) x_vec else list(x_vec)
  first <- grids[[1]]
  list(
    resolution = if (per_curve) lengths(grids) else length(first),
    x_range = if (per_curve) lapply(grids, range) else range(first),
    x_control = if (per_curve) {
      vapply(grids, `[[`, numeric(1), 1L)
    } else {
      first[1]
    },
    n_realisation = nrow(curves[[1]])
  )
}

#' Check that a toxval_pred is well formed
#'
#' Called by `new_toxval_pred()`.
#'
#' @param x An object of class `toxval_pred`.
#'
#' @return `x`, invisibly if valid; an error otherwise.
#'
#' @noRd
validate_toxval_pred <- function(x) {
  chk::chk_s3_class(x, "toxval_pred")

  chk_meta(x$meta)
  chk_keys(x$keys, x$meta)
  if (!is.null(x$meta$sig_val)) {
    if (!length(x$meta$sig_val) %in% c(1L, nrow(x$keys))) {
      chk::abort_chk("`meta$sig_val` must give one value per curve.")
    }
    invisible(lapply(x$meta$sig_val, function(value) {
      chk::chk_number(value, x_name = "`meta$sig_val`")
      chk::chk_gt(value, 0, x_name = "`meta$sig_val`")
      chk::chk_lt(value, 1, x_name = "`meta$sig_val`")
    }))
  }
  if (!is.null(x$meta$group_counts)) {
    chk_group_counts(x$meta$group_counts, x$keys)
  }
  chk_observed_meta(x$meta, x$keys)
  chk_bnec_group_meta(x$meta, x$keys)
  grids <- if (is.list(x$x_vec)) x$x_vec else rep(list(x$x_vec), nrow(x$keys))
  if (length(grids) != nrow(x$keys)) {
    chk::abort_chk("`x_vec` must give one grid per row of `keys`.")
  }
  if (!is.list(x$x_vec)) {
    for (field in c("x_control", "resolution", "x_original_resolution")) {
      if (!is.null(x$meta[[field]]) && length(x$meta[[field]]) != 1L) {
        chk::abort_chk(
          "`meta$",
          field,
          "` must give one value for a single grid."
        )
      }
    }
    for (field in c("x_range", "x_original_range")) {
      if (!is.null(x$meta[[field]]) && is.list(x$meta[[field]])) {
        chk::abort_chk(
          "`meta$",
          field,
          "` must be one range for a single grid."
        )
      }
    }
  }
  if (is.list(x$x_vec)) {
    for (field in c("x_control", "resolution", "x_range")) {
      if (length(x$meta[[field]]) != length(grids)) {
        chk::abort_chk("`meta$", field, "` must give one value per curve.")
      }
    }
    for (field in c("x_original_range", "x_original_resolution")) {
      if (
        !is.null(x$meta[[field]]) && length(x$meta[[field]]) != length(grids)
      ) {
        chk::abort_chk("`meta$", field, "` must give one value per curve.")
      }
    }
  }
  for (i in seq_along(grids)) {
    chk_x_vec(grids[[i]])
    chk_settings(grids[[i]], curve_meta(x$meta, i))
  }
  chk_curves(x$curves, x$keys, x$x_vec, x$meta)
  if (!is.null(x$threshold)) {
    chk_aligned_list(x$threshold, "threshold", x$keys, x$meta)
  }
  if (!is.null(x$control)) {
    chk_aligned_list(x$control, "control", x$keys, x$meta)
  }
  if (!is.null(x$asymptote)) {
    chk_asymptote(x$asymptote, x$keys, x$meta)
  }
  if (!is.null(x$meta$model_control)) {
    chk_model_control(x$meta$model_control, x$keys, x$meta)
  }
  if (!is.null(x$meta$nec_set)) {
    set <- x$meta$nec_set
    chk::chk_list(set, x_name = "`meta$nec_set`")
    chk_draw_model(set$draw_model, x$meta)
    chk_model_control(set$model_control, x$keys, set)
  }

  invisible(x)
}

#' Check metadata used by grouped bayesnec estimators
#' @param meta Prediction metadata.
#' @param keys Prediction curve keys.
#' @return `meta`, invisibly, if its optional fields agree.
#' @noRd
chk_bnec_group_meta <- function(meta, keys) {
  if (!is.null(meta$smooth_levels)) {
    value <- meta$smooth_levels
    if (!is.logical(value) || anyNA(value) || length(value) != nrow(keys)) {
      chk::abort_chk(
        "`meta$smooth_levels` must give one logical value per curve."
      )
    }
  }
  if (!is.null(meta$draw_lengths)) {
    value <- meta$draw_lengths
    groups <- if (is.null(meta$population_group)) {
      nrow(keys)
    } else {
      length(unique(meta$population_group))
    }
    if (
      !is.numeric(value) ||
        length(value) != groups ||
        anyNA(value) ||
        any(value != as.integer(value)) ||
        any(value < meta$n_realisation)
    ) {
      chk::abort_chk(
        "`meta$draw_lengths` must give one full posterior length per fitted level."
      )
    }
  }
  if (!is.null(meta$mixture_seed)) {
    chk::chk_whole_number(meta$mixture_seed, x_name = "`meta$mixture_seed`")
  }
  if (!is.null(meta$full_parts)) {
    if (
      is.null(meta$draw_lengths) ||
        !is.list(meta$full_parts) ||
        length(meta$full_parts) != length(meta$draw_lengths)
    ) {
      chk::abort_chk(
        "`meta$full_parts` must give one compact part per full posterior length."
      )
    }
    for (i in seq_along(meta$full_parts)) {
      part <- meta$full_parts[[i]]
      if (
        !is.list(part) ||
          !is.numeric(part$indices) ||
          !is.list(part$curves) ||
          length(part$curves) != length(part$indices) ||
          any(
            vapply(part$curves, nrow, integer(1)) !=
              meta$draw_lengths[i] - meta$n_realisation
          )
      ) {
        chk::abort_chk(
          "`meta$full_parts` must store only the unaligned posterior rows."
        )
      }
    }
  }
  if (!is.null(meta$component)) {
    chk::chk_string(meta$component, x_name = "`meta$component`")
    chk::chk_subset(
      meta$component,
      c("combined", "growth", "survival", "mu", "hu", "zi"),
      x_name = "`meta$component`"
    )
  }
  for (field in c(
    "nec_observed_set",
    "relative_unavailable",
    "mean_curve_lower"
  )) {
    if (!is.null(meta[[field]])) {
      chk::chk_flag(meta[[field]], x_name = paste0("`meta$", field, "`"))
    }
  }
  if (!is.null(meta$mean_curve_lower_groups)) {
    value <- meta$mean_curve_lower_groups
    if (
      !is.character(value) ||
        anyNA(value) ||
        any(!nzchar(value)) ||
        anyDuplicated(value)
    ) {
      chk::abort_chk(
        "`meta$mean_curve_lower_groups` must name distinct fitted levels."
      )
    }
  }
  invisible(meta)
}

#' Check optional observed-level metadata against the prediction keys
#' @param meta Prediction metadata.
#' @param keys The curve keys.
#' @return `meta`, invisibly, if its observed-level fields align.
#' @noRd
chk_observed_meta <- function(meta, keys) {
  if (!is.null(meta$observed_levels)) {
    chk::chk_flag(meta$observed_levels, x_name = "`meta$observed_levels`")
  }
  if (!is.null(meta$population_group)) {
    if (
      !is.character(meta$population_group) ||
        length(meta$population_group) != nrow(keys) ||
        anyNA(meta$population_group) ||
        any(!nzchar(meta$population_group))
    ) {
      chk::abort_chk(
        "`meta$population_group` must name one population group per curve."
      )
    }
  }
  if (!is.null(meta$observed_owner)) {
    owner <- meta$observed_owner
    if (
      !is.numeric(owner) ||
        length(owner) != meta$n_realisation ||
        anyNA(owner) ||
        any(owner != as.integer(owner)) ||
        any(owner < 1L | owner > nrow(keys))
    ) {
      chk::abort_chk(
        "`meta$observed_owner` must index an observed level at each draw."
      )
    }
  }
  if (!is.null(meta$population_owner)) {
    groups <- unique(meta$population_group)
    owners <- meta$population_owner
    if (
      is.null(groups) || !is.list(owners) || !identical(names(owners), groups)
    ) {
      chk::abort_chk(
        "`meta$population_owner` must have one element per population group."
      )
    }
    for (group in groups) {
      owner <- owners[[group]]
      n_level <- sum(meta$population_group == group)
      if (
        !is.numeric(owner) ||
          length(owner) != meta$n_realisation ||
          anyNA(owner) ||
          any(owner != as.integer(owner)) ||
          any(owner < 1L | owner > n_level)
      ) {
        chk::abort_chk(
          "`meta$population_owner` must index each group's levels at every draw."
        )
      }
    }
  }
  invisible(meta)
}

#' The grid and metadata for one prediction curve
#' @noRd
curve_grid <- function(pred, i) {
  if (is.list(pred$x_vec)) pred$x_vec[[i]] else pred$x_vec
}

#' Read the per-curve entries of prediction metadata
#' @param meta Prediction metadata.
#' @param i Curve index.
#' @return A metadata list with scalar grid settings for curve `i`.
#' @noRd
curve_meta <- function(meta, i) {
  out <- meta
  for (field in c(
    "x_control",
    "resolution",
    "x_original_resolution",
    "sig_val"
  )) {
    if (length(meta[[field]]) > 1L) out[[field]] <- meta[[field]][i]
  }
  for (field in c("x_range", "x_original_range")) {
    if (is.list(meta[[field]])) out[[field]] <- meta[[field]][[i]]
  }
  out
}

#' @noRd
meta_required <- function() {
  c(
    "source_class",
    "x_var",
    "group_var",
    "multi_var",
    "resolution",
    "x_range",
    "x_control",
    "family",
    "realisation",
    "n_realisation",
    "seed"
  )
}

#' @noRd
meta_known <- function() {
  c(
    meta_required(),
    "x_axis",
    "sig_val",
    "x_original_range",
    "x_original_resolution",
    "model_weights",
    "draw_model",
    "model_control",
    "group_counts",
    "trials_var",
    "observed_levels",
    "population_group",
    "observed_owner",
    "population_owner",
    "draw_lengths",
    "mixture_seed",
    "full_parts",
    "component",
    "smooth_levels",
    "nec_set",
    "nec_observed_set",
    "relative_unavailable",
    "mean_curve_lower",
    "mean_curve_lower_groups"
  )
}

#' @noRd
chk_partial_meta_names <- function(meta) {
  if (!length(meta)) {
    return(invisible(meta))
  }
  nms <- names(meta)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
    chk::abort_chk(
      "Every field in a partial `meta` must have a non-empty name."
    )
  }
  repeated <- unique(nms[duplicated(nms)])
  if (length(repeated)) {
    chk::abort_chk(
      "Names of a partial `meta` must be unique; `",
      repeated[1],
      "` is duplicated."
    )
  }
  known <- meta_known()
  unknown <- setdiff(nms, known)
  if (length(unknown)) {
    field <- unknown[1]
    distances <- as.integer(utils::adist(field, known))
    nearest <- known[which.min(distances)]
    suggestion <- if (min(distances) <= max(2L, nchar(field) %/% 3L)) {
      paste0(" Did you mean `", nearest, "`?")
    } else {
      ""
    }
    chk::abort_chk("Unknown field `", field, "` in partial `meta`.", suggestion)
  }
  invisible(meta)
}

#' @noRd
chk_meta <- function(meta) {
  chk::chk_list(meta)
  chk::chk_named(meta)
  chk::chk_superset(names(meta), meta_required(), x_name = "names of `meta`")

  chk::chk_string(meta$source_class, x_name = "`meta$source_class`")
  chk::chk_string(meta$x_var, x_name = "`meta$x_var`")
  chk::chk_null_or(
    meta$group_var,
    vld = chk::vld_string,
    x_name = "`meta$group_var`"
  )
  if (!is.null(meta$multi_var)) {
    chk_names_vector(meta$multi_var, "`meta$multi_var`")
    chk::chk_unique(meta$multi_var, x_name = "`meta$multi_var`")
  }

  if (
    !is.numeric(meta$resolution) ||
      anyNA(meta$resolution) ||
      any(meta$resolution <= 1) ||
      any(meta$resolution != as.integer(meta$resolution))
  ) {
    chk::abort_chk("`meta$resolution` must contain whole numbers above 1.")
  }

  ranges <- if (is.list(meta$x_range)) meta$x_range else list(meta$x_range)
  for (range in ranges) {
    chk::chk_numeric(range, x_name = "`meta$x_range`")
    chk::chk_length(range, 2L, x_name = "`meta$x_range`")
    chk::chk_not_any_na(range, x_name = "`meta$x_range`")
    chk::chk_sorted(range, x_name = "`meta$x_range`")
  }
  if (!is.null(meta$x_original_range)) {
    originals <- if (is.list(meta$x_original_range)) {
      meta$x_original_range
    } else {
      list(meta$x_original_range)
    }
    for (range in originals) {
      if (
        !is.numeric(range) ||
          length(range) != 2L ||
          any(!is.finite(range)) ||
          range[1] >= range[2]
      ) {
        chk::abort_chk(
          "`meta$x_original_range` must contain finite increasing ranges."
        )
      }
    }
    if (
      !is.numeric(meta$x_original_resolution) ||
        anyNA(meta$x_original_resolution) ||
        any(meta$x_original_resolution <= 1) ||
        any(
          meta$x_original_resolution != as.integer(meta$x_original_resolution)
        )
    ) {
      chk::abort_chk(
        "`meta$x_original_resolution` must contain numbers above 1."
      )
    }
  } else if (!is.null(meta$x_original_resolution)) {
    chk::abort_chk(
      "`meta$x_original_resolution` requires `meta$x_original_range`."
    )
  }

  if (!is.null(meta$x_axis)) {
    chk::chk_string(meta$x_axis, x_name = "`meta$x_axis`")
    chk::chk_subset(
      meta$x_axis,
      c("recorded", "fitted"),
      x_name = "`meta$x_axis`"
    )
  }
  if (
    !is.numeric(meta$x_control) ||
      !length(meta$x_control) ||
      any(!is.finite(meta$x_control))
  ) {
    chk::abort_chk(
      if (length(meta$x_control) == 1L) {
        "`meta$x_control` must be finite."
      } else {
        "`meta$x_control` must contain finite numbers."
      }
    )
  }

  if (!is.null(meta$family)) {
    chk_names_vector(meta$family, "`meta$family`")
    if (length(meta$family) > 1) {
      chk::chk_named(meta$family, x_name = "`meta$family`")
    }
  }

  chk::chk_string(meta$realisation, x_name = "`meta$realisation`")
  chk::chk_subset(
    meta$realisation,
    c("draws", "bootstrap"),
    x_name = "`meta$realisation`"
  )

  chk::chk_whole_number(meta$n_realisation, x_name = "`meta$n_realisation`")
  chk::chk_gt(meta$n_realisation, 0, x_name = "`meta$n_realisation`")

  chk::chk_null_or(
    meta$seed,
    vld = chk::vld_whole_number,
    x_name = "`meta$seed`"
  )

  if (!is.null(meta$model_weights)) {
    chk_model_weights(meta$model_weights)
  }
  if (!is.null(meta$draw_model)) {
    chk_draw_model(meta$draw_model, meta)
  }
  invisible(meta)
}

#' Check observation counts against the grouped prediction keys
#' @param counts Named counts of fitted observations.
#' @param keys The prediction keys.
#' @return `counts`, invisibly if valid.
#' @noRd
chk_group_counts <- function(counts, keys) {
  if (!"group" %in% names(keys)) {
    chk::abort_chk("`meta$group_counts` requires grouped `keys`.")
  }
  chk::chk_numeric(counts, x_name = "`meta$group_counts`")
  chk::chk_not_any_na(counts, x_name = "`meta$group_counts`")
  chk::chk_named(counts, x_name = "`meta$group_counts`")
  chk::chk_unique(names(counts), x_name = "names of `meta$group_counts`")
  groups <- unique(as.character(keys$group))
  if (
    length(counts) != length(groups) ||
      !setequal(names(counts), groups) ||
      any(!is.finite(counts)) ||
      any(counts < 0) ||
      any(counts != floor(counts))
  ) {
    chk::abort_chk(
      "`meta$group_counts` must give one non-negative whole-number count for each group in `keys`."
    )
  }
  invisible(counts)
}

#' @noRd
chk_model_weights <- function(model_weights) {
  x_name <- "`meta$model_weights`"
  chk::chk_numeric(model_weights, x_name = x_name)
  chk::chk_not_any_na(model_weights, x_name = x_name)
  nms <- names(model_weights)
  if (is.null(nms) || anyNA(nms) || !all(nzchar(nms))) {
    chk::abort_chk(
      "`meta$model_weights` must be named, with a name for every model."
    )
  }
  chk::chk_unique(nms, x_name = "names of `meta$model_weights`")
  chk::chk_range(model_weights, c(0, 1), x_name = x_name)
  if (!isTRUE(all.equal(sum(model_weights), 1))) {
    chk::abort_chk(
      "`meta$model_weights` must sum to 1, not ",
      format(sum(model_weights)),
      "."
    )
  }
  invisible(model_weights)
}

#' @noRd
chk_draw_model <- function(draw_model, meta) {
  if (is.list(draw_model)) {
    if (length(draw_model) != length(meta$x_control)) {
      chk::abort_chk("`meta$draw_model` must give one vector per curve.")
    }
    for (value in draw_model) {
      chk_draw_model(value, meta)
    }
    return(invisible(draw_model))
  }
  x_name <- "`meta$draw_model`"
  chk::chk_character(draw_model, x_name = x_name)
  chk::chk_not_any_na(draw_model, x_name = x_name)
  chk::chk_length(draw_model, as.integer(meta$n_realisation), x_name = x_name)
  if (!is.null(meta$model_weights)) {
    unknown <- setdiff(draw_model, names(meta$model_weights))
    if (length(unknown) > 0) {
      chk::abort_chk(
        "`meta$draw_model` must name only models in `meta$model_weights`, ",
        "not ",
        chk::cc(unknown, conj = " or "),
        "."
      )
    }
  }
  invisible(draw_model)
}

#' @noRd
chk_model_control <- function(model_control, keys, meta) {
  if (is.null(meta$draw_model)) {
    chk::abort_chk("`meta$model_control` requires `meta$draw_model`.")
  }
  chk_aligned_shape(model_control, "meta$model_control", keys)

  for (i in seq_along(model_control)) {
    nm <- element_name("meta$model_control", i)
    chk::chk_list(model_control[[i]], x_name = nm)
    chk::chk_named(model_control[[i]], x_name = nm)
    drawn <- if (is.list(meta$draw_model)) {
      meta$draw_model[[i]]
    } else {
      meta$draw_model
    }
    unknown <- setdiff(drawn, names(model_control[[i]]))
    if (length(unknown) > 0) {
      chk::abort_chk(
        nm,
        " must have an element for every model in `meta$draw_model`, ",
        "including ",
        chk::cc(unknown, conj = " and "),
        "."
      )
    }
    for (m in names(model_control[[i]])) {
      element <- paste0("`meta$model_control[[", i, "]]$", m, "`")
      chk::chk_numeric(model_control[[i]][[m]], x_name = element)
      chk::chk_vector(model_control[[i]][[m]], x_name = element)
    }
  }
  invisible(model_control)
}

#' @noRd
chk_keys <- function(keys, meta) {
  chk::chk_data(keys, x_name = "`keys`")
  chk::chk_subset(
    names(keys),
    c("group", "response"),
    x_name = "names of `keys`"
  )
  chk::chk_unique(names(keys), x_name = "names of `keys`")

  if (nrow(keys) == 0) {
    chk::abort_chk("`keys` must have at least 1 row.")
  }
  if (ncol(keys) == 0 && nrow(keys) != 1) {
    chk::abort_chk(
      "`keys` must have 1 row when it has no columns, not ",
      nrow(keys),
      "."
    )
  }
  if (anyNA(keys)) {
    chk::abort_chk("`keys` must not have any missing values.")
  }
  if (anyDuplicated(keys) > 0) {
    chk::abort_chk("Rows of `keys` must be unique.")
  }

  if ("group" %in% names(keys)) {
    chk::chk_factor(keys$group, x_name = "`keys$group`")
  }
  if ("response" %in% names(keys)) {
    chk::chk_factor(keys$response, x_name = "`keys$response`")
  }

  # `arrange()` and plotting order a factor by its levels, so the levels must
  # follow the rows of `keys` for the result to keep the curve order
  for (col in names(keys)) {
    if (!identical(levels(keys[[col]]), unique(as.character(keys[[col]])))) {
      chk::abort_chk(
        "Levels of `keys$",
        col,
        "` must be its values in order of first appearance, ",
        "with no unused levels."
      )
    }
  }

  if ("group" %in% names(keys) && is.null(meta$group_var)) {
    chk::abort_chk(
      "`meta$group_var` must be supplied when `keys` has a 'group' column."
    )
  }
  if (!"group" %in% names(keys) && !is.null(meta$group_var)) {
    chk::abort_chk(
      "`meta$group_var` must be NULL when `keys` has no 'group' column."
    )
  }
  if ("response" %in% names(keys) && is.null(meta$multi_var)) {
    chk::abort_chk(
      "`meta$multi_var` must be supplied when `keys` has a 'response' column."
    )
  }
  if (!"response" %in% names(keys) && !is.null(meta$multi_var)) {
    chk::abort_chk(
      "`meta$multi_var` must be NULL when `keys` has no 'response' column."
    )
  }
  if ("response" %in% names(keys)) {
    chk::chk_subset(
      levels(keys$response),
      meta$multi_var,
      x_name = "levels of `keys$response`"
    )
  }
  chk_family_keys(meta$family, keys)
  invisible(keys)
}

#' Check that `meta$family` gives a family for every curve
#'
#' A family is one string for every curve, or, for a multivariate fit whose
#' responses differ in family, a vector named by response.
#'
#' @noRd
chk_family_keys <- function(family, keys) {
  if (length(family) <= 1 && is.null(names(family))) {
    return(invisible(family))
  }
  if (!"response" %in% names(keys)) {
    chk::abort_chk(
      "`meta$family` must be a single unnamed string when `keys` has no ",
      "'response' column."
    )
  }
  chk::chk_unique(names(family), x_name = "names of `meta$family`")
  chk::chk_subset(
    levels(keys$response),
    names(family),
    x_name = "levels of `keys$response`"
  )
  invisible(family)
}

#' @noRd
chk_names_vector <- function(x, x_name) {
  chk::chk_character(x, x_name = x_name)
  chk::chk_not_any_na(x, x_name = x_name)
  if (length(x) == 0) {
    chk::abort_chk(x_name, " must not be empty.")
  }
  invisible(x)
}

#' @noRd
chk_x_vec <- function(x_vec) {
  if (!is.null(dim(x_vec))) {
    chk::abort_chk("Each grid in `x_vec` must be a numeric vector.")
  }
  chk::chk_numeric(x_vec, x_name = "`x_vec`")
  chk::chk_not_any_na(x_vec, x_name = "`x_vec`")
  if (!all(is.finite(x_vec))) {
    chk::abort_chk("`x_vec` must be finite.")
  }
  if (length(x_vec) < 2) {
    chk::abort_chk("`x_vec` must have at least 2 values.")
  }
  # crossings are found by scanning adjacent grid points and interpolating
  # between them, so an unordered or duplicated grid gives a wrong answer
  # rather than an error
  chk::chk_sorted(x_vec, x_name = "`x_vec`")
  chk::chk_unique(x_vec, x_name = "`x_vec`")
  axis <- attr(x_vec, "fitted_axis")
  if (!is.null(axis)) {
    if (
      !is.list(axis) ||
        !(identical(sort(names(axis)), c("inverse", "values")) ||
          identical(sort(names(axis)), c("inverse", "reversed", "values")))
    ) {
      chk::abort_chk(
        "The `fitted_axis` attribute of `x_vec` must have `values` and `inverse`."
      )
    }
    if ("reversed" %in% names(axis)) {
      chk::chk_flag(axis$reversed, x_name = "`fitted_axis$reversed`")
    }
    values <- axis$values
    if (
      !is.numeric(values) ||
        length(values) != length(x_vec) ||
        any(!is.finite(values)) ||
        any(diff(values) <= 0)
    ) {
      chk::abort_chk(
        "`fitted_axis$values` must be finite, increasing and aligned with `x_vec`."
      )
    }
    inverse <- axis$inverse
    if (!is.function(inverse)) {
      if (
        !is.list(inverse) ||
          !identical(sort(names(inverse)), c("recorded", "values")) ||
          !is.numeric(inverse$values) ||
          !is.numeric(inverse$recorded) ||
          length(inverse$values) != length(inverse$recorded) ||
          length(inverse$values) < 2L ||
          any(!is.finite(inverse$values)) ||
          any(!is.finite(inverse$recorded)) ||
          any(diff(inverse$values) <= 0) ||
          any(diff(inverse$recorded) <= 0)
      ) {
        chk::abort_chk(
          "`fitted_axis$inverse` must be a function or an increasing numeric lookup table."
        )
      }
    }
    mapped <- bnec_axis_inverse(axis, values)
    tolerance <- 1e-8 * pmax(abs(x_vec), 1e-4 * max(abs(x_vec)))
    if (
      length(mapped) != length(x_vec) ||
        any(!is.finite(mapped)) ||
        any(abs(mapped - as.numeric(x_vec)) > tolerance)
    ) {
      chk::abort_chk(
        "`fitted_axis$inverse` must reproduce `x_vec` within relative tolerance."
      )
    }
  }
  invisible(x_vec)
}

#' @noRd
chk_settings <- function(x_vec, meta) {
  axis <- attr(x_vec, "fitted_axis")
  if (identical(meta$x_axis, "fitted") && is.null(axis)) {
    chk::abort_chk(
      "`meta$x_axis = 'fitted'` requires the `fitted_axis` attribute of `x_vec`."
    )
  }
  if (!is.null(axis) && !identical(meta$x_axis, "fitted")) {
    chk::abort_chk(
      "A `fitted_axis` attribute requires `meta$x_axis = 'fitted'`."
    )
  }
  # `resolution` and `x_range` are the settings the grid was built from and are
  # reported as such, so an object where they disagree with `x_vec` describes
  # itself wrongly. The compute functions read the control from the first grid
  # value, and `summarise_metric()` places realisations at `x_control`, so the
  # two must agree.
  if (!isTRUE(all.equal(unname(x_vec[1]), unname(meta$x_control)))) {
    chk::abort_chk(
      "`x_vec` must start at `meta$x_control`, the control concentration (",
      format(meta$x_control),
      "), not ",
      format(x_vec[1]),
      "."
    )
  }
  if (!isTRUE(all.equal(as.numeric(meta$x_range), range(x_vec)))) {
    chk::abort_chk(
      "`meta$x_range` must be the range of `x_vec` (",
      format(min(x_vec)),
      " to ",
      format(max(x_vec)),
      "), not ",
      format(meta$x_range[1]),
      " to ",
      format(meta$x_range[2]),
      "."
    )
  }
  if (
    !is.null(meta$x_original_range) &&
      (!isTRUE(all.equal(unname(meta$x_original_range[1]), unname(x_vec[1]))) ||
        meta$x_original_range[2] >= max(x_vec) ||
        !any(x_vec == meta$x_original_range[2]) ||
        meta$x_original_resolution != sum(x_vec <= meta$x_original_range[2]))
  ) {
    chk::abort_chk(
      "`meta$x_original_range` must start at the control and end at a grid node below the extended limit."
    )
  }
  if (meta$resolution != length(x_vec)) {
    chk::abort_chk(
      "`meta$resolution` must be the number of values in `x_vec` (",
      length(x_vec),
      "), not ",
      meta$resolution,
      "."
    )
  }
  invisible(meta)
}

#' @noRd
chk_curves <- function(curves, keys, x_vec, meta) {
  chk_aligned_shape(curves, "curves", keys)

  for (i in seq_along(curves)) {
    nm <- element_name("curves", i)
    chk::chk_matrix(curves[[i]], x_name = nm)
    chk::chk_numeric(curves[[i]], x_name = nm)
    if (nrow(curves[[i]]) != meta$n_realisation) {
      chk::abort_chk(
        nm,
        " must have ",
        meta$n_realisation,
        if (meta$n_realisation == 1) " row" else " rows",
        " to match `meta$n_realisation`, not ",
        nrow(curves[[i]]),
        "."
      )
    }
    grid <- if (is.list(x_vec)) x_vec[[i]] else x_vec
    if (ncol(curves[[i]]) != length(grid)) {
      chk::abort_chk(
        nm,
        " must have ",
        length(grid),
        " columns to match `x_vec`, not ",
        ncol(curves[[i]]),
        "."
      )
    }
  }
  invisible(curves)
}

#' @noRd
chk_aligned_list <- function(x, arg, keys, meta) {
  chk_aligned_shape(x, arg, keys)

  for (i in seq_along(x)) {
    nm <- element_name(arg, i)
    chk::chk_numeric(x[[i]], x_name = nm)
    chk::chk_vector(x[[i]], x_name = nm)
    chk::chk_length(x[[i]], as.integer(meta$n_realisation), x_name = nm)
  }
  invisible(x)
}

#' @noRd
chk_asymptote <- function(asymptote, keys, meta) {
  chk_aligned_shape(asymptote, "asymptote", keys)

  for (i in seq_along(asymptote)) {
    nm <- element_name("asymptote", i)
    chk::chk_list(asymptote[[i]], x_name = nm)
    if (!identical(names(asymptote[[i]]), c("decreasing", "increasing"))) {
      chk::abort_chk(
        nm,
        " must be a list named 'decreasing' and 'increasing'."
      )
    }
    for (direction in names(asymptote[[i]])) {
      element <- paste0("`asymptote[[", i, "]]$", direction, "`")
      values <- asymptote[[i]][[direction]]
      chk::chk_numeric(values, x_name = element)
      chk::chk_vector(values, x_name = element)
      chk::chk_length(
        values,
        as.integer(meta$n_realisation),
        x_name = element
      )
    }
  }
  invisible(asymptote)
}

#' Check that a slot is an unnamed list with one element per row of `keys`
#'
#' @noRd
chk_aligned_shape <- function(x, arg, keys) {
  chk::chk_list(x, x_name = paste0("`", arg, "`"))
  if (!is.null(names(x))) {
    chk::abort_chk(
      "`",
      arg,
      "` must be unnamed; each element is identified by its row of `keys`."
    )
  }
  if (length(x) != nrow(keys)) {
    chk::abort_chk(
      "`",
      arg,
      "` must have ",
      nrow(keys),
      if (nrow(keys) == 1) " element" else " elements",
      " to match the rows of `keys`, not ",
      length(x),
      "."
    )
  }
  invisible(x)
}

#' @noRd
element_name <- function(arg, i) {
  paste0("`", arg, "[[", i, "]]`")
}

#' Print a toxval_pred
#'
#' @param x An object of class `toxval_pred`.
#' @param ... Unused.
#'
#' @return `x`, invisibly.
#'
#' @export
#' @noRd
print.toxval_pred <- function(x, ...) {
  meta <- x$meta
  grids <- if (is.list(x$x_vec)) x$x_vec else list(x$x_vec)
  bounds <- range(unlist(grids, use.names = FALSE))
  cat("<toxval_pred> ", meta$source_class, "\n", sep = "")
  cat(
    "  realisations: ",
    meta$n_realisation,
    " (",
    meta$realisation,
    ")\n",
    sep = ""
  )
  cat(
    "  grid:         ",
    meta$x_var,
    ", ",
    if (length(grids) == 1L) {
      length(grids[[1]])
    } else {
      paste(range(lengths(grids)), collapse = " to ")
    },
    " values from ",
    format(bounds[1]),
    " to ",
    format(bounds[2]),
    "\n",
    sep = ""
  )
  cat("  curves:       ", print_curves(x$keys, meta), "\n", sep = "")
  cat(
    "  threshold:    ",
    if (
      is.null(x$threshold) ||
        all(vapply(
          x$threshold,
          function(value) all(is.na(value) & !is.nan(value)),
          logical(1)
        ))
    ) {
      "none"
    } else {
      "present"
    },
    "\n",
    sep = ""
  )
  cat(
    "  control:      ",
    if (is.null(x$control)) "none" else "present",
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @noRd
print_curves <- function(keys, meta) {
  if (ncol(keys) == 0) {
    return("1 (ungrouped)")
  }
  # `multi_var` holds the response names themselves, so the column is labelled
  # by its own name
  vars <- c(group = meta$group_var, response = "response")
  descriptors <- vapply(
    names(keys),
    function(col) {
      values <- unique(as.character(keys[[col]]))
      paste0(vars[[col]], ": ", paste(values, collapse = ", "))
    },
    character(1)
  )
  paste0(nrow(keys), " by ", paste(descriptors, collapse = "; "))
}
