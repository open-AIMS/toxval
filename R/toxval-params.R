#' Parameters common to multiple toxval functions
#'
#' This is a documentation-only object whose parameter definitions are shared
#' across the package via `@inheritParams toxval_params`. It is not
#' intended to be called directly.
#'
#' @param object A model fitted with brms, drc, glm or bayesnec, or a
#'   [toxval_pred] object.
#' @param ... Additional arguments passed to [toxval_predict()], such as
#'   `n_boot` and `seed` for a `drc` or `glm` fit, `asymptote` for a `brmsfit`,
#'   `which` for a `bayesnechurdlefit`, or `dpar` for a two-part `bayesnecfit`.
#' @param x_var A string naming the predictor variable in `object`, or `NULL`
#'   where the class of `object` records which of its variables is the
#'   predictor. Each method states whether it accepts `NULL`.
#' @param group_var A string naming the grouping variable in `object`, or `NULL`
#'   for its default curve or mixture of observed levels.
#' @param pool One of `"none"`, `"mixture"`, `"mean_estimate"` or
#'   `"mean_curve"`. `"none"` is the default for population groups; an
#'   observed level of a spanning group-level term defaults to `"mixture"`.
#'   A population-level `group_var` first mixes the observed levels within
#'   each population group, then applies the requested `pool` across groups.
#'   A method other than `"none"` requires fitted groups or observed levels.
#'   Built-in grouped inputs include `brmsfit`, `drc`, `glm` and `bayesnec`
#'   fits, lists of `drc` fits, and [toxval_pred] objects. A new model class
#'   can also be pooled when its [toxval_predict()] method returns grouped
#'   keys and named positive fitted observation counts in `meta$group_counts`.
#'   Groups are weighted by these counts. A custom `toxval_pred` needs the
#'   same field. See [ecx()] and [nsec()] for the estimands.
#' @param resolution A whole number giving the number of predictor values to
#'   evaluate the curve at. Larger values estimate a metric more precisely. For
#'   a `bayesnec` fit with an inline transformation in `crf()`, these values are
#'   evenly spaced on the fitted predictor scale and inverted to recorded
#'   concentrations when both transformed endpoints are finite; otherwise
#'   they are evenly spaced on the recorded scale.
#' @param x_range A numeric vector of length 2 giving the range of predictor
#'   values to evaluate over, or `NULL` to use the range in the model data. The
#'   first value must equal the control concentration. With `x_control = "own"`
#'   and different controls across groups, it must equal the lowest group
#'   control; each group still starts at its own control and uses the supplied
#'   upper value.
#' @param extrapolate `FALSE` (the default), a finite upper limit, or a finite
#'   lower and upper pair on the recorded predictor scale. Nodes are appended
#'   beyond the original grid at its spacing, with the limit as the last node.
#'   The search starts at the control, so a lower limit below it has no effect.
#'   A limit below the upper end is refused; one equal to it leaves the grid
#'   unchanged. For an inline
#'   transformed `bayesnec` predictor, nodes are appended on the fitted scale.
#'   Supply this only with a fitted model; a [toxval_pred] already has a grid.
#' @param x_control `"own"` (the default, also selected by `NULL`) starts each
#'   curve at its own lowest observed concentration, or at the control
#'   recorded when a `bayesnec` fit was made. `"shared"` starts every curve
#'   at the lowest of those controls. A finite number sets one control
#'   concentration for all curves. An observed level under `"own"` ends at
#'   its own highest tested concentration; a population group retains the
#'   fit's highest concentration. A shared or numeric control without an
#'   observation in a group warns and names that group. A control outside
#'   the data range also warns.
#' @param draws A flag. If `TRUE`, a `draws` list column holds the
#'   per-realisation values of each row.
#' @param direction One or both of `"decreasing"` and `"increasing"`.
#'   Both are returned by default. A single value returns only that
#'   direction's rows, which equal the matching rows of the default, since
#'   both directions are estimated in every call. Rows are ordered decreasing
#'   then increasing, regardless of the order supplied.
#' @param prob_vals A numeric vector of the central, lower and upper quantiles
#'   to summarise the realisations by, in that order.
#' @param xform A function applied to the per-realisation concentrations before
#'   they are summarised, such as `exp` for a model fitted on log
#'   concentration. It must be monotone over the evaluated range and may be
#'   decreasing.
#' @param posterior `r lifecycle::badge("defunct")` Supplying it is an
#'   error. Use `draws`.
#' @param hormesis_def,horme `r lifecycle::badge("deprecated")` Both
#'   directions are returned by default; use `direction` to select one.
#'   These arguments are ignored.
#' @param by_group `r lifecycle::badge("deprecated")` Supplying `group_var`
#'   gives one estimate per level.
#'
#' @name toxval_params
#' @keywords internal
NULL
