#' Summarise predicted curves over their grids
#'
#' `summary()` gives the requested pointwise quantiles of each curve's
#' realisations. Rows follow the order of `object$keys`, then the order of each
#' curve's grid. For a `bayesnec` fit with an inline-transformed predictor such
#' as `crf(log(x))`, `x` gives the original concentration rather than the
#' fitted log concentration. `xform` changes only the `x` column.
#'
#' @param object A [toxval_pred] object.
#' @param probs Numeric quantile probabilities between 0 and 1, in output
#'   column order. Repeated probabilities receive distinct column names.
#' @param xform A function applied to each recorded predictor grid. It must
#'   give a numeric vector of the same length.
#' @param ... Must be empty. Unused arguments are an error.
#'
#' @return A base data frame with one row per grid value and curve. It has
#'   `x`, the `group` and `response` columns present in `object$keys`, in their
#'   original order, and one numeric column per probability. Quantile columns
#'   are named `q` followed by the percentage (for example, `q50`);
#'   repeated names receive suffixes from [base::make.unique()]. Missing
#'   realisations are omitted from each pointwise quantile.
#'
#' @seealso [plot.toxval_pred()]
#' @examplesIf requireNamespace("drc", quietly = TRUE)
#' \donttest{
#' fit <- drc::drm(rootl ~ conc, data = drc::ryegrass, fct = drc::LL.4())
#' pred <- toxval_predict(fit, n_boot = 20, resolution = 10, seed = 1)
#' summary(pred)
#' }
#'
#' @export
summary.toxval_pred <- function(
  object,
  probs = c(0.5, 0.025, 0.975),
  xform = identity,
  ...
) {
  chk_dots_unused(..., source = "toxval_pred")
  if (
    !is.numeric(probs) ||
      !length(probs) ||
      anyNA(probs) ||
      any(probs < 0 | probs > 1)
  ) {
    stop(
      "`probs` must contain numeric probabilities between 0 and 1.",
      call. = FALSE
    )
  }
  if (!is.function(xform)) {
    stop("`xform` must be a function.", call. = FALSE)
  }

  quantile_names <- make.unique(paste0("q", probs * 100))
  rows <- lapply(seq_along(object$curves), function(i) {
    grid <- curve_grid(object, i)
    xx <- xform(grid)
    if (!is.numeric(xx) || length(xx) != length(grid)) {
      stop("`xform` must give one numeric value per grid value.", call. = FALSE)
    }
    q <- curve_quantiles(object$curves[[i]], probs)
    quantiles <- as.data.frame(t(q))
    names(quantiles) <- quantile_names
    data.frame(
      x = as.numeric(xx),
      object$keys[rep(i, length(grid)), , drop = FALSE],
      quantiles,
      check.names = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Compute pointwise curve quantiles
#' @param curve A matrix with realisations in rows and grid values in columns.
#' @param probs Quantile probabilities in output row order.
#' @return A matrix with one row per probability and one column per grid value.
#' @noRd
curve_quantiles <- function(curve, probs) {
  matrix(
    apply(curve, 2, stats::quantile, probs = probs, na.rm = TRUE),
    nrow = length(probs)
  )
}
