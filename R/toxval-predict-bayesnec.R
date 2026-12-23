# Helpers for the toxval_predict() methods for bayesnec fits, which are in
# toxval-predict.R so that roxygen reads them after the generic they document.

#' The `bayesnec` classes with a `toxval_predict()` method
#'
#' @noRd
bnec_supported_classes <- function() {
  c(
    "bayesnecfit",
    "bayesmanecfit",
    "bayesnecgroupfit",
    "bayesnecjointfit",
    "bayesnechurdlefit"
  )
}

#' Whether `bayesnec` is installed
#'
#' Separate so that tests can mock it.
#'
#' @noRd
bayesnec_available <- function() {
  requireNamespace("bayesnec", quietly = TRUE)
}

#' Check that `bayesnec` is installed
#'
#' The grid and the predictor are read through `bayesnec`.
#'
#' @param object A `bnecfit`.
#'
#' @return `object`, invisibly.
#'
#' @noRd
check_bayesnec_installed <- function(object) {
  if (!bayesnec_available()) {
    chk::abort_chk(
      "`bayesnec` must be installed to compute on a ",
      chk::cc(class(object)[1]),
      "."
    )
  }
  invisible(object)
}

#' The control recorded when a `bayesnec` fit was made
#'
#' A model average reads its first equation for the grid. `bnec()` records the
#' control in `call_args`; internal level objects can use `x_control`.
#'
#' @param object A `bayesnecfit` or `bayesmanecfit`.
#' @return A number, or `NULL` when no control was recorded.
#' @noRd
bnec_recorded_x_control <- function(object) {
  if (inherits(object, "bayesmanecfit")) {
    if (is.null(object$mod_fits[[1]])) {
      return(NULL)
    }
    object <- object$mod_fits[[1]]
  }
  if (!is.null(object$x_control)) {
    return(object$x_control)
  }
  object$call_args$x_control
}

#' Control shared by the curves of a bayesnec fit
#' @param object A single fit or model set.
#' @param data_x The fitted predictor values.
#' @return The lowest recorded or observed control.
#' @noRd
bnec_shared_x_control <- function(object, data_x) {
  fits <- if (inherits(object, "bayesmanecfit")) {
    object$mod_fits
  } else {
    list(object)
  }
  fallback <- min(data_x)
  min(vapply(
    fits,
    function(fit) {
      recorded <- bnec_recorded_x_control(fit)
      if (is.null(recorded)) fallback else recorded
    },
    numeric(1)
  ))
}

#' Resolve a `bayesnec` fit's control for one prediction grid
#'
#' A model set needs the same recorded control in every equation because its
#' equations share one grid. An explicit control supplies one value for all.
#'
#' @param object A `bayesnecfit` or `bayesmanecfit`.
#' @param x_control The explicit control, or `NULL`.
#' @return A list with the control `value` and whether it was `recorded`.
#' @noRd
resolve_bnec_x_control <- function(object, x_control) {
  if (!is.null(x_control)) {
    return(list(value = x_control, recorded = FALSE))
  }

  if (inherits(object, "bayesmanecfit")) {
    records <- lapply(object$mod_fits, bnec_recorded_x_control)
    equations <- names(records)
    for (i in seq_along(records)) {
      chk_bnec_control_record(records[[i]], equations[[i]])
    }
    first <- records[[1]]
    same <- vapply(
      records,
      function(value) {
        if (is.null(first)) {
          return(is.null(value))
        }
        !is.null(value) && value == first
      },
      logical(1)
    )
    if (!all(same)) {
      labelled <- paste0(
        equations,
        " = ",
        vapply(
          records,
          function(value) {
            if (is.null(value)) "none" else format(value)
          },
          character(1)
        )
      )
      chk::abort_chk(
        "The equations of `object` record different controls: ",
        paste(labelled, collapse = ", "),
        "; supply an explicit `x_control` to use one control for the set."
      )
    }
    recorded <- first
  } else {
    recorded <- bnec_recorded_x_control(object)
    chk_bnec_control_record(recorded)
  }
  list(value = recorded, recorded = !is.null(recorded))
}

#' Validate a control read from a fit's record
#'
#' @param value The recorded value, or `NULL`.
#' @param equation The model equation, or `NULL` for a single fit.
#' @return `value`, invisibly.
#' @noRd
chk_bnec_control_record <- function(value, equation = NULL) {
  valid <- tryCatch(
    {
      chk_x_control(value)
      TRUE
    },
    error = function(e) FALSE
  )
  if (!valid) {
    location <- if (is.null(equation)) {
      "the fit"
    } else {
      paste0("equation '", equation, "'")
    }
    chk::abort_chk(
      "The `x_control` recorded in ",
      location,
      " must be one finite number; supply an explicit `x_control` to override it."
    )
  }
  invisible(value)
}

#' Check a control read from a fit's record
#'
#' @param curve The prediction matrix.
#' @param recorded_control The recorded control, or `NULL` for another source.
#' @return `curve`, invisibly.
#' @noRd
chk_bnec_recorded_control <- function(curve, recorded_control) {
  if (!is.null(recorded_control) && !any(is.finite(curve[, 1]))) {
    chk::abort_chk(
      "The control ",
      format(recorded_control),
      " read from the fit's record gives no finite prediction; ",
      "supply an explicit `x_control` to override it."
    )
  }
  invisible(curve)
}

#' Check that a `bayesnecfit` has a single expected-value curve
#'
#' Joint refit levels and the count part of a hurdle fit are errors. A
#' two-part family is accepted only when its caller can read both parts.
#'
#' @param object A `bayesnecfit`.
#' @param allow_two_part Whether the caller reads two-part expected values.
#'
#' @return `object`, invisibly.
#'
#' @noRd
chk_bayesnec_supported <- function(object, allow_two_part = FALSE) {
  # One level of a joint refit inherits `bayesnecfit`, so it dispatches to this
  # method, but its brmsfit is fitted to every level's data
  if (inherits(object, "bayesnecjointlevel")) {
    chk::abort_chk(
      "`object` must not be one level of a `bnec_joint()` refit; joint refits ",
      "are not yet supported by `toxval_predict()`."
    )
  }
  family <- object$fit$family$family
  # These families fit the zeros in a second part, so there is no single curve
  # to compute a metric on
  if (!allow_two_part && family %in% bnec_two_part_families()) {
    chk::abort_chk(
      "`object` must not be fitted with the family ",
      chk::cc(family),
      ", which models the zeros in a separate part; such fits are not yet ",
      "supported by `toxval_predict()`."
    )
  }
  # The count part of a `bnec_hurdle()` fit is truncated at zero, and `brms`
  # gives its expected value as a sum over a finite grid, which `bayesnec`
  # replaces with the closed form
  truncated <- isTRUE(
    attr(object$bayesnecformula, "bayesnec_internal_truncation")
  )
  if (truncated && family %in% c("poisson", "negbinomial")) {
    chk::abort_chk(
      "`object` must not be the zero-truncated count part of a ",
      "`bnec_hurdle()` fit; such fits are not yet supported by ",
      "`toxval_predict()`."
    )
  }
  invisible(object)
}

#' The `bayesnec` families that model the zeros in a second part
#'
#' @noRd
bnec_two_part_families <- function() {
  c(
    "hurdle_gamma",
    "hurdle_poisson",
    "hurdle_negbinomial",
    "zero_inflated_beta"
  )
}

#' Check that no `group_var` was given for a fit with one curve
#'
#' @param group_var The supplied `group_var`.
#' @param object The fitted model, for the message.
#'
#' @return `group_var`, invisibly.
#'
#' @noRd
chk_no_group_var <- function(group_var, object) {
  if (!is.null(group_var)) {
    fit <- if (inherits(object, "bayesmanecfit")) {
      object$mod_fits[[1]]$fit
    } else {
      object$fit
    }
    nested <- any(vapply(
      fitted_group_terms(fit),
      function(term) {
        group_var %in% all.vars(term)
      },
      logical(1)
    ))
    chk::abort_chk(
      if (nested) {
        "`group_var` is nested within concentration: each level was observed at only one concentration and has no curve of its own."
      } else {
        "`group_var` must be NULL for a single-curve `bnec()` fit."
      }
    )
  }
  invisible(group_var)
}

#' The predictor of a `bnec()` fit
#'
#' Read from the `bnec_pop` attribute of the model frame. For
#' `crf(log(x), ...)` it is `x`, the column the grid is built over.
#'
#' @param formula The `bayesnecformula` of the fit.
#' @param data The data the fit was made to.
#' @param x_var The supplied `x_var`, or `NULL`.
#'
#' @return A string.
#'
#' @noRd
bnec_x_var <- function(formula, data, x_var) {
  # model.frame() dispatches to bayesnec's method for a bayesnecformula
  pop <- attr(stats::model.frame(formula, data = data), "bnec_pop")
  found <- unname(pop[names(pop) == "x_var"])
  if (length(found) != 1) {
    chk::abort_chk(
      "The `crf()` term of `object` must name one predictor variable, not ",
      length(found),
      "."
    )
  }
  if (is.null(x_var)) {
    return(found)
  }
  if (x_var != found) {
    chk::abort_chk(
      "`x_var` must be ",
      chk::cc(found),
      ", the predictor in the `crf()` term of `object`, not ",
      chk::cc(x_var),
      "."
    )
  }
  x_var
}

#' The data `bayesnec` predicts a fit at, over a grid chosen by `toxval`
#'
#' `bnec_newdata()` sets the trials of a binomial or beta-binomial response and
#' the denominator of a `rate()` term to 1, and builds its grid as
#' `predict_grid()` does, so the predictor column reproduces `x_vec`.
#'
#' @param object A `bnecfit`.
#' @param x_vec The grid from `predict_grid()`.
#'
#' @return A data frame with one row per grid value.
#'
#' @noRd
bnec_grid <- function(object, x_vec) {
  bayesnec::bnec_newdata(
    object,
    resolution = length(x_vec),
    x_range = range(x_vec)
  )
}

#' Read an inline transformation from a bayesnec crf term
#'
#' @param object A single fit, model average or hurdle pair.
#' @return The transformation call, or `NULL` for a bare predictor.
#' @noRd
bnec_inline_call <- function(object) {
  if (inherits(object, "bayesnechurdlefit")) {
    object <- object$survival
  }
  if (inherits(object, "bayesmanecfit")) {
    object <- object$mod_fits[[1]]
  }
  find_crf <- function(expr) {
    if (!is.call(expr)) {
      return(NULL)
    }
    if (identical(expr[[1]], as.name("crf"))) {
      return(expr)
    }
    for (part in as.list(expr)[-1]) {
      found <- find_crf(part)
      if (!is.null(found)) return(found)
    }
    NULL
  }
  term <- find_crf(object$bayesnecformula[[3]])
  if (is.null(term)) {
    return(NULL)
  }
  arguments <- as.list(term)[-1]
  arg_names <- names(arguments)
  if (is.null(arg_names)) {
    arg_names <- rep("", length(arguments))
  }
  named_x <- which(arg_names == "x")
  if (length(named_x)) {
    x_call <- arguments[[named_x[1]]]
  } else {
    unnamed <- which(is.na(arg_names) | arg_names == "")
    if (!length(unnamed)) {
      return(NULL)
    }
    x_call <- arguments[[unnamed[1]]]
  }
  reading <- as.list(attr(
    stats::terms(stats::as.formula(call("~", x_call))),
    "variables"
  ))[-1]
  if (length(reading) == 1L) {
    x_call <- reading[[1]]
  }
  if (
    is.name(x_call) ||
      (is.call(x_call) &&
        identical(x_call[[1]], as.name("I")) &&
        length(x_call) == 2L &&
        is.name(x_call[[2]]))
  ) {
    return(NULL)
  }
  list(call = x_call, formula = object$bayesnecformula)
}

#' The literal shift inside a simple inline transformation
#' @noRd
bnec_literal_shift <- function(arg) {
  if (!is.call(arg) || length(arg) != 3L) {
    return(NULL)
  }
  op <- as.character(arg[[1]])
  left <- arg[[2]]
  right <- arg[[3]]
  constant <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
  if (op == "+" && is.name(left) && constant(right)) {
    return(right)
  }
  if (op == "+" && constant(left) && is.name(right)) {
    return(left)
  }
  if (op == "-" && is.name(left) && constant(right)) {
    return(-right)
  }
  NULL
}

#' Closed inverse of the inline forms supported by bayesnec
#' @noRd
bnec_closed_inverse <- function(expr, direction = 1) {
  if (!is.call(expr) || length(expr) != 2L || !is.name(expr[[1]])) {
    return(NULL)
  }
  if (identical(expr[[1]], as.name("I"))) {
    return(bnec_closed_inverse(expr[[2]], direction))
  }
  fun <- as.character(expr[[1]])
  input <- if (direction == 1) as.name("x") else call("-", as.name("x"))
  body <- switch(
    fun,
    log = call("exp", input),
    log10 = call("^", 10, input),
    log2 = call("^", 2, input),
    log1p = call("expm1", input),
    sqrt = call("^", input, 2),
    exp = call("log", input),
    NULL
  )
  if (is.null(body)) {
    return(NULL)
  }
  arg <- expr[[2]]
  if (!is.name(arg)) {
    shift <- bnec_literal_shift(arg)
    if (is.null(shift)) {
      return(NULL)
    }
    body <- call("-", body, shift)
  }
  eval(call("function", as.pairlist(alist(x = )), body), envir = baseenv())
}

#' Invert fitted search coordinates without retaining a fitted object
#' @noRd
bnec_axis_inverse <- function(axis, values) {
  inverse <- axis$inverse
  if (is.function(inverse)) {
    return(as.numeric(inverse(values)))
  }
  stats::approx(inverse$values, inverse$recorded, xout = values, rule = 1)$y
}

#' Give an inline predictor an even fitted-scale search grid
#'
#' A non-finite transformed endpoint leaves the recorded grid in use.
#' @param object A bayesnec fit.
#' @param recorded The recorded grid starting at the control.
#' @param x_var The recorded predictor name.
#' @param upper The optional recorded extrapolation limit.
#' @param limits The caller's explicit limits, checked on the fitted scale.
#' @return A list of recorded values, oriented fitted values and inverse, or `NULL`.
#' @noRd
bnec_fitted_grid <- function(
  object,
  recorded,
  x_var,
  upper = NULL,
  limits = NULL
) {
  inline <- bnec_inline_call(object)
  if (is.null(inline)) {
    return(NULL)
  }
  forward <- function(x) {
    data <- stats::setNames(list(x), x_var)
    as.numeric(eval(
      inline$call,
      envir = data,
      enclos = environment(inline$formula)
    ))
  }
  if (!is.null(limits)) {
    transformed <- suppressWarnings(forward(limits))
    if (length(transformed) != length(limits) || any(!is.finite(transformed))) {
      chk::abort_chk(
        "The `extrapolate` limit must be finite on the fitted predictor scale."
      )
    }
  }
  ends <- suppressWarnings(forward(recorded[c(1, length(recorded))]))
  if (length(ends) != 2L || any(!is.finite(ends))) {
    return(NULL)
  }
  if (ends[1] == ends[2]) {
    chk::abort_chk("The predictor range has no interval on the fitted scale.")
  }
  direction <- sign(ends[2] - ends[1])
  fitted <- seq(ends[1], ends[2], length.out = length(recorded))
  fitted_upper <- if (is.null(upper)) {
    NULL
  } else {
    out <- suppressWarnings(forward(upper))
    if (
      length(out) != 1L ||
        !is.finite(out) ||
        direction * out <= direction * ends[2]
    ) {
      chk::abort_chk(
        "The `extrapolate` upper limit must extend the finite fitted-scale grid."
      )
    }
    direction * out
  }
  inverse <- bnec_closed_inverse(inline$call, direction)
  probe <- suppressWarnings(forward(recorded))
  if (
    !is.null(inverse) &&
      !isTRUE(all.equal(
        inverse(direction * probe),
        recorded,
        tolerance = 1e-8
      ))
  ) {
    inverse <- NULL
  }
  if (is.null(inverse)) {
    # Numeric inversion needs a strictly monotone transformation on the range.
    check_x <- seq(
      recorded[1],
      recorded[length(recorded)],
      length.out = max(1000L, length(recorded))
    )
    check_x <- sort(unique(c(check_x, recorded)))
    check <- direction * suppressWarnings(forward(check_x))
    if (
      any(!is.finite(check)) ||
        !all(diff(check) > 0)
    ) {
      chk::abort_chk(
        "The inline predictor transformation has no monotone inverse over the grid."
      )
    }
    target <- stats::median(diff(check))
    for (pass in seq_len(20)) {
      wide <- which(diff(check) > target)
      if (!length(wide) || length(check_x) >= 20000L) {
        break
      }
      extra <- unlist(lapply(wide, function(k) {
        n <- min(ceiling((check[k + 1] - check[k]) / target), 100)
        seq(check_x[k], check_x[k + 1], length.out = n + 1)[-c(1, n + 1)]
      }))
      extra <- setdiff(unique(extra), check_x)
      if (!length(extra)) {
        break
      }
      check_x <- sort(c(check_x, extra))
      check <- direction * suppressWarnings(forward(check_x))
      if (any(!is.finite(check)) || !all(diff(check) > 0)) {
        chk::abort_chk(
          "The inline predictor transformation has no monotone inverse over the grid."
        )
      }
    }
    inverse <- list(values = check, recorded = check_x)
  }
  if (!is.null(upper) && is.list(inverse)) {
    extra_x <- seq(
      recorded[length(recorded)],
      upper,
      length.out = max(1000L, length(recorded))
    )[-1]
    extra_values <- direction * suppressWarnings(forward(extra_x))
    if (
      any(!is.finite(extra_values)) ||
        any(diff(c(utils::tail(inverse$values, 1), extra_values)) <= 0)
    ) {
      chk::abort_chk(
        "The inline predictor transformation has no monotone inverse over the extrapolation."
      )
    }
    inverse$values <- c(inverse$values, extra_values)
    inverse$recorded <- c(inverse$recorded, extra_x)
  }
  values <- direction * fitted
  if (!is.null(fitted_upper)) {
    values <- append_grid_values(values, fitted_upper)
  }
  # effect_at() adds supplied concentrations on the fitted predictor axis.
  at <- .effect_at_state$x
  if (!is.null(at)) {
    limit <- if (is.null(upper)) utils::tail(recorded, 1L) else upper
    at <- at[at >= recorded[1] & at <= limit]
    at_values <- direction * suppressWarnings(forward(at))
    if (any(!is.finite(at_values))) {
      chk::abort_chk("`x` must lie where the fitted predictor is defined.")
    }
    values <- sort(unique(c(values, at_values)))
  }
  axis <- list(values = values, inverse = inverse)
  if (direction < 0) {
    axis$reversed <- TRUE
  }
  raw <- bnec_axis_inverse(axis, axis$values)
  if (length(at)) {
    raw[match(at_values, values)] <- at
  }
  raw[1] <- recorded[1]
  raw[match(direction * ends[2], values)] <- recorded[length(recorded)]
  if (!is.null(upper)) {
    raw[length(raw)] <- upper
  }
  if (any(!is.finite(raw)) || any(diff(raw) <= 0)) {
    chk::abort_chk(
      "The fitted-scale grid cannot be inverted to increasing recorded concentrations."
    )
  }
  list(
    recorded = raw,
    axis = axis
  )
}

#' Check that every model of a model set has one family
#'
#' The family decides whether the averaged curve is a proportion.
#'
#' @param mod_fits The `mod_fits` of a `bayesmanecfit`.
#'
#' @return `mod_fits`, invisibly.
#'
#' @noRd
chk_one_family <- function(mod_fits) {
  families <- unique(vapply(
    mod_fits,
    function(component) component$fit$family$family,
    character(1)
  ))
  if (length(families) > 1) {
    chk::abort_chk(
      "Every model in `object` must have the same family, not ",
      chk::cc(families, conj = " and "),
      "."
    )
  }
  invisible(mod_fits)
}

#' The asymptotes of a `bnec()` fit at every draw
#'
#' The decreasing asymptote is the response-scale limit of the expected curve.
#' For an equation with `bot`, this is its transformed draw; for a bounded
#' curve without `bot`, it is 0. An `ogl()` term applies its population
#' intercept in the same form as the curve. For a zero-inflated count fit, the
#' limit is multiplied by `1 - zi` per draw. The result is `NA` where no lower
#' limit is defined. No `bayesnec` equation has an upper-asymptote parameter,
#' so the increasing asymptote is 1 for a proportion and otherwise `NA`.
#'
#' @param fit The `brmsfit` of one equation.
#' @param newdata Data for an observed or joint level, or `NULL`.
#' @param re_formula Formula selecting its spanning group terms.
#' @param level Whether `newdata` selects a level of a joint refit.
#'
#' @return A list of two numeric vectors with one value per draw, named
#'   `decreasing` and `increasing`.
#'
#' @noRd
bnec_asymptote <- function(
  fit,
  newdata = NULL,
  re_formula = NA,
  level = FALSE
) {
  n <- brms::ndraws(fit)
  family <- fit$family$family
  kind <- bnec_ogl_kind(fit)
  variables <- brms::variables(fit)
  if (
    identical(kind, NA_character_) ||
      (!is.null(kind) && !"b_ogl_Intercept" %in% variables && !level)
  ) {
    return(list(decreasing = rep(NA_real_, n), increasing = rep(NA_real_, n)))
  }
  read_level <- function(par) {
    unname(brms::posterior_linpred(
      fit,
      newdata = newdata[1, , drop = FALSE],
      nlpar = par,
      re_formula = re_formula,
      transform = TRUE
    )[, 1])
  }
  offset <- if (is.null(kind)) {
    rep(0, n)
  } else if (!is.null(newdata) && (!identical(re_formula, NA) || level)) {
    read_level("ogl")
  } else {
    unname(as.matrix(fit, variable = "b_ogl_Intercept")[, 1])
  }
  linkinv <- if (is.function(fit$family$linkinv)) {
    fit$family$linkinv
  } else {
    stats::make.link(fit$family$link)$linkinv
  }
  has_bot <- "b_bot_Intercept" %in%
    variables ||
    (level && any(grepl("^b_bot_", variables)))
  decreasing <- if (has_bot) {
    bot <- if (!is.null(newdata) && (!identical(re_formula, NA) || level)) {
      read_level("bot")
    } else {
      unname(as.matrix(fit, variable = "b_bot_Intercept")[, 1])
    }
    linear_limit <- if (is.null(kind)) {
      bot
    } else {
      switch(
        kind,
        log = bot * exp(offset),
        logit = bot * exp(offset) / (1 - bot + bot * exp(offset)),
        none = bot + offset
      )
    }
    linkinv(linear_limit)
  } else if (family %in% c("gaussian", "student")) {
    rep(NA_real_, n)
  } else if (
    is.null(kind) || (kind == "none" && fit$family$link != "identity")
  ) {
    rep(0, n)
  } else {
    linkinv(if (kind == "none") offset else rep(0, n))
  }
  if (family %in% c("zero_inflated_poisson", "zero_inflated_negbinomial")) {
    zi <- if (level) {
      unname(brms::posterior_epred(
        fit,
        newdata = newdata[1, , drop = FALSE],
        dpar = "zi",
        re_formula = re_formula
      )[, 1])
    } else {
      unname(as.matrix(fit, variable = "zi")[, 1])
    }
    decreasing <- (1 - zi) * decreasing
  }
  upper <- response_upper_bound(list(family = family), NULL, 1)
  increasing <- rep(if (is.finite(upper)) upper else NA_real_, n)
  list(decreasing = decreasing, increasing = increasing)
}

#' The form in which `ogl()` changes a fitted mean
#'
#' Match the stored formula because `bayesnec` changes the `ogl` expression
#' according to the equation and family. Return `NA` for an unrecognised form.
#'
#' @param fit The `brmsfit` of one equation.
#' @return `NULL` without `ogl`, otherwise `"none"`, `"log"`, `"logit"`, or `NA`.
#' @noRd
bnec_ogl_kind <- function(fit) {
  pforms <- names(fit$formula$pforms)
  if (!"ogl" %in% pforms) {
    return(NULL)
  }
  rhs <- fit$formula$formula[[3]]
  if ("bnecmu" %in% pforms) {
    if (identical(rhs, quote(bnecmu * exp(ogl)))) {
      return("log")
    }
    if (
      identical(
        rhs,
        quote(bnecmu * exp(ogl) / (1 - bnecmu + bnecmu * exp(ogl)))
      )
    ) {
      return("logit")
    }
    return(NA_character_)
  }
  while (
    is.call(rhs) &&
      length(rhs) == 3L &&
      (identical(rhs[[1]], as.name("+")) ||
        identical(rhs[[1]], as.name("-")))
  ) {
    rhs <- rhs[[2]]
  }
  if (identical(rhs, as.name("ogl"))) "none" else NA_character_
}

#' The draws a model average keeps from each model
#'
#' Reproduces `bayesnec`'s own choice of draws: the index stored on the object
#' when it was made for the same number of draws, and otherwise a rebuild from
#' the stored seed, or from 216, `bayesnec`'s default. Each model keeps
#' `round(n * weight)` of the `n` draws, sampled without replacement.
#'
#' @param object A `bayesmanecfit`.
#' @param model_set The names of the models, in the order of `object$mod_fits`.
#' @param weights The model weights, named by model.
#' @param n The smallest number of draws among the models.
#'
#' @return A list with `rows`, a list of row numbers named by model, and
#'   `seed`, the seed the index was drawn with, or `NULL` where it is not
#'   recorded.
#'
#' @noRd
bnec_draw_index <- function(object, model_set, weights, n) {
  stored <- object$w_draw_index
  sample_size <- object$sample_size
  if (!isTRUE(sample_size == n) && bnec_undercounted_set(object, n)) {
    n <- sample_size
  }
  if (
    !is.null(stored) &&
      isTRUE(sample_size == n) &&
      all(model_set %in% names(stored))
  ) {
    return(list(rows = stored[model_set], seed = object$w_draw_seed))
  }
  seed <- object$w_draw_seed
  if (is.null(seed)) {
    seed <- 216L
  }
  # `with_seed()` restores the caller's seed and generator kinds on exit, as
  # `bayesnec` does around the same draw
  rows <- withr::with_seed(
    seed,
    lapply(model_set, function(m) {
      sample(seq_len(n), as.integer(round(n * weights[[m]])))
    }),
    .rng_sample_kind = "Rejection"
  )
  list(rows = stats::setNames(rows, model_set), seed = seed)
}

#' Whether an older bayesnec fit recorded fewer draws than its models hold
#'
#' @param object A `bayesmanecfit`.
#' @param n The smallest number of draws held by its models.
#'
#' @return A flag.
#'
#' @noRd
bnec_undercounted_set <- function(object, n) {
  fits <- object$mod_fits
  if (!length(fits)) {
    return(FALSE)
  }
  sim <- fits[[1]]$fit$fit@sim
  recorded <- ceiling((sim$iter - sim$warmup) / sim$thin * sim$chains)
  isTRUE(object$sample_size == recorded) &&
    isTRUE(n == min(vapply(fits, function(x) brms::ndraws(x$fit), numeric(1))))
}
