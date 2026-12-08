# Expected metric draws from bayesnec 3.0.0 at commit 32b3f0ec.
# Run from the package root with the pinned bayesnec library on R_LIBS.
fixture_dir <- "tests/testthat/fixtures"
load_fit <- function(name) {
  env <- new.env(parent = emptyenv())
  load(file.path(fixture_dir, paste0(name, ".rda")), envir = env)
  env[[name]]
}
case <- function(
  fit,
  metric,
  pool = NULL,
  type = "absolute",
  x = 10,
  control = "own",
  extrapolate = FALSE,
  component = NULL
) {
  list(
    fit = fit,
    metric = metric,
    pool = pool,
    type = type,
    x = x,
    control = control,
    extrapolate = extrapolate,
    component = component
  )
}
cases <- list()
add <- function(...) {
  cases[[length(cases) + 1L]] <<- case(...)
}
for (fit in c("bayesnec_group_unequal", "bayesnec_joint_shifted")) {
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (metric in c("ecx", "nsec")) {
      types <- if (metric == "ecx") c("absolute", "relative") else "absolute"
      for (type in types) {
        add(
          fit,
          metric,
          pool,
          type,
          x = if (pool == "mean_estimate") 50 else 20
        )
      }
    }
  }
}
for (fit in c("bayesnec_group_plates", "bayesnec_joint_plates")) {
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    for (metric in c("ecx", "nsec")) {
      add(
        fit,
        metric,
        pool,
        control = if (pool == "mean_curve") "shared" else "own"
      )
    }
  }
}
for (fit in c("bayesnec_hurdle_plates")) {
  for (component in c("combined", "growth", "survival")) {
    for (metric in c("ecx", "nsec")) {
      add(fit, metric, component = component)
    }
  }
}
for (fit in c("bayesnec_joint_log", "bayesnec_hurdle_log")) {
  for (metric in c("ecx", "nsec")) {
    add(fit, metric)
    add(fit, metric, extrapolate = c(0.01, 3))
  }
}
for (metric in c("ecx", "nsec")) {
  add("bayesnec_joint_zip", metric)
}
for (component in c("mu", "hu")) {
  for (metric in c("ecx", "nsec")) {
    add("bayesnec_joint_hurdle_gamma", metric, component = component)
  }
}
for (i in seq_along(cases)) {
  item <- cases[[i]]
  fit <- load_fit(item$fit)
  args <- list(
    object = fit,
    resolution = 30,
    x_control = item$control,
    extrapolate = item$extrapolate,
    posterior = TRUE
  )
  if (!is.null(item$pool)) {
    args$pool <- item$pool
  }
  if (item$metric == "ecx") {
    args$ecx_val <- item$x
    args$type <- item$type
  }
  if (!is.null(item$component)) {
    args[[if (inherits(fit, "bayesnechurdlefit")) "which" else "dpar"]] <-
      item$component
  }
  result <- suppressMessages(suppressWarnings(do.call(
    if (item$metric == "ecx") bayesnec::ecx else bayesnec::nsec,
    args
  )))
  item$expected <- if (is.list(result)) {
    unname(lapply(result, as.numeric))
  } else {
    list(as.numeric(result))
  }
  cases[[i]] <- item
  cat(i, "/", length(cases), item$fit, item$metric, item$pool, "\n")
}
saveRDS(
  cases,
  file.path(fixture_dir, "bayesnec_composed_reference_draws.rds"),
  compress = "xz"
)
