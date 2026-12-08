# Expected curves from the bayesnec 3.0.0 posterior prediction methods.
# Run from the package root with the pinned bayesnec library on R_LIBS.
fixture_dir <- "tests/testthat/fixtures"
load_fit <- function(name) {
  env <- new.env(parent = emptyenv())
  load(file.path(fixture_dir, paste0(name, ".rda")), envir = env)
  env[[name]]
}
cases <- list()
for (name in c("bayesnec_group_unequal", "bayesnec_joint_shifted")) {
  fit <- load_fit(name)
  pred <- toxval::toxval_predict(fit, resolution = 30)
  expected <- lapply(seq_along(pred$curves), function(i) {
    if (inherits(fit, "bayesnecgroupfit")) {
      level <- fit$fits[[i]]
      newdata <- bayesnec::bnec_newdata(
        level,
        resolution = 30,
        x_range = range(pred$x_vec[[i]])
      )
      values <- brms::posterior_epred(level, newdata = newdata)
      values[seq_len(nrow(pred$curves[[i]])), , drop = FALSE]
    } else {
      newdata <- bayesnec::bnec_newdata(
        fit,
        resolution = 30,
        x_range = range(pred$x_vec[[i]])
      )
      newdata <- newdata[
        as.character(newdata[[fit$group_var]]) == fit$levels[i],
        ,
        drop = FALSE
      ]
      brms::posterior_epred(fit, newdata = newdata)
    }
  })
  cases[[length(cases) + 1L]] <- list(
    fit = name,
    component = NULL,
    grid = pred$x_vec,
    curves = expected
  )
}
fit <- load_fit("bayesnec_hurdle_log")
for (component in c("combined", "growth", "survival")) {
  pred <- toxval::toxval_predict(fit, resolution = 30, which = component)
  newdata <- bayesnec::bnec_newdata(
    fit,
    resolution = 30,
    x_range = range(pred$x_vec)
  )
  newdata$x <- as.numeric(pred$x_vec)
  expected <- brms::posterior_epred(
    fit,
    which = component,
    newdata = newdata
  )
  cases[[length(cases) + 1L]] <- list(
    fit = "bayesnec_hurdle_log",
    component = component,
    grid = pred$x_vec,
    curves = list(expected)
  )
}
saveRDS(
  cases,
  file.path(fixture_dir, "bayesnec_composed_reference_curves.rds"),
  compress = "xz"
)
