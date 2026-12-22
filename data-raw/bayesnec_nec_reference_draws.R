# Reference draws from bayesnec 3.0.0 at 916a62f5.
# Run from the package root after fitting the examples in bayesnec_nec_classes.R.
directory <- "tests/testthat/fixtures"
read_fit <- function(name) {
  env <- new.env(parent = emptyenv())
  load(file.path(directory, paste0(name, ".rda")), envir = env)
  env[[name]]
}

reference <- function(name) {
  fit <- read_fit(name)
  resolution <- 1000
  if (name == "bayesnec_hurdle_plates") {
    # bayesnec reads the observed curves again at the nsec() default.
    resolution <- 500
    values <- bayesnec::nec(fit, posterior = TRUE, pool = "none")
  } else if (name == "bayesnec_hurdle_log") {
    # The fixture retains 30 fitted draws and the NSEC from all 150.
    # Read each reference again over the retained controls.
    values <- pmin(
      bayesnec::nsec(fit$growth, posterior = TRUE, resolution = resolution),
      bayesnec::nsec(fit$survival, posterior = TRUE, resolution = resolution)
    )
  } else if (name == "bayesnec_joint_hurdle_gamma") {
    # nec() refuses the smooth response equation. The stored posterior
    # is the NSEC of the combined curve.
    values <- bayesnec::nsec(fit, posterior = TRUE, resolution = resolution)
    stopifnot(identical(as.numeric(values), as.numeric(fit$ne_posterior)))
  } else if (inherits(fit, c("bayesnecgroupfit", "bayesnecjointfit"))) {
    values <- bayesnec::nec(fit, posterior = TRUE, pool = "none")
  } else {
    values <- bayesnec::nec(fit, posterior = TRUE)
  }
  if (!is.list(values)) {
    values <- list(values)
  }
  list(resolution = resolution, draws = lapply(values, as.numeric))
}
fixtures <- c(
  "bayesnec_hurdle_plates",
  "bayesnec_hurdle_log",
  "bayesnec_joint_hurdle_gamma",
  "bayesnec_hurdle_nec",
  "bayesnec_hurdle_mixed",
  "bayesnec_two_part_nec",
  "bayesnec_group_nec",
  "bayesnec_joint_nec"
)
saveRDS(
  stats::setNames(lapply(fixtures, reference), fixtures),
  file.path(directory, "bayesnec_nec_reference_draws.rds"),
  compress = "xz"
)
