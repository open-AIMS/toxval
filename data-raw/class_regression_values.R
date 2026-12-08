# Reference values were generated from toxval predev at commit 2e4c057.
arguments <- commandArgs(trailingOnly = TRUE)
if (length(arguments) != 1L) {
  stop("Supply the path to a predev checkout as the one script argument.")
}
source_dir <- normalizePath(arguments[[1]], mustWork = TRUE)
if (!file.exists(file.path(source_dir, "DESCRIPTION"))) {
  stop("The predev checkout must contain DESCRIPTION.")
}
fixture_dir <- "tests/testthat/fixtures"
devtools::load_all(source_dir, quiet = TRUE)

read_fixture <- function(name) {
  env <- new.env(parent = emptyenv())
  load(file.path(fixture_dir, paste0(name, ".rda")), envir = env)
  env[[name]]
}
fits <- lapply(
  c("bnec_model_1", "bayesnec_manec_example", "brms_model_1", "nsec_drc_1"),
  read_fixture
)
names(fits) <- c("bayesnecfit", "bayesmanecfit", "brmsfit", "drc")
dat <- data.frame(
  x = rep(c(0, 0.5, 1, 2, 3), each = 3),
  success = c(16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 3, 2, 1),
  failure = 20 - c(16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 3, 2, 1)
)
fits$glm <- stats::glm(
  cbind(success, failure) ~ x,
  data = dat,
  family = stats::binomial()
)
fits$toxval_pred <- toxval::toxval_predict(
  fits$brmsfit,
  x_var = "x",
  resolution = 30
)
class_regression_values <- lapply(names(fits), function(name) {
  fit <- fits[[name]]
  common <- list(object = fit, resolution = 30)
  if (name %in% c("brmsfit", "glm")) {
    common$x_var <- "x"
  }
  if (name %in% c("drc", "glm")) {
    common <- c(common, list(n_boot = 50, seed = 42))
  }
  if (identical(name, "toxval_pred")) {
    common$resolution <- NULL
  }
  suppressWarnings(suppressMessages(list(
    ecx = do.call(toxval::ecx, c(common, list(proportion = 0.1, draws = TRUE))),
    nsec = do.call(toxval::nsec, c(common, list(draws = TRUE)))
  )))
})
names(class_regression_values) <- names(fits)
saveRDS(
  class_regression_values,
  file.path(fixture_dir, "class_regression_values.rds")
)
predictions <- list(
  bayesnec = toxval::toxval_predict(fits$bayesnecfit, resolution = 8),
  brms = toxval::toxval_predict(fits$brmsfit, x_var = "x", resolution = 8),
  glm = toxval::toxval_predict(
    fits$glm,
    x_var = "x",
    resolution = 8,
    n_boot = 10,
    seed = 42
  )
)
results <- lapply(predictions, function(pred) {
  suppressWarnings(suppressMessages(list(
    ecx = toxval::ecx(pred, proportion = 0.1, draws = TRUE),
    nsec = toxval::nsec(pred, draws = TRUE)
  )))
})
saveRDS(
  list(predictions = predictions, results = results),
  file.path(fixture_dir, "class_regression_predictions.rds")
)
