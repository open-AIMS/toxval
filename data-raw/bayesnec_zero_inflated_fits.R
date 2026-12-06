# Run from the package root with bayesnec 3.0.0 on predev.
# Keep the posterior draws and remove the compiled Stan model before saving.

set.seed(141)
# bayesnec resolves these family constructors on the attached search path.
suppressPackageStartupMessages(library(brms))
data <- bayesnec::nec_data
data$y_count <- ifelse(
  stats::runif(nrow(data)) < 0.2,
  0L,
  stats::rpois(nrow(data), 30 * data$y)
)

for (family in c("zero_inflated_poisson", "zero_inflated_negbinomial")) {
  for (model in if (family == "zero_inflated_poisson") {
    c("ecx4param", "ecxlin")
  } else {
    "ecx4param"
  }) {
    fit <- bayesnec::bnec(
      y_count ~ crf(x, model = model),
      data = data,
      family = getExportedValue("brms", family)(link = "log"),
      chains = 2,
      iter = 200,
      warmup = 150,
      thin = 2,
      seed = 141,
      sample_prior = "no",
      open_progress = FALSE,
      refresh = 0
    )
    stopifnot(
      inherits(fit, "bayesnecfit"),
      identical(fit$fit$family$family, family),
      brms::ndraws(fit$fit) == 50
    )
    fit$fit$fit@stanmodel <- methods::new("stanmodel")
    attr(fit$fit$fit, "CmdStanModel") <- NULL
    name <- paste("bayesnec", family, model, sep = "_")
    assign(name, fit)
    save(
      list = name,
      file = file.path("tests/testthat/fixtures", paste0(name, ".rda")),
      compress = "xz"
    )
    rm(list = name)
  }
}
