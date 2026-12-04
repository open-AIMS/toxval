# Run from the package root with bayesnec 3.0.0 on predev.
# Keep the posterior draws and remove the compiled Stan model before saving.

set.seed(138)

for (model in c("ecx4param", "ecxlin")) {
  fit <- bayesnec::bnec(
    y ~ crf(x, model = model),
    data = bayesnec::nec_data,
    family = brms::Beta(link = "logit"),
    chains = 2,
    iter = 200,
    warmup = 150,
    thin = 2,
    seed = 138,
    sample_prior = "no",
    open_progress = FALSE
  )
  stopifnot(
    inherits(fit, "bayesnecfit"),
    identical(fit$fit$family$link, "logit"),
    brms::ndraws(fit$fit) == 50
  )
  fit$fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit$fit, "CmdStanModel") <- NULL
  name <- paste0("bayesnec_logit_", model)
  assign(name, fit)
  save(
    list = name,
    file = file.path("tests/testthat/fixtures", paste0(name, ".rda")),
    compress = "xz"
  )
  rm(list = name)
}
