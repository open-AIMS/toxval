# Run from the package root with bayesnec 3.0.0 on predev.
# The two fits exercise the additive and bounded forms of ogl().

set.seed(202)
data <- bayesnec::nec_data
data$g <- factor(rep(c("a", "b", "c", "d"), length.out = nrow(data)))
group_effect <- c(a = -0.05, b = 0, c = 0.03, d = 0.05)[as.character(data$g)]
data$y_g <- pmin(pmax(data$y + group_effect, 0.002), 0.998)

for (link in c("logit", "identity")) {
  fit <- bayesnec::bnec(
    y_g ~ crf(x, model = "ecx4param") + ogl(g),
    data = data,
    family = brms::Beta(link = link),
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
    identical(fit$fit$family$link, link),
    brms::ndraws(fit$fit) == 50
  )
  if ("bnecmu" %in% names(fit$fit$formula$pforms)) {
    # The generated formula uses base functions but retains its fitting frame.
    environment(fit$fit$formula$pforms$bnecmu) <- baseenv()
  }
  fit$fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit$fit, "CmdStanModel") <- NULL
  name <- paste0("bayesnec_ogl_", link)
  assign(name, fit)
  save(
    list = name,
    file = file.path("tests/testthat/fixtures", paste0(name, ".rda")),
    compress = "xz"
  )
  rm(list = name)
}
