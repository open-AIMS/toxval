# Run from the package root with bayesnec 3.0.0 at 32b3f0ec.

library(bayesnec)

set.seed(54)
data <- data.frame(
  x = rep(c(0.1, 0.4, 0.8, 1.2, 1.6, 2, 2.5, 3), 4),
  g = factor(rep(letters[1:4], each = 8))
)
data <- data[!(data$g == "d" & data$x == 0.1), ]
offset <- c(a = -0.3, b = 0.1, c = 0.25, d = -0.1)[as.character(data$g)]
data$y <- plogis(
  2.5 - 1.6 * data$x + offset + stats::rnorm(nrow(data), sd = 0.15)
)

bayesnec_ogl_manec <- bnec(
  y ~ crf(x, model = c("ecx4param", "ecxlin")) + ogl(g),
  data = data,
  family = brms::Beta(link = "logit"),
  chains = 2,
  iter = 150,
  warmup = 100,
  thin = 2,
  seed = 54,
  refresh = 0
)
stopifnot(
  inherits(bayesnec_ogl_manec, "bayesmanecfit"),
  length(bayesnec_ogl_manec$mod_fits) == 2L
)
for (name in names(bayesnec_ogl_manec$mod_fits)) {
  fit <- bayesnec_ogl_manec$mod_fits[[name]]$fit
  fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit, "CmdStanModel") <- NULL
  bayesnec_ogl_manec$mod_fits[[name]]$fit <- fit
}
save(
  bayesnec_ogl_manec,
  file = "tests/testthat/fixtures/bayesnec_ogl_manec.rda",
  compress = "xz"
)
