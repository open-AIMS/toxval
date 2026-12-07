# Run from the package root with brms 2.23.0.
# Keep the posterior draws and remove the compiled Stan model before saving.

set.seed(141)
data <- bayesnec::nec_data
n <- nrow(data)
data$y_count <- ifelse(
  stats::runif(n) < 0.2,
  0L,
  stats::rpois(n, 30 * data$y)
)
data$trials <- 20L
data$y_bin <- ifelse(
  stats::runif(n) < 0.2,
  0L,
  stats::rbinom(n, data$trials, data$y)
)
bounded <- pmin(pmax(data$y, 0.01), 0.99)
data$y_zib <- ifelse(stats::runif(n) < 0.2, 0, bounded)
u <- stats::runif(n)
data$y_zoib <- ifelse(u < 0.1, 0, ifelse(u < 0.2, 1, bounded))
data$y_pos <- 30 * pmax(data$y, 0.02) * exp(stats::rnorm(n, 0, 0.2))
data$y_hu <- ifelse(stats::runif(n) < 0.2, 0, data$y_pos)

make_formula <- function(lhs, ...) {
  brms::bf(
    stats::as.formula(paste(lhs, "~ bot + (top - bot) * exp(-exp(beta) * x)")),
    bot + top + beta ~ 1,
    ...,
    nl = TRUE
  )
}

log_prior <- c(
  brms::prior(normal(3.4, 1), nlpar = "top"),
  brms::prior(normal(0, 1), nlpar = "bot"),
  brms::prior(normal(0, 1), nlpar = "beta")
)
logit_prior <- c(
  brms::prior(normal(2, 1), nlpar = "top"),
  brms::prior(normal(-2, 1), nlpar = "bot"),
  brms::prior(normal(0, 1), nlpar = "beta")
)

specifications <- list(
  brms_zip_zi_intercept = list(
    formula = make_formula("y_count", zi ~ 1),
    family = brms::zero_inflated_poisson(link = "log"),
    prior = log_prior
  ),
  brms_zero_inflated_beta = list(
    formula = make_formula("y_zib"),
    family = brms::zero_inflated_beta(link = "logit"),
    prior = logit_prior
  ),
  brms_zero_one_inflated_beta = list(
    formula = make_formula("y_zoib"),
    family = brms::zero_one_inflated_beta(link = "logit"),
    prior = logit_prior
  ),
  brms_zero_inflated_binomial = list(
    formula = make_formula("y_bin | trials(trials)"),
    family = brms::zero_inflated_binomial(link = "logit"),
    prior = logit_prior
  ),
  brms_hurdle_gamma = list(
    formula = make_formula("y_hu"),
    family = brms::hurdle_gamma(link = "log"),
    prior = log_prior
  )
)

for (name in names(specifications)) {
  specification <- specifications[[name]]
  fit <- brms::brm(
    specification$formula,
    data = data,
    family = specification$family,
    prior = specification$prior,
    chains = 2,
    iter = 200,
    warmup = 150,
    thin = 2,
    seed = 141,
    refresh = 0,
    silent = 2,
    init = 0
  )
  stopifnot(inherits(fit, "brmsfit"), brms::ndraws(fit) == 50)
  fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit, "CmdStanModel") <- NULL
  assign(name, fit)
  save(
    list = name,
    file = file.path("tests/testthat/fixtures", paste0(name, ".rda")),
    compress = "xz"
  )
  rm(list = name)
}
