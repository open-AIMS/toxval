# Fit with bayesnec 3.0.0 at 916a62f5. Run the stages hurdle, mixed and
# group in a fresh R session from the package root.
library(brms)
set.seed(126)
options(brms.backend = "cmdstanr", warn = 1)

strip_model <- function(object) {
  object$fit$fit@stanmodel <- methods::new("stanmodel")
  attr(object$fit$fit, "CmdStanModel") <- NULL
  object
}
save_fit <- function(name, object, compression = "xz") {
  assign(name, object)
  save(
    list = name,
    file = file.path("tests/testthat/fixtures", paste0(name, ".rda")),
    compress = compression
  )
}

stage <- match.arg(
  commandArgs(trailingOnly = TRUE),
  c("hurdle", "mixed", "group")
)
if (stage != "group") {
  dat <- expand.grid(x = c(0, 0.2, 0.5, 1, 2), replicate = seq_len(5))
  dat$y <- exp(
    1.7 - 0.7 * pmax(dat$x - 0.5, 0) + stats::rnorm(nrow(dat), sd = 0.12)
  )
  dat$y[dat$x >= 1 & dat$replicate >= 4] <- 0
  dat$y[dat$x == 2 & dat$replicate == 3] <- 0
  mixed <- stage == "mixed"
  formula <- if (mixed) {
    y ~ crf(x, "ecx4param", survival = "nec4param")
  } else {
    y ~ crf(x, "nec4param")
  }
  pair <- bayesnec::bnec_hurdle(
    formula,
    data = dat,
    family_growth = brms::brmsfamily("gamma", link = "log"),
    chains = 1,
    iter = 240,
    warmup = 200,
    seed = 126,
    refresh = 0,
    control = list(adapt_delta = 0.99, max_treedepth = if (mixed) 14 else 10)
  )
  pair$growth <- strip_model(pair$growth)
  pair$survival <- strip_model(pair$survival)
  if (mixed) {
    save_fit("bayesnec_hurdle_mixed", pair)
  } else {
    save_fit("bayesnec_hurdle_nec", pair)
    set.seed(127)
    two_part <- bayesnec::bnec_joint(
      pair,
      chains = 1,
      iter = 300,
      warmup = 250,
      seed = 127,
      refresh = 0,
      control = list(adapt_delta = 0.97, max_treedepth = 14)
    )
    save_fit("bayesnec_two_part_nec", strip_model(two_part))
  }
} else {
  dat <- expand.grid(
    x = c(0, 0.2, 0.5, 1, 2, 3),
    replicate = seq_len(5),
    site = factor(c("a", "b"))
  )
  dat$y <- 3 *
    exp(-0.7 * ifelse(dat$site == "a", pmax(dat$x - 0.6, 0), dat$x)) +
    stats::rnorm(nrow(dat), sd = 0.1)
  grouped <- bayesnec::bnec_group(
    y ~ crf(x, "nec3param"),
    data = dat,
    group_var = "site",
    family = "gaussian",
    chains = 1,
    iter = 240,
    warmup = 200,
    seed = 128,
    refresh = 0,
    control = list(adapt_delta = 0.99)
  )
  grouped$fits$b <- bayesnec::bnec(
    y ~ crf(x, "ecx4param"),
    data = dat[dat$site == "b", ],
    family = "gaussian",
    chains = 1,
    iter = 240,
    warmup = 200,
    seed = 129,
    refresh = 0,
    control = list(adapt_delta = 0.99)
  )
  grouped$fits <- lapply(grouped$fits, strip_model)
  save_fit("bayesnec_group_nec", grouped)
  joint <- bayesnec::bnec_joint(
    grouped,
    chains = 1,
    iter = 240,
    warmup = 200,
    seed = 130,
    refresh = 0,
    control = list(adapt_delta = 0.99)
  )
  # The link functions and sigma formula retain the grouped fit through
  # their environments. Recreate the same family outside the fitting call.
  joint$family <- joint$fit$family <- joint$fit$formula$family <-
    brms::brmsfamily("gaussian", link = "identity")
  environment(joint$fit$formula$pforms$sigma) <- globalenv()
  save_fit("bayesnec_joint_nec", strip_model(joint), "gzip")
}
