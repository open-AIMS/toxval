library(brms)
set.seed(126)

dat <- expand.grid(x = c(0, 0.2, 0.5, 1, 2), replicate = seq_len(5))
dat$y <- exp(1.7 - 0.7 * dat$x + stats::rnorm(nrow(dat), sd = 0.12))
dat$y[dat$x >= 1 & dat$replicate >= 4] <- 0
dat$y[dat$x == 2 & dat$replicate == 3] <- 0

bayesnec_hurdle_gamma <- bayesnec::bnec_hurdle(
  y ~ crf(x, "ecx4param"),
  data = dat,
  family_growth = brms::brmsfamily("gamma", link = "log"),
  chains = 1,
  iter = 100,
  warmup = 60,
  seed = 126,
  open_progress = FALSE,
  refresh = 0
)
stopifnot(inherits(bayesnec_hurdle_gamma, "bayesnechurdlefit"))
for (part in c("growth", "survival")) {
  fit <- bayesnec_hurdle_gamma[[part]]
  fit$fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit$fit, "CmdStanModel") <- NULL
  bayesnec_hurdle_gamma[[part]] <- fit
}

set.seed(127)
bayesnec_joint_hurdle_gamma <- bayesnec::bnec_joint(
  bayesnec_hurdle_gamma,
  chains = 1,
  iter = 100,
  warmup = 60,
  seed = 127,
  open_progress = FALSE,
  refresh = 0
)
stopifnot(inherits(bayesnec_joint_hurdle_gamma, "bayesnecfit"))
bayesnec_joint_hurdle_gamma$fit$fit@stanmodel <- methods::new("stanmodel")
attr(bayesnec_joint_hurdle_gamma$fit$fit, "CmdStanModel") <- NULL
save(
  bayesnec_joint_hurdle_gamma,
  file = "tests/testthat/fixtures/bayesnec_joint_hurdle_gamma.rda",
  compress = "xz"
)
