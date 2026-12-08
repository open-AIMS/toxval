set.seed(124)

dat <- expand.grid(
  x = c(0, 0.2, 0.5, 1, 2),
  replicate = seq_len(3),
  site = factor(c("a", "b"))
)
dat$x[dat$site == "b"] <- dat$x[dat$site == "b"] + 0.2
dat$y <- pmin(
  0.95,
  pmax(
    0.02,
    0.82 /
      (1 + 1.5 * dat$x) +
      ifelse(dat$site == "b", 0.04, 0) +
      stats::rnorm(nrow(dat), sd = 0.03)
  )
)

bayesnec_group_unequal <- bayesnec::bnec_group(
  y ~ crf(x, "ecx4param"),
  data = dat,
  group_var = "site",
  family = brms::Beta(link = "logit"),
  chains = 1,
  iter = 100,
  warmup = 60,
  seed = 124,
  open_progress = FALSE,
  refresh = 0
)
stopifnot(inherits(bayesnec_group_unequal, "bayesnecgroupfit"))
bayesnec_group_unequal$fits[[2]] <- bayesnec::bnec(
  y ~ crf(x, "ecx4param"),
  data = dat[dat$site == "b", , drop = FALSE],
  family = brms::Beta(link = "logit"),
  chains = 1,
  iter = 92,
  warmup = 60,
  seed = 125,
  open_progress = FALSE,
  refresh = 0
)
for (i in seq_along(bayesnec_group_unequal$fits)) {
  fit <- bayesnec_group_unequal$fits[[i]]
  fit$fit$fit@stanmodel <- methods::new("stanmodel")
  attr(fit$fit$fit, "CmdStanModel") <- NULL
  bayesnec_group_unequal$fits[[i]] <- fit
}
save(
  bayesnec_group_unequal,
  file = "tests/testthat/fixtures/bayesnec_group_unequal.rda",
  compress = "xz"
)
