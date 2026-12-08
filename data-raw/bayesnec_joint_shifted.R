set.seed(125)

load("tests/testthat/fixtures/bayesnec_group_unequal.rda")
bayesnec_joint_shifted <- bayesnec::bnec_joint(
  bayesnec_group_unequal,
  chains = 1,
  iter = 100,
  warmup = 60,
  seed = 125,
  open_progress = FALSE,
  refresh = 0
)
stopifnot(inherits(bayesnec_joint_shifted, "bayesnecjointfit"))
bayesnec_joint_shifted$fit$fit@stanmodel <- methods::new("stanmodel")
attr(bayesnec_joint_shifted$fit$fit, "CmdStanModel") <- NULL
save(
  bayesnec_joint_shifted,
  file = "tests/testthat/fixtures/bayesnec_joint_shifted.rda",
  compress = "xz"
)
