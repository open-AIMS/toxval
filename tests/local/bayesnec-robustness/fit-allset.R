# Every equation bayesnec offers, as one model set.
source("tests/local/bayesnec-robustness/common.R")
# For a 0-1 response with x > 0, bayesnec kept 17 of the 23 equations
# on the run of 2026-10-23 described in README.md.
fit_save(
  "set_all_beta",
  bnec_q(
    formula = y ~ crf(x, model = "all"),
    data = bayesnec::nec_data,
    family = Beta,
    seed = 216
  )
)
