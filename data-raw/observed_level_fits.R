# Run from the package root with brms 2.23.0.

set.seed(198)
data <- expand.grid(
  x = c(0, 0.5, 1, 2),
  plate = factor(letters[1:4]),
  replicate = seq_len(2)
)
data$treatment <- factor(ifelse(data$plate %in% c("a", "b"), "A", "B"))
data$cell <- factor(paste(data$plate, data$x, data$replicate, sep = ":"))
offset <- c(a = -0.15, b = 0.08, c = -0.05, d = 0.12)[as.character(data$plate)]
data$y <- exp(
  2 -
    0.5 * data$x +
    ifelse(data$treatment == "B", 0.2, 0) +
    offset +
    stats::rnorm(nrow(data), sd = 0.06)
)

formulas <- list(
  brms_observed_plate = y ~ x * treatment + (1 | plate),
  brms_nested_cell = y ~ x + (1 | cell)
)
for (name in names(formulas)) {
  fit <- brms::brm(
    formulas[[name]],
    data = data,
    family = brms::brmsfamily("gaussian", link = "log"),
    chains = 2,
    iter = 150,
    warmup = 100,
    thin = 2,
    seed = 198,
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
