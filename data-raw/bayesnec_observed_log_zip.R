# Rebuild the observed-plate, transformed-grid and zero-inflated fixtures.
# Each fit is generated here with the fixed seed used for its comparison.
# Run the shell driver from the package root with the pinned bayesnec library.
# Each stage uses a fresh R process so Stan reference classes stay compact.
suppressPackageStartupMessages(library(bayesnec))
target_dir <- "tests/testthat/fixtures"

small_brms <- function(fit, kept_per_chain = 30L) {
  stan <- fit$fit
  warmup <- stan@sim$warmup2
  stan@sim$samples <- lapply(seq_along(stan@sim$samples), function(i) {
    indices <- warmup[i] + seq_len(kept_per_chain)
    lapply(stan@sim$samples[[i]], `[`, indices)
  })
  stan@sim$iter <- kept_per_chain
  stan@sim$warmup <- 0L
  stan@sim$n_save[] <- kept_per_chain
  stan@sim$warmup2[] <- 0L
  stan@sim$permutation <- lapply(stan@sim$permutation, function(value) {
    seq_len(kept_per_chain)
  })
  # The Stan reference environment retains the compiled binary after the
  # model slot is cleared, so remove it before saving the draws.
  dso <- stan@stanmodel@dso@.CXXDSOMISC
  if (exists("dso_bin", envir = dso, inherits = FALSE)) {
    rm("dso_bin", envir = dso)
  }
  stan@stanmodel <- methods::new("stanmodel")
  attr(stan, "CmdStanModel") <- NULL
  fit$fit <- stan
  fit
}

detach_fitting_formulas <- function(object, fitting_env) {
  detach <- function(formula) {
    if (
      inherits(formula, "formula") &&
        identical(environment(formula), fitting_env)
    ) {
      environment(formula) <- globalenv()
    }
    formula
  }
  if (inherits(object, "bayesnecgroupfit")) {
    object$fits <- lapply(
      object$fits,
      detach_fitting_formulas,
      fitting_env = fitting_env
    )
  } else if (inherits(object, "bayesnechurdlefit")) {
    object$growth <- detach_fitting_formulas(object$growth, fitting_env)
    object$survival <- detach_fitting_formulas(object$survival, fitting_env)
  } else if (
    inherits(object, "bayesnecjointfit") ||
      inherits(object, "bayesnecfit")
  ) {
    object$fit <- detach_fitting_formulas(object$fit, fitting_env)
  } else if (inherits(object, "brmsfit")) {
    object$formula$formula <- detach(object$formula$formula)
    if (!is.null(object$formula$pforms)) {
      object$formula$pforms <- lapply(object$formula$pforms, detach)
    }
    terms <- attr(object$data, "terms")
    if (
      inherits(terms, "formula") &&
        identical(parent.env(environment(terms)), fitting_env)
    ) {
      parent.env(environment(terms)) <- globalenv()
      attr(object$data, "terms") <- terms
    }
  }
  if (inherits(object$bayesnecformula, "formula")) {
    object$bayesnecformula <- detach(object$bayesnecformula)
  }
  if (inherits(object$formula, "formula")) {
    object$formula <- detach(object$formula)
  }
  object
}

save_small <- function(object, name) {
  if (inherits(object, "bayesnecgroupfit")) {
    object$fits <- lapply(object$fits, function(level) {
      level$fit <- small_brms(level$fit)
      level
    })
  } else if (inherits(object, "bayesnecjointfit")) {
    object$fit <- small_brms(object$fit)
  } else {
    object$growth$fit <- small_brms(object$growth$fit)
    object$survival$fit <- small_brms(object$survival$fit)
  }
  # A formula made in a fitting function can retain the whole fitted object.
  object <- detach_fitting_formulas(object, parent.frame())
  assign(name, object, envir = .GlobalEnv)
  save(
    list = name,
    file = file.path(target_dir, paste0(name, ".rda")),
    compress = "xz"
  )
  rm(list = name, envir = .GlobalEnv)
  invisible(NULL)
}

build_fit_toxicant_joint <- function() {
  suppressPackageStartupMessages(library(bayesnec))
  set.seed(554)
  d <- expand.grid(
    x = c(0.05, 0.15, 0.4, 0.8, 1.5, 3),
    plate = paste0("p", 1:3),
    replicate = 1:3
  )
  d <- d[!(d$plate == "p3" & d$x == 0.05), , drop = FALSE]
  d <- rbind(d, data.frame(x = rep(1, 3), plate = "p4", replicate = 1:3))
  gain <- c(p1 = 0.85, p2 = 1, p3 = 1.2, p4 = 1.1)
  d$y <- 3 *
    gain[as.character(d$plate)] *
    exp(-0.35 * pmax(d$x - 0.6, 0)) +
    stats::rnorm(nrow(d), 0, 0.12)
  d$plate <- as.character(d$plate)
  d <- d[d$plate != "p4", , drop = FALSE]
  d_b <- d
  d_b$y <- d_b$y * 0.7
  d$tox <- "a"
  d_b$tox <- "b"
  d$plate <- paste0("a", d$plate)
  d_b$plate <- paste0("b", d_b$plate)
  d <- rbind(d, d_b)
  d$tox <- factor(d$tox)
  grouped <- suppressWarnings(suppressMessages(bnec_group(
    y ~ crf(x, "ecx4param") + ogl(plate),
    data = d,
    group_var = "tox",
    family = "gaussian",
    iter = 300,
    warmup = 150,
    chains = 2,
    seed = 558,
    refresh = 0,
    resolution = 40
  )))
  joint <- suppressWarnings(suppressMessages(bnec_joint(
    grouped,
    formula = y ~ crf(x, "ecx4param") + ogl(gr(plate, by = tox)),
    iter = 300,
    warmup = 150,
    chains = 2,
    seed = 558,
    refresh = 0
  )))
  save_small(grouped, "bayesnec_group_plates")
  save_small(joint, "bayesnec_joint_plates")
}

build_fit_hurdle_ogl <- function() {
  suppressPackageStartupMessages(library(bayesnec))
  set.seed(554)
  d <- expand.grid(
    x = c(0.05, 0.15, 0.4, 0.8, 1.5, 3),
    plate = paste0("p", 1:3),
    replicate = 1:3
  )
  d <- d[!(d$plate == "p3" & d$x == 0.05), , drop = FALSE]
  d <- rbind(d, data.frame(x = rep(1, 3), plate = "p4", replicate = 1:3))
  gain <- c(p1 = 0.85, p2 = 1, p3 = 1.2, p4 = 1.1)
  d$y <- 3 *
    gain[as.character(d$plate)] *
    exp(-0.35 * pmax(d$x - 0.6, 0)) +
    stats::rnorm(nrow(d), 0, 0.12)
  d$plate <- as.character(d$plate)
  d$y[d$x == 3 & d$replicate <= 2] <- 0
  d$y[d$x == 1.5 & d$replicate == 1] <- 0
  fit <- suppressWarnings(suppressMessages(bnec_hurdle(
    y ~ crf(x, "ecx4param", survival = "nec3param") + pgl(plate),
    data = d,
    iter = 300,
    warmup = 150,
    chains = 2,
    seed = 555,
    refresh = 0,
    resolution = 40
  )))
  save_small(fit, "bayesnec_hurdle_plates")
}

build_fit_joint_zip <- function() {
  suppressPackageStartupMessages(library(bayesnec))
  suppressPackageStartupMessages(library(brms))
  set.seed(141)
  data <- bayesnec::nec_data
  data$y_count <- ifelse(
    stats::runif(nrow(data)) < 0.2,
    0L,
    stats::rpois(nrow(data), 30 * data$y)
  )
  data$site <- factor(rep(c("a", "b"), length.out = nrow(data)))
  g <- suppressWarnings(suppressMessages(bnec_group(
    y_count ~ crf(x, "ecx4param"),
    data = data,
    group_var = "site",
    family = zero_inflated_poisson(link = "log"),
    chains = 1,
    iter = 300,
    warmup = 150,
    seed = 141,
    refresh = 0
  )))
  j <- suppressWarnings(suppressMessages(bnec_joint(
    g,
    chains = 1,
    iter = 300,
    warmup = 150,
    seed = 142,
    refresh = 0
  )))
  save_small(j, "bayesnec_joint_zip")
}

build_fit_joint_log <- function() {
  suppressPackageStartupMessages(library(bayesnec))
  set.seed(124)
  dat <- expand.grid(
    x = c(0.05, 0.2, 0.5, 1, 2),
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
  g <- suppressWarnings(suppressMessages(bnec_group(
    y ~ crf(log(x), "ecx4param"),
    data = dat,
    group_var = "site",
    family = brms::Beta(link = "logit"),
    chains = 1,
    iter = 300,
    warmup = 150,
    seed = 124,
    refresh = 0
  )))
  j <- suppressWarnings(suppressMessages(bnec_joint(
    g,
    chains = 1,
    iter = 300,
    warmup = 150,
    seed = 125,
    refresh = 0
  )))
  save_small(g, "bayesnec_group_log")
  save_small(j, "bayesnec_joint_log")
}

build_fit_hurdle_log <- function() {
  suppressPackageStartupMessages(library(bayesnec))
  set.seed(126)
  dat <- expand.grid(x = c(0.05, 0.2, 0.5, 1, 2), replicate = seq_len(5))
  dat$y <- exp(1.7 - 0.7 * dat$x + stats::rnorm(nrow(dat), sd = 0.12))
  dat$y[dat$x >= 1 & dat$replicate >= 4] <- 0
  dat$y[dat$x == 2 & dat$replicate == 3] <- 0
  fit <- suppressWarnings(suppressMessages(bnec_hurdle(
    y ~ crf(log(x), "ecx4param"),
    data = dat,
    family_growth = brms::brmsfamily("gamma", link = "log"),
    chains = 1,
    iter = 300,
    warmup = 150,
    seed = 126,
    refresh = 0
  )))
  save_small(fit, "bayesnec_hurdle_log")
}

stage <- commandArgs(trailingOnly = TRUE)
stages <- c(
  "toxicant_joint",
  "hurdle_ogl",
  "joint_zip",
  "joint_log",
  "hurdle_log"
)
if (length(stage) != 1L || !stage %in% stages) {
  stop("Supply one fitting stage through build_bayesnec_observed_log_zip.sh.")
}
switch(
  stage,
  toxicant_joint = build_fit_toxicant_joint(),
  hurdle_ogl = build_fit_hurdle_ogl(),
  joint_zip = build_fit_joint_zip(),
  joint_log = build_fit_joint_log(),
  hurdle_log = build_fit_hurdle_log()
)
