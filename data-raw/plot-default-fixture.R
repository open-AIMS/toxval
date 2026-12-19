# Capture default plot builds from the predev plotting method at 26ac068.
# Run from the package root.
set.seed(130)
devtools::load_all(".", quiet = TRUE)
old_file <- tempfile(fileext = ".R")
status <- system2(
  "git",
  c("show", "26ac068:R/plot-toxval-pred.R"),
  stdout = old_file
)
if (status != 0L) {
  stop("Cannot read the predev plotting method at 26ac068.")
}
old <- new.env(parent = asNamespace("toxval"))
sys.source(old_file, envir = old)

grid <- 0:3
curve <- rbind(10 - grid, 11 - grid)
make_case <- function(kind) {
  keys <- switch(
    kind,
    single = data.frame(row.names = 1L),
    grouped = data.frame(group = factor(c("A", "B"))),
    multi = data.frame(response = factor(c("growth", "survival")))
  )
  meta <- list(
    source_class = "example",
    x_var = "x",
    group_var = if (kind == "grouped") "site" else NULL,
    multi_var = if (kind == "multi") c("growth", "survival") else NULL,
    resolution = length(grid),
    x_range = range(grid),
    x_control = 0,
    family = "gaussian",
    realisation = "draws",
    n_realisation = 2L,
    seed = NULL
  )
  pred <- new_toxval_pred(rep(list(curve), nrow(keys)), keys, grid, meta)
  estimate <- data.frame(
    metric = "nsec",
    direction = "decreasing",
    estimate = 1,
    conf.low = 0.5,
    conf.high = 1.5,
    reference = 9.5
  )
  if (kind == "grouped") {
    estimate$group <- "A"
  }
  if (kind == "multi") {
    estimate$response <- "growth"
  }
  est <- new_toxval(estimate, pred$meta)
  obs <- data.frame(x = c(0, 1), y = c(10, 9))
  if (kind == "grouped") {
    obs$group <- c("A", "B")
  }
  if (kind == "multi") {
    obs$response <- c("growth", "survival")
  }
  list(pred = pred, est = est, obs = obs)
}
normalise <- function(p) {
  built <- ggplot2::ggplot_build(p)
  list(
    data = built$data,
    panel = lapply(built$layout$panel_params, function(panel) {
      list(
        x_breaks = panel$x$breaks,
        x_labels = panel$x$get_labels(),
        y_breaks = panel$y$breaks,
        y_labels = panel$y$get_labels()
      )
    })
  )
}
normalise_base <- function(recorded, margins) {
  calls <- as.list(unclass(recorded)[[1L]])
  selected <- c(
    "C_axis",
    "C_plot_window",
    "C_title",
    "C_plotXY",
    "C_polygon",
    "C_rect",
    "C_abline",
    "C_segments",
    "C_text"
  )
  calls <- Filter(function(call) call[[2L]][[1L]]$name %in% selected, calls)
  drawing <- stats::setNames(
    lapply(calls, function(call) {
      args <- as.list(call[[2L]])[-1L]
      if (call[[2L]][[1L]]$name == "C_plotXY") {
        args[[1L]][c("xlab", "ylab")] <- NULL
      }
      args
    }),
    vapply(calls, function(call) call[[2L]][[1L]]$name, character(1))
  )
  list(calls = drawing, margins = margins)
}
fixture <- list(ggplot = list(), base = list())
for (kind in c("single", "grouped", "multi")) {
  case <- make_case(kind)
  for (marked in c(FALSE, TRUE)) {
    key <- paste(kind, marked, sep = "-")
    fixture$ggplot[[key]] <- normalise(old$autoplot.toxval_pred(
      case$pred,
      estimates = if (marked) case$est else NULL,
      data = case$obs
    ))
    grDevices::pdf(tempfile(fileext = ".pdf"))
    grDevices::dev.control(displaylist = "enable")
    old$plot.toxval_pred(
      case$pred,
      estimates = if (marked) case$est else NULL,
      data = case$obs
    )
    fixture$base[[key]] <- normalise_base(
      grDevices::recordPlot(),
      graphics::par(c("mar", "oma", "plt"))
    )
    grDevices::dev.off()
  }
}
attr(fixture, "source") <- "predev 26ac068"
attr(fixture, "ggplot2") <- as.character(utils::packageVersion("ggplot2"))
attr(fixture, "R") <- as.character(getRversion())
saveRDS(fixture, "tests/testthat/fixtures/plot-default-build.rds")
