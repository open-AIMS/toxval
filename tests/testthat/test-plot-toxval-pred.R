plot_pred <- function(kind = "single", extended = FALSE) {
  x <- 0:3
  curve <- rbind(10 - x, 11 - x)
  keys <- switch(
    kind,
    single = data.frame(row.names = 1L),
    grouped = data.frame(group = factor(c("A", "B"))),
    multi = data.frame(response = factor(c("growth", "survival")))
  )
  pred <- compute_pred(
    rep(list(curve), nrow(keys)),
    x,
    keys,
    group_var = if (kind == "grouped") "site" else NULL,
    multi_var = if (kind == "multi") c("growth", "survival") else NULL
  )
  if (extended) {
    pred$meta$x_original_range <- c(0, 2)
    pred$meta$x_original_resolution <- 3L
  }
  pred
}

plot_estimate <- function(pred, pooled = FALSE, censored = FALSE) {
  d <- data.frame(
    metric = "nsec",
    direction = "decreasing",
    estimate = 1,
    conf.low = 0.5,
    conf.high = if (censored) 3 else 1.5,
    reference = 9.5,
    censored = if (censored) 0.3 else 0,
    pool = if (pooled) "mixture" else "none"
  )
  if ("group" %in% names(pred$keys)) {
    d$group <- if (pooled) "pooled" else "A"
  }
  if ("response" %in% names(pred$keys)) {
    d$response <- "growth"
  }
  new_toxval(d, pred$meta)
}

record_base_plot <- function(pred, estimates = NULL, ...) {
  withr::local_pdf(tempfile(fileext = ".pdf"))
  grDevices::dev.control(displaylist = "enable")
  before <- graphics::par(c("mfrow", "mar", "oma"))
  result <- withVisible(plot(pred, estimates = estimates, ...))
  after <- graphics::par(c("mfrow", "mar", "oma"))
  list(
    result = result,
    plot = grDevices::recordPlot(),
    before = before,
    after = after,
    margins = graphics::par(c("mar", "oma", "plt"))
  )
}

base_plot_calls <- function(recorded) {
  calls <- as.list(unclass(recorded)[[1L]])
  names(calls) <- vapply(
    calls,
    function(call) call[[2L]][[1L]]$name,
    character(1)
  )
  calls
}

base_default_calls <- function(recorded, margins = NULL) {
  calls <- base_plot_calls(recorded)
  selected <- names(calls) %in%
    c(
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
  drawing <- lapply(calls[selected], function(call) {
    args <- as.list(call[[2L]])[-1L]
    if (call[[2L]][[1L]]$name == "C_plotXY") {
      args[[1L]][c("xlab", "ylab")] <- NULL
    }
    args
  })
  list(calls = drawing, margins = margins)
}

test_that("default plots match the predev drawing fixture", {
  skip_if_not_installed("ggplot2")
  fixture <- readRDS(test_path("fixtures", "plot-default-build.rds"))
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    obs <- if (kind == "single") {
      data.frame(x = c(0, 1), y = c(10, 9))
    } else if (kind == "grouped") {
      data.frame(x = c(0, 1), y = c(10, 9), group = c("A", "B"))
    } else {
      data.frame(x = c(0, 1), y = c(10, 9), response = c("growth", "survival"))
    }
    for (marked in c(FALSE, TRUE)) {
      key <- paste(kind, marked, sep = "-")
      est <- if (marked) plot_estimate(pred) else NULL
      if (identical(as.character(getRversion()), attr(fixture, "R"))) {
        base <- record_base_plot(pred, estimates = est, data = obs)
        actual_base <- base_default_calls(base$plot, base$margins)
        expect_equal(actual_base, fixture$base[[key]])
      }
      if (
        identical(
          as.character(utils::packageVersion("ggplot2")),
          attr(fixture, "ggplot2")
        )
      ) {
        p <- ggplot2::autoplot(pred, estimates = est, data = obs)
        built <- ggplot2::ggplot_build(p)
        actual <- list(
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
        expect_equal(actual, fixture$ggplot[[key]])
      }
    }
  }
})

test_that("the base fixture records margins, titles and plot limits", {
  fixture <- readRDS(test_path("fixtures", "plot-default-build.rds"))
  expect_type(attr(fixture, "R"), "character")
  if (!identical(attr(fixture, "R"), as.character(getRversion()))) {
    skip("The base fixture was recorded with a different R version.")
  }
  base <- fixture$base[["single-FALSE"]]
  expect_true(all(c("C_plot_window", "C_title") %in% names(base$calls)))
  expect_named(base$margins, c("mar", "oma", "plt"))
  pred <- plot_pred()
  obs <- data.frame(x = c(0, 1), y = c(10, 9))
  title <- record_base_plot(pred, data = obs, main = "Changed title")
  limits <- record_base_plot(pred, data = obs, xlim = c(0, 2))
  expect_false(isTRUE(all.equal(
    base_default_calls(title$plot, title$margins),
    base
  )))
  expect_false(isTRUE(all.equal(
    base_default_calls(limits$plot, limits$margins),
    base
  )))
  withr::local_pdf(tempfile(fileext = ".pdf"))
  grDevices::dev.control(displaylist = "enable")
  graphics::par(mar = c(6, 5, 4, 2))
  plot(pred, data = obs)
  changed_margins <- base_default_calls(
    grDevices::recordPlot(),
    graphics::par(c("mar", "oma", "plt"))
  )
  expect_false(isTRUE(all.equal(changed_margins, base)))
})

test_that("explicit new defaults leave plot data and layers unchanged", {
  skip_if_not_installed("ggplot2")
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    est <- plot_estimate(pred)
    obs <- if (kind == "single") {
      data.frame(x = c(0, 1), y = c(10, 9))
    } else if (kind == "grouped") {
      data.frame(x = c(0, 1), y = c(10, 9), group = c("A", "B"))
    } else {
      data.frame(x = c(0, 1), y = c(10, 9), response = c("growth", "survival"))
    }
    plain <- ggplot2::autoplot(pred, estimates = est, data = obs)
    explicit <- ggplot2::autoplot(
      pred,
      estimates = est,
      data = obs,
      realisations = integer(),
      reference_labels = FALSE,
      control_position = NULL
    )
    expect_identical(explicit$data, plain$data)
    expect_identical(
      lapply(explicit$layers, `[[`, "data"),
      lapply(plain$layers, `[[`, "data")
    )
    expect_identical(
      vapply(
        explicit$layers,
        function(layer) class(layer$geom)[1],
        character(1)
      ),
      vapply(plain$layers, function(layer) class(layer$geom)[1], character(1))
    )
    expect_equal(
      base_default_calls(record_base_plot(pred, est, data = obs)$plot),
      base_default_calls(
        record_base_plot(
          pred,
          est,
          data = obs,
          realisations = integer(),
          reference_labels = FALSE,
          control_position = NULL
        )$plot
      )
    )
  }
})

test_that("selected realisations use the same rows in every panel", {
  skip_if_not_installed("ggplot2")
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    pred$curves[[1]][2, ] <- c(13, 12, 11, 10)
    p <- ggplot2::autoplot(pred, realisations = c(2L, 1L))
    draws <- Filter(
      function(layer) {
        identical(layer$geom, ggplot2::GeomLine) &&
          !is.null(layer$mapping$group)
      },
      p$layers
    )
    expect_length(draws, 1)
    expect_equal(
      draws[[1]]$data$realisation,
      rep(rep(c(2L, 1L), each = 4L), nrow(pred$keys))
    )
    expect_equal(draws[[1]]$data$y[1:4], pred$curves[[1]][2, ])
    expect_setequal(
      as.character(draws[[1]]$data$panel),
      as.character(p$data$panel)
    )
    expect_identical(draws[[1]]$aes_params$alpha, 0.5)
    order <- vapply(
      p$layers,
      function(layer) class(layer$geom)[1],
      character(1)
    )
    expect_lt(match("GeomRibbon", order), match("GeomLine", order))
    expect_s3_class(
      record_base_plot(pred, realisations = 1:2)$plot,
      "recordedplot"
    )
    calls <- names(base_plot_calls(
      record_base_plot(pred, realisations = 1:2)$plot
    ))
    expect_equal(
      sum(calls == "C_plotXY"),
      sum(names(base_plot_calls(record_base_plot(pred)$plot)) == "C_plotXY") +
        2L * nrow(pred$keys)
    )
  }
})

test_that("automatic base limits include the selected part of a realisation", {
  pred <- compute_pred(list(rbind(matrix(10, 99, 4), c(500, 100:102))), 0:3)
  withr::local_pdf(tempfile(fileext = ".pdf"))
  plot(pred, realisations = 100L)
  expect_gte(graphics::par("usr")[4], 500)
  plot(pred, realisations = 100L, log = "x", control_position = 0.1)
  expect_gte(graphics::par("usr")[4], 102)
  expect_lt(graphics::par("usr")[4], 500)
  plot(pred, realisations = 100L, ylim = c(8, 12))
  expect_lt(graphics::par("usr")[4], 100)
})

test_that("log response limits exclude nonpositive values from selected rows", {
  pred <- compute_pred(
    list(rbind(matrix(10, 99, 4), c(500, 100, -1, 102))),
    0:3
  )
  withr::local_pdf(tempfile(fileext = ".pdf"))
  plot(pred, realisations = 100L, log = "xy", control_position = 0.1)
  limits <- 10^graphics::par("usr")[3:4]
  expect_gt(limits[1], 1)
  expect_gte(limits[2], 102)
  pred$curves[[1]][] <- -1
  expect_error(plot(pred, log = "y"), "positive response")
})

test_that("interval bands span a logarithmic response axis", {
  pred <- plot_pred()
  withr::local_pdf(tempfile(fileext = ".pdf"))
  grDevices::dev.control(displaylist = "enable")
  plot(
    pred,
    plot_estimate(pred),
    log = "xy",
    control_position = 0.1,
    legend = "none"
  )
  calls <- base_plot_calls(grDevices::recordPlot())
  rect <- calls[["C_rect"]][[2L]]
  expect_equal(c(rect[[3L]], rect[[5L]]), 10^graphics::par("usr")[3:4])
})

test_that("reference labels follow visible NSEC references", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped")
  est <- plot_estimate(pred, pooled = TRUE)
  p <- ggplot2::autoplot(pred, estimates = est, reference_labels = TRUE)
  labels <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomText),
    p$layers
  )
  expect_length(labels, 2L)
  expect_equal(
    unname(vapply(
      labels,
      function(layer) layer$aes_params$label,
      character(1)
    )),
    rep("NSEC decreasing: 9.50", 2L)
  )
  expect_setequal(
    vapply(
      labels,
      function(layer) as.character(layer$data$panel),
      character(1)
    ),
    c("A", "B")
  )
  expect_length(
    Filter(
      function(layer) identical(layer$geom, ggplot2::GeomText),
      ggplot2::autoplot(
        pred,
        estimates = est,
        reference = "none",
        reference_labels = TRUE
      )$layers
    ),
    0L
  )
  expect_length(
    Filter(
      function(layer) identical(layer$geom, ggplot2::GeomText),
      ggplot2::autoplot(pred, reference_labels = TRUE)$layers
    ),
    0L
  )
  expect_s3_class(
    record_base_plot(pred, est, reference_labels = TRUE)$plot,
    "recordedplot"
  )
  expect_identical(
    names(base_plot_calls(record_base_plot(pred)$plot)),
    names(base_plot_calls(record_base_plot(pred, reference_labels = TRUE)$plot))
  )
  expect_identical(
    names(base_plot_calls(
      record_base_plot(pred, est, reference = "none")$plot
    )),
    names(base_plot_calls(
      record_base_plot(
        pred,
        est,
        reference = "none",
        reference_labels = TRUE
      )$plot
    ))
  )
  expect_equal(
    ggplot2::ggplot_build(ggplot2::autoplot(
      pred,
      reference_labels = TRUE
    ))$data,
    ggplot2::ggplot_build(ggplot2::autoplot(pred))$data
  )
})

test_that("the zero control is displayed at a labelled position on a log axis", {
  skip_if_not_installed("ggplot2")
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    obs <- if (kind == "single") {
      data.frame(x = c(0, 1), y = c(10, 9))
    } else if (kind == "grouped") {
      data.frame(x = c(0, 1), y = c(10, 9), group = c("A", "B"))
    } else {
      data.frame(x = c(0, 1), y = c(10, 9), response = c("growth", "survival"))
    }
    p <- ggplot2::autoplot(pred, data = obs, control_position = 0.5)
    expect_equal(min(p$data$x), 1)
    expect_equal(pred$x_vec[1], 0)
    points <- Filter(
      function(layer) identical(layer$geom, ggplot2::GeomPoint),
      p$layers
    )
    expect_equal(points[[1]]$data$x, c(0.5, 1))
    scale <- p$scales$get_scales("x")
    expect_s3_class(scale$trans, "transform")
    expect_equal(scale$labels(c(0.5, 1)), c("0", "1"))
    expect_true(0.5 %in% scale$breaks(c(0.5, 3)))
    expect_s3_class(
      record_base_plot(
        pred,
        data = obs,
        control_position = 0.5,
        log = "x"
      )$plot,
      "recordedplot"
    )
  }
  pred <- plot_pred()
  p <- ggplot2::autoplot(
    pred,
    control_position = 0.5,
    realisations = 1L,
    x_breaks = c(0, 1, 2, 3)
  )
  draws <- Filter(
    function(layer) {
      identical(layer$geom, ggplot2::GeomLine) &&
        !is.null(layer$mapping$group)
    },
    p$layers
  )
  expect_equal(draws[[1]]$data$x, 1:3)
  expect_equal(p$scales$get_scales("x")$breaks(c(0.5, 3)), c(0.5, 1, 2, 3))
})

test_that("new plot arguments reject invalid values", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  bad_rows <- list(0, 3, 1.5, NA_real_, Inf, "1")
  for (rows in bad_rows) {
    expect_error(
      record_base_plot(pred, realisations = rows),
      "realisations.*whole row numbers"
    )
    expect_error(
      ggplot2::autoplot(pred, realisations = rows),
      "realisations.*whole row numbers"
    )
  }
  for (value in list(NA, 1, c(TRUE, FALSE))) {
    expect_error(
      record_base_plot(pred, reference_labels = value),
      "reference_labels.*TRUE or FALSE"
    )
    expect_error(
      ggplot2::autoplot(pred, reference_labels = value),
      "reference_labels.*TRUE or FALSE"
    )
  }
  expect_error(
    record_base_plot(pred, control_position = 0.5),
    "logarithmic x axis"
  )
  for (value in list(0, -1, NA_real_, Inf, c(0.2, 0.4))) {
    expect_error(
      record_base_plot(pred, control_position = value, log = "x"),
      "finite positive"
    )
    expect_error(
      ggplot2::autoplot(pred, control_position = value),
      "finite positive"
    )
  }
  for (value in c(3, 4)) {
    expect_error(
      record_base_plot(pred, control_position = value, log = "x"),
      "highest displayed grid"
    )
    expect_error(
      ggplot2::autoplot(pred, control_position = value),
      "highest displayed grid"
    )
  }
  pred$meta$x_control <- 1
  pred$x_vec <- 1:4
  expect_error(
    record_base_plot(pred, control_position = 0.5, log = "x"),
    "control at zero"
  )
  expect_error(
    ggplot2::autoplot(pred, control_position = 0.5),
    "control at zero"
  )
})

test_that("log control breaks survive transformation and omit coincident ticks", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  for (position in c(0.005, 0.04, 0.105, 0.3)) {
    p <- ggplot2::autoplot(
      pred,
      control_position = position
    )
    built <- ggplot2::ggplot_build(p)
    expect_length(
      Filter(
        function(layer) {
          identical(layer$geom, ggplot2::GeomText)
        },
        p$layers
      ),
      1L
    )
    axis <- built$layout$panel_params[[1L]]$x
    labels <- axis$get_labels()
    expect_equal(sum(labels == "0", na.rm = TRUE), 1L)
    expect_equal(
      10^axis$breaks[which(labels == "0")],
      position,
      tolerance = 1e-10
    )
    active <- axis$breaks[which(
      is.finite(axis$breaks) &
        !is.na(labels) &
        labels != "0"
    )]
    expect_true(all(diff(sort(active)) > 1e-8))
    expect_false(any(
      10^active > position &
        10^active <= position * (max(pred$x_vec) / position)^0.08
    ))
    expect_length(axis$minor_breaks, 0L)
  }
  for (position in c(0.04, 0.105)) {
    calls <- base_plot_calls(
      record_base_plot(pred, control_position = position, log = "x")$plot
    )
    axis <- calls[[tail(which(names(calls) == "C_axis"), 1L)]][[2L]]
    expect_equal(sum(axis[[4L]] == "0"), 1L)
    expect_false(any(
      axis[[3L]] > position &
        axis[[3L]] <= position * (max(pred$x_vec) / position)^0.08
    ))
    expect_equal(sum(names(calls) == "C_segments"), 3L)
  }
})

test_that("a dense zero grid draws after a break without altering the grid", {
  skip_if_not_installed("ggplot2")
  grid <- seq(0, 30, length.out = 500)
  pred <- compute_pred(list(rbind(10 - grid / 10, 11 - grid / 10)), grid)
  obs <- data.frame(x = c(0, 0.94, 2), y = c(10, 9.8, 9.5))
  est <- plot_estimate(pred)
  est$estimate <- 1
  est$conf.low <- 0.6
  est$conf.high <- 1.4
  p <- ggplot2::autoplot(
    pred,
    estimates = est,
    data = obs,
    control_position = 0.4,
    realisations = 1:2
  )
  gap_end <- 0.4 * (30 / 0.4)^0.08
  expect_gt(min(p$data$x), gap_end)
  expect_lt(min(p$data$x), 0.62)
  expect_equal(pred$x_vec[1:2], grid[1:2])
  point <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomPoint),
    p$layers
  )[[1L]]
  expect_equal(point$data$x[1L], 0.4)
  expect_silent(ggplot2::ggplot_build(p))
  calls <- base_plot_calls(
    record_base_plot(
      pred,
      est,
      data = obs,
      control_position = 0.4,
      realisations = 1:2,
      log = "x"
    )$plot
  )
  expect_equal(sum(names(calls) == "C_segments"), 4L)
})

test_that("the break leaves enough grid values to draw requested lines", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  expect_error(
    record_base_plot(pred, control_position = 1.9, log = "x"),
    "at least two grid values"
  )
  expect_error(
    ggplot2::autoplot(
      pred,
      control_position = 1.9,
      curve = "none",
      realisations = 1L
    ),
    "at least two grid values"
  )
  p <- ggplot2::autoplot(
    pred,
    control_position = 1.9,
    curve = "none",
    data = data.frame(x = c(0, 3), y = c(10, 7))
  )
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("the common break retains a curve in panels with shorter grids", {
  skip_if_not_installed("ggplot2")
  first <- 0:3
  second <- c(0, 0.5, 1, 1.5)
  pred <- new_toxval_pred(
    curves = list(
      rbind(10 - first, 11 - first),
      rbind(10 - second, 11 - second)
    ),
    keys = data.frame(group = factor(c("A", "B"))),
    x_vec = list(first, second),
    meta = list(
      source_class = "example",
      x_var = "x",
      group_var = "site",
      multi_var = NULL,
      resolution = c(4L, 4L),
      x_range = list(range(first), range(second)),
      x_control = c(0, 0),
      family = "gaussian",
      realisation = "draws",
      n_realisation = 2L,
      seed = NULL
    )
  )
  p <- ggplot2::autoplot(pred, control_position = 0.4)
  expect_equal(min(p$data$x[p$data$panel == "B"]), 0.5)
  expect_s3_class(
    record_base_plot(pred, control_position = 0.4, log = "x")$plot,
    "recordedplot"
  )
})

test_that("positive observations and marks cannot precede the control tick", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  est <- plot_estimate(pred)
  cases <- list(
    list(
      data = data.frame(x = c(0, 0.2, 1), y = c(10, 9, 8)),
      estimates = NULL,
      value = "0.2"
    ),
    list(data = NULL, estimates = within(est, estimate <- 0.3), value = "0.3"),
    list(data = NULL, estimates = within(est, conf.low <- 0.3), value = "0.3")
  )
  for (case in cases) {
    expect_error(
      ggplot2::autoplot(
        pred,
        estimates = case$estimates,
        data = case$data,
        control_position = 0.5
      ),
      paste0(
        "lowest positive.*",
        case$value,
        ".*0.5|0.5.*lowest positive.*",
        case$value
      )
    )
    expect_error(
      record_base_plot(
        pred,
        estimates = case$estimates,
        data = case$data,
        control_position = 0.5,
        log = "x"
      ),
      paste0("0.5.*lowest positive.*", case$value)
    )
  }
})

test_that("zero estimates and interval limits use the control position", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  est <- plot_estimate(pred)
  est$estimate <- 0
  est$conf.low <- 0
  est$conf.high <- 1.5
  p <- ggplot2::autoplot(pred, estimates = est, control_position = 0.4)
  expect_silent(ggplot2::ggplot_build(p))
  rect <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomRect),
    p$layers
  )[[1L]]
  line <- Filter(
    function(layer) {
      identical(layer$geom, ggplot2::GeomVline) &&
        is.null(layer$aes_params$linetype)
    },
    p$layers
  )[[1L]]
  expect_equal(rect$data$conf.low, 0.4)
  expect_equal(line$data$estimate, 0.4)
  expect_equal(est$estimate, 0)
  calls <- base_plot_calls(
    record_base_plot(pred, est, control_position = 0.4, log = "x")$plot
  )
  expect_true("C_rect" %in% names(calls))
})

test_that("zero x limits and transformations receive clear control handling", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  p <- ggplot2::autoplot(pred, control_position = 0.4, xlim = c(0, 3))
  expect_silent(ggplot2::ggplot_build(p))
  expect_equal(p$coordinates$limits$x, c(0.4, 3))
  p <- ggplot2::autoplot(pred, control_position = 0.4, xlim = c(NA, 2))
  expect_silent(ggplot2::ggplot_build(p))
  expect_equal(p$coordinates$limits$x, c(0.4, 2))
  expect_s3_class(
    record_base_plot(
      pred,
      control_position = 0.4,
      xlim = c(0, 3),
      log = "x"
    )$plot,
    "recordedplot"
  )
  shifted <- function(x) x + 1
  expect_error(
    ggplot2::autoplot(pred, control_position = 0.4, xform = shifted),
    "xform.*preserve zero"
  )
  expect_error(
    record_base_plot(pred, control_position = 0.4, xform = shifted, log = "x"),
    "xform.*preserve zero"
  )
})

test_that("realisations accept NULL and state the available row count", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  expect_equal(
    names(base_plot_calls(record_base_plot(pred, realisations = NULL)$plot)),
    names(base_plot_calls(record_base_plot(pred)$plot))
  )
  expect_equal(
    length(ggplot2::autoplot(pred, realisations = NULL)$layers),
    length(ggplot2::autoplot(pred)$layers)
  )
  expect_error(ggplot2::autoplot(pred, realisations = 3), "1 to 2")
  expect_error(record_base_plot(pred, realisations = 3), "1 to 2")
})

test_that("reference text preserves precision and identifies pooled rows", {
  skip_if_not_installed("ggplot2")
  expect_equal(
    plot_reference_label(data.frame(
      label = "NSEC decreasing",
      reference = 10.98
    )),
    "NSEC decreasing: 11.0"
  )
  expect_equal(
    plot_reference_label(data.frame(
      label = "NSEC decreasing",
      reference = 1e-12
    )),
    "NSEC decreasing: 1.00e-12"
  )
  expect_equal(
    vapply(c(100, 999.6, 1234.5, 99999), plot_reference_value, character(1)),
    c("100", "1000", "1230", "1.00e+05")
  )
  pred <- plot_pred("grouped")
  d <- as.data.frame(plot_estimate(pred))[rep(1L, 2L), ]
  d$group <- c("A", "pooled")
  d$pool <- c("none", "mixture")
  d$reference <- c(9.5, 9.8)
  est <- new_toxval(d, pred$meta)
  p <- ggplot2::autoplot(pred, estimates = est, reference_labels = TRUE)
  text <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomText),
    p$layers
  )
  labels <- vapply(text, function(layer) layer$aes_params$label, character(1))
  expect_true("NSEC decreasing: 9.50" %in% labels)
  expect_true("NSEC decreasing (pooled): 9.80" %in% labels)
  expect_equal(p$scales$get_scales("colour")$breaks, "NSEC decreasing")
  calls <- base_plot_calls(
    record_base_plot(pred, est, reference_labels = TRUE)$plot
  )
  text <- vapply(
    calls[names(calls) == "C_text"],
    function(call) as.character(as.list(call[[2L]])[[3L]]),
    character(1)
  )
  expect_true("NSEC decreasing (pooled): 9.80" %in% text)
  expect_true("NSEC decreasing" %in% text)
  expect_false("NSEC decreasing (pooled)" %in% text)
  single <- plot_pred()
  top <- plot_estimate(single)
  top$reference <- max(single$curves[[1]])
  labelled <- ggplot2::autoplot(
    single,
    estimates = top,
    reference_labels = TRUE
  )
  panel <- ggplot2::ggplot_build(labelled)$layout$panel_params[[1L]]
  expect_gt(panel$y.range[2] - top$reference, 0.1 * diff(panel$y.range))
  withr::local_pdf(tempfile(fileext = ".pdf"))
  grDevices::dev.control(displaylist = "enable")
  plot(single, estimates = top, reference_labels = TRUE, legend = "none")
  expect_gt(graphics::par("usr")[4L], top$reference)
  calls <- base_plot_calls(grDevices::recordPlot())
  expect_true("C_text" %in% names(calls))
})

test_that("equal pooled and group references share a label in their panel", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped")
  est <- list(plot_estimate(pred, pooled = TRUE), plot_estimate(pred))
  p <- ggplot2::autoplot(pred, estimates = est, reference_labels = TRUE)
  text <- Filter(function(layer) inherits(layer$geom, "GeomText"), p$layers)
  expected <- c(
    "NSEC decreasing (group and pooled): 9.50",
    "NSEC decreasing (pooled): 9.50"
  )
  expect_equal(
    unname(vapply(text, function(layer) layer$aes_params$label, character(1))),
    expected
  )
  calls <- base_plot_calls(
    record_base_plot(pred, est, reference_labels = TRUE, legend = "none")$plot
  )
  labels <- vapply(
    calls[names(calls) == "C_text"],
    function(call) as.character(call[[2L]][[3L]]),
    character(1)
  )
  expect_equal(unname(labels), expected)
  withr::local_pdf(tempfile(fileext = ".pdf"), width = 7, height = 7)
  graphics::par(mfrow = c(1, 2))
  cex <- calls[["C_text"]][[2L]][[8L]]
  expect_lt(
    graphics::strwidth(expected[1], units = "inches", cex = cex),
    graphics::par("pin")[1L]
  )
  expect_equal(p$scales$get_scales("colour")$breaks, "NSEC decreasing")
})

test_that("the axis break stops before observations and requested ticks", {
  skip_if_not_installed("ggplot2")
  grid <- seq(0, 30, length.out = 500)
  pred <- compute_pred(list(rbind(10 - grid / 10, 11 - grid / 10)), grid)
  obs <- data.frame(x = c(0, 0.94, 1.88), y = c(10, 9.8, 9.5))
  ticks <- c(0.94, 1.88, 3.75, 7.5, 15, 30)
  prepared <- prepare_toxval_plot(
    pred,
    NULL,
    obs,
    identity,
    c(0.5, 0.025, 0.975)
  )
  expect_error(plot_control_layout(prepared, 0.8, ticks), "0.8.*8%.*0.94")
  expect_error(
    ggplot2::autoplot(
      pred,
      data = obs,
      control_position = 0.8,
      x_breaks = ticks
    ),
    "0.8.*8%.*0.94"
  )
  expect_error(
    record_base_plot(
      pred,
      data = obs,
      control_position = 0.8,
      x_breaks = ticks,
      log = "x"
    ),
    "0.8.*8%.*0.94"
  )
  control <- plot_control_layout(prepared, 0.4, ticks)
  expect_lt(control$gap_end, 0.94)
  p <- ggplot2::autoplot(
    pred,
    data = obs,
    control_position = 0.4,
    x_breaks = ticks
  )
  axis <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x
  expect_true("0.94" %in% axis$get_labels())
  calls <- base_plot_calls(
    record_base_plot(
      pred,
      data = obs,
      control_position = 0.4,
      x_breaks = ticks,
      log = "x"
    )$plot
  )
  axis <- calls[[tail(which(names(calls) == "C_axis"), 1L)]][[2L]]
  expect_true(0.94 %in% axis[[3L]])
  close_obs <- data.frame(x = c(0, 0.45), y = c(10, 9))
  expect_error(
    ggplot2::autoplot(plot_pred(), data = close_obs, control_position = 0.4),
    "0.4.*0.45"
  )
  expect_error(
    record_base_plot(
      plot_pred(),
      data = close_obs,
      control_position = 0.4,
      log = "x"
    ),
    "0.4.*0.45"
  )
  est <- plot_estimate(plot_pred())
  est$estimate <- 0.45
  expect_error(
    ggplot2::autoplot(plot_pred(), estimates = est, control_position = 0.4),
    "0.4.*0.45"
  )
})

test_that("the log axis break respects the tested range of an extended prediction", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred(extended = TRUE)
  pred$x_vec <- c(0, 0.42, 1, 3)
  pred$meta$x_original_range <- c(0, 0.42)
  pred$meta$x_original_resolution <- 2L
  expect_error(ggplot2::autoplot(pred, control_position = 0.5), "0.420")
  expect_error(
    record_base_plot(pred, control_position = 0.4, log = "x"),
    "0.420"
  )
  p <- ggplot2::autoplot(pred, control_position = 0.34)
  expect_equal(min(p$data$x), 0.42)
})

test_that("a hidden curve retains the log grid and invalid coordinates fail early", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  p <- ggplot2::autoplot(
    pred,
    control_position = 0.4,
    curve = "none",
    data = data.frame(x = 0, y = 10)
  )
  panel <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]
  expect_gte(10^panel$x.range[2L], 3)
  expect_error(
    ggplot2::autoplot(pred, control_position = 0.4, xlim = c(-1, 3)),
    "xlim.*positive"
  )
  expect_error(
    record_base_plot(
      pred,
      control_position = 0.4,
      log = "x",
      data = data.frame(x = -1, y = 10)
    ),
    "non-negative"
  )
  expect_error(
    ggplot2::autoplot(pred, control_position = 0.4, xform = function(x) {
      replace(x, 1, NA_real_)
    }),
    "xform.*finite"
  )
})

test_that("control scale training leaves free response ranges independent", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("multi")
  pred$curves[[1L]] <- pred$curves[[1L]] + 90
  pred$curves[[2L]] <- pred$curves[[2L]] / 20
  p <- ggplot2::autoplot(pred, control_position = 0.4)
  built <- ggplot2::ggplot_build(p)
  ranges <- lapply(built$layout$panel_params, function(panel) panel$y.range)
  expect_gt(min(ranges[[1L]]), 90)
  expect_lt(max(ranges[[2L]]), 2)
  blank <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomBlank),
    p$layers
  )
  expect_length(blank, 1L)
  expect_false("y" %in% names(blank[[1L]]$data))
})

test_that("the break stays within base limits and spans each shared axis", {
  pred <- plot_pred()
  for (limits in list(c(0.6, 3), c(0.45, 3))) {
    calls <- base_plot_calls(
      record_base_plot(
        pred,
        control_position = 0.4,
        xlim = limits,
        log = "x"
      )$plot
    )
    expect_equal(sum(names(calls) == "C_segments"), 0L)
  }
  calls <- base_plot_calls(
    record_base_plot(
      pred,
      control_position = 0.4,
      xlim = c(0.4, 3),
      log = "x"
    )$plot
  )
  expect_equal(sum(names(calls) == "C_segments"), 3L)
  for (call in calls[names(calls) == "C_segments"]) {
    expect_identical(as.list(call[[2L]])$xpd, TRUE)
  }
  short <- plot_pred("grouped")
  short$curves[[2L]] <- short$curves[[2L]][, 1:4]
  short$x_vec <- list(0:3, c(0, 0.5, 1, 1.5))
  prepared <- prepare_toxval_plot(
    short,
    NULL,
    NULL,
    identity,
    c(0.5, 0.025, 0.975)
  )
  control <- plot_control_layout(prepared, 0.3)
  expect_gt(log(control$gap_end / 0.3) / log(1.5 / 0.3), 0.15)
  expect_error(plot_control_layout(prepared, 0.9), "0.9.*1.00|0.9.*1")
})

test_that("automatic ticks between decades leave room for the control", {
  skip_if_not_installed("ggplot2")
  pred <- compute_pred(
    rep(list(rbind(10 - 0:3, 11 - 0:3)), 5),
    0:3,
    keys = data.frame(group = factor(letters[1:5])),
    group_var = "site"
  )
  p <- ggplot2::autoplot(pred, control_position = 0.35)
  axis <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x
  ticks <- 10^axis$breaks[is.finite(axis$breaks)]
  calls <- base_plot_calls(
    record_base_plot(pred, log = "x", control_position = 0.35)$plot
  )
  base_ticks <- calls[[tail(which(names(calls) == "C_axis"), 1L)]][[2L]][[3L]]
  for (values in list(ticks, base_ticks)) {
    expect_equal(values[1], 0.35)
    expect_gte(log(values[2] / 0.35) / log(3 / 0.35), 0.24)
  }
})

test_that("axis expansion cannot reintroduce an excluded zero control", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  obs <- data.frame(x = c(0, 1), y = c(10, 9))
  limits <- c(0.41, 3)
  p <- ggplot2::autoplot(
    pred,
    data = obs,
    control_position = 0.4,
    xlim = limits
  )
  panel <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]
  expect_gt(10^panel$x.range[1], 0.4)
  expect_false("0" %in% panel$x$get_labels())
  withr::local_pdf(tempfile(fileext = ".pdf"))
  old <- graphics::par("xaxs")
  plot(pred, data = obs, log = "x", control_position = 0.4, xlim = limits)
  expect_gt(10^graphics::par("usr")[1], 0.4)
  expect_identical(graphics::par("xaxs"), old)
})

test_that("explicit ticks replace automatic ticks in break validation", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  obs <- data.frame(x = c(0, 2), y = c(10, 8))
  ticks <- c(0, 2, 3)
  p <- ggplot2::autoplot(
    pred,
    data = obs,
    control_position = 0.9,
    x_breaks = ticks
  )
  axis <- ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x
  expect_true(all(c("0", "2", "3") %in% axis$get_labels()))
  calls <- base_plot_calls(
    record_base_plot(
      pred,
      data = obs,
      control_position = 0.9,
      x_breaks = ticks,
      log = "x"
    )$plot
  )
  axis <- calls[[tail(which(names(calls) == "C_axis"), 1L)]][[2L]]
  expect_true(all(c(0.9, 2, 3) %in% axis[[3L]]))
  below <- c(0, 0.3, 2, 3)
  expect_error(
    ggplot2::autoplot(
      pred,
      data = obs,
      control_position = 0.5,
      x_breaks = below
    ),
    "0.5.*0.3"
  )
  expect_error(
    record_base_plot(
      pred,
      data = obs,
      control_position = 0.5,
      x_breaks = below,
      log = "x"
    ),
    "0.5.*0.3"
  )
})

test_that("ggplot omits break marks when x limits cut the break", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  obs <- data.frame(x = c(0, 1, 2), y = c(10, 9, 8))
  full <- ggplot2::autoplot(pred, data = obs, control_position = 0.4)
  cut <- ggplot2::autoplot(
    pred,
    data = obs,
    control_position = 0.4,
    xlim = c(0.45, 3)
  )
  beyond <- ggplot2::autoplot(
    pred,
    data = obs,
    control_position = 0.4,
    xlim = c(0.6, 3)
  )
  for (p in list(cut, beyond)) {
    expect_false(any(vapply(
      p$layers,
      function(layer) {
        identical(layer$geom, ggplot2::GeomSegment)
      },
      logical(1)
    )))
    expect_false(any(vapply(
      p$layers,
      function(layer) {
        identical(layer$geom, ggplot2::GeomText)
      },
      logical(1)
    )))
    expect_silent(ggplot2::ggplot_build(p))
  }
  expect_equal(
    sum(vapply(
      full$layers,
      function(layer) {
        identical(layer$geom, ggplot2::GeomSegment)
      },
      logical(1)
    )),
    2L
  )
})

test_that("the ggplot axis break remains visible on a log response scale", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::autoplot(plot_pred(), control_position = 0.01) +
    ggplot2::scale_y_log10()
  expect_silent(built <- ggplot2::ggplot_build(p))
  marks <- vapply(
    p$layers,
    function(layer) {
      inherits(layer$geom, c("GeomSegment", "GeomText"))
    },
    logical(1)
  )
  expect_equal(sum(marks), 3L)
  for (layer in built$data[marks]) {
    expect_equal(layer$y, -Inf)
    if ("yend" %in% names(layer)) expect_equal(layer$yend, -Inf)
  }
})

test_that("control errors use short values and ggplot draws the left axis", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  obs <- data.frame(x = 0.636913971518996, y = 9)
  expect_error(
    ggplot2::autoplot(pred, data = obs, control_position = 0.7),
    "0.637"
  )
  expect_error(
    record_base_plot(pred, data = obs, control_position = 0.7, log = "x"),
    "0.637"
  )
  p <- ggplot2::autoplot(pred, control_position = 0.4)
  segments <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomSegment),
    p$layers
  )
  expect_length(segments, 2L)
  expect_equal(segments[[1L]]$data$x, 0.4)
  expect_gt(segments[[1L]]$data$xend, 0.4)
  without_left <- p
  without_left$layers <- p$layers[
    -which(vapply(
      p$layers,
      function(layer) identical(layer$geom, ggplot2::GeomSegment),
      logical(1)
    ))[1L]
  ]
  expect_equal(
    ggplot2::ggplot_build(p)$layout$panel_params[[1L]]$x.range,
    ggplot2::ggplot_build(without_left)$layout$panel_params[[1L]]$x.range
  )
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("plots refuse effect proportions and exceedance probabilities as concentrations", {
  pred <- plot_pred()
  effect <- effect_at(pred, 1)
  exceedance <- plot_estimate(pred)
  exceedance$metric <- "exceedance"
  expect_error(record_base_plot(pred, estimates = effect), "ecx or nsec")
  expect_error(record_base_plot(pred, estimates = exceedance), "ecx or nsec")
  skip_if_not_installed("ggplot2")
  expect_error(ggplot2::autoplot(pred, estimates = effect), "ecx or nsec")
})

test_that("base plots record every curve and return invisibly", {
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    for (estimates in list(NULL, plot_estimate(pred))) {
      drawing <- record_base_plot(pred, estimates)
      expect_false(drawing$result$visible)
      expect_identical(drawing$result$value, pred)
      expect_s3_class(drawing$plot, "recordedplot")
      expect_identical(drawing$before, drawing$after)
    }
    bare <- record_base_plot(pred)
    marked <- record_base_plot(pred, plot_estimate(pred))
    expect_gt(
      length(serialize(marked$plot, NULL)),
      length(serialize(bare$plot, NULL))
    )
  }
})

test_that("autoplot layers match curves, estimates, references and data", {
  skip_if_not_installed("ggplot2")
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    for (estimates in list(NULL, plot_estimate(pred))) {
      obs <- if (kind == "single") {
        data.frame(x = 1, y = 9)
      } else if (kind == "grouped") {
        data.frame(x = c(1, 2), y = c(9, 8), group = c("A", "B"))
      } else {
        data.frame(x = c(1, 2), y = c(9, 8), response = c("growth", "survival"))
      }
      p <- ggplot2::autoplot(pred, estimates = estimates, data = obs)
      expect_s3_class(p, "ggplot")
      expect_equal(nrow(p$data), length(pred$x_vec) * nrow(pred$keys))
      expect_equal(length(unique(p$data$panel)), nrow(pred$keys))
      points <- Filter(
        function(layer) identical(layer$geom, ggplot2::GeomPoint),
        p$layers
      )
      expect_length(points, 1)
      expect_equal(
        as.character(points[[1]]$data$panel),
        if (kind == "single") {
          "Curve"
        } else if (kind == "grouped") {
          c("A", "B")
        } else {
          c("growth", "survival")
        }
      )
      if (!is.null(estimates)) {
        lines <- Filter(
          function(layer) {
            identical(layer$geom, ggplot2::GeomVline) &&
              is.null(layer$aes_params$linetype)
          },
          p$layers
        )
        expect_length(lines, 1)
        expect_equal(
          as.character(lines[[1]]$data$panel),
          if (kind == "grouped") {
            "A"
          } else if (kind == "multi") {
            "growth"
          } else {
            "Curve"
          }
        )
        rects <- Filter(
          function(layer) identical(layer$geom, ggplot2::GeomRect),
          p$layers
        )
        expect_length(rects, 1)
        expect_equal(rects[[1]]$data$conf.low, 0.5)
        expect_identical(rects[[1]]$aes_params$ymin, -Inf)
        refs <- Filter(
          function(layer) identical(layer$geom, ggplot2::GeomHline),
          p$layers
        )
        expect_length(refs, 1)
        expect_equal(refs[[1]]$data$reference, 9.5)
      }
    }
  }
})

test_that("reordered estimate rows retain their group and response panels", {
  skip_if_not_installed("ggplot2")
  for (kind in c("grouped", "multi")) {
    pred <- plot_pred(kind)
    est <- plot_estimate(pred)
    d <- as.data.frame(est)[rep(1, 2), ]
    d$estimate <- c(2, 1)
    if (kind == "grouped") {
      d$group <- c("B", "A")
    } else {
      d$response <- c("survival", "growth")
    }
    est <- new_toxval(d, pred$meta)
    p <- ggplot2::autoplot(pred, estimates = est)
    lines <- Filter(
      function(layer) {
        identical(layer$geom, ggplot2::GeomVline) &&
          is.null(layer$aes_params$linetype)
      },
      p$layers
    )
    panels <- vapply(
      lines,
      function(layer) as.character(layer$data$panel),
      character(1)
    )
    values <- vapply(lines, function(layer) layer$data$estimate, numeric(1))
    expect_equal(
      unname(stats::setNames(values, panels)[
        if (kind == "grouped") c("B", "A") else c("survival", "growth")
      ]),
      c(2, 1)
    )
  }
})

test_that("pooled rows, censored limits and extended grids have their own marks", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped", extended = TRUE)
  est <- plot_estimate(pred, pooled = TRUE, censored = TRUE)
  drawing <- record_base_plot(pred, est)
  expect_s3_class(drawing$plot, "recordedplot")
  p <- ggplot2::autoplot(pred, estimates = est)
  dashed <- Filter(
    function(layer) {
      identical(layer$geom, ggplot2::GeomVline) &&
        identical(layer$aes_params$linetype, "dashed")
    },
    p$layers
  )
  expect_length(dashed, 2)
  expect_equal(
    unname(sort(vapply(
      dashed,
      function(layer) as.character(layer$data$panel[1]),
      character(1)
    ))),
    c("A", "B")
  )
  dotted <- Filter(
    function(layer) {
      identical(layer$geom, ggplot2::GeomVline) &&
        identical(layer$aes_params$linetype, "dotted")
    },
    p$layers
  )
  expect_length(dotted, 1)
  expect_equal(dotted[[1]]$data$xintercept, c(2, 2))
})

test_that("metric proportions and types receive distinct valid colours", {
  pred <- plot_pred()
  d <- data.frame(
    metric = "ecx",
    direction = "decreasing",
    estimate = c(1, 2),
    conf.low = c(0.5, 1.5),
    conf.high = c(1.5, 2.5),
    reference = 9,
    proportion = c(0.1, 0.125),
    type = "absolute"
  )
  marks <- prepare_toxval_plot(
    pred,
    new_toxval(d, pred$meta),
    NULL,
    identity,
    c(0.5, 0.025, 0.975)
  )$marks
  expect_equal(length(unique(marks$colour)), 2)
  d$proportion <- 0.1
  d$type <- c("absolute", "relative")
  marks <- prepare_toxval_plot(
    pred,
    new_toxval(d, pred$meta),
    NULL,
    identity,
    c(0.5, 0.025, 0.975)
  )$marks
  expect_equal(length(unique(marks$colour)), 2)
})

test_that("internal estimate colours retain their Okabe-Ito assignments", {
  colours <- plot_estimate_colours()
  expect_identical(
    colours,
    c(
      "EC10 decreasing" = "#0072B2",
      "EC50 decreasing" = "#56B4E9",
      "NSEC decreasing" = "#D55E00",
      "NSEC increasing" = "#E69F00",
      "EC10 increasing" = "#CC79A7",
      "EC50 increasing" = "#009E73",
      "other" = "#F0E442"
    )
  )
  expect_true(all(
    unname(colours) %in%
      grDevices::palette.colors(palette = "Okabe-Ito")
  ))
  expect_false("toxval_plot_colours" %in% getNamespaceExports("toxval"))
  expect_false("plot_estimate_colours" %in% getNamespaceExports("toxval"))
})

test_that("the estimate key uses visible labels and the assigned colours", {
  skip_if_not_installed("ggplot2")
  for (kind in c("single", "grouped", "multi")) {
    pred <- plot_pred(kind)
    est <- plot_estimate(pred, pooled = kind == "grouped")
    p <- ggplot2::autoplot(pred, estimates = est)
    scale <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")
    expect_equal(scale$breaks, "NSEC decreasing")
    expect_equal(scale$map(scale$breaks), "#D55E00")
    expect_identical(p$theme$legend.position, "bottom")
    expect_identical(
      (p + ggplot2::labs(colour = "Estimate"))$labels$colour,
      "Estimate"
    )
    estimate_lines <- Filter(
      function(layer) {
        identical(layer$geom, ggplot2::GeomVline) &&
          is.null(layer$aes_params$linetype)
      },
      p$layers
    )
    expect_true(all(vapply(
      estimate_lines,
      function(layer) "colour" %in% names(layer$mapping),
      logical(1)
    )))
  }

  pred <- plot_pred()
  d <- as.data.frame(plot_estimate(pred))
  d$metric <- "ecx"
  d$proportion <- 0.1
  d$type <- "absolute"
  d <- d[rep(1, 3), ]
  d$type <- c("absolute", "relative", "absolute")
  d$estimate <- c(0.5, 1, NA_real_)
  est <- new_toxval(d, pred$meta)
  p <- ggplot2::autoplot(pred, estimates = est)
  scale <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")
  expect_equal(
    scale$breaks,
    c("EC10 decreasing (absolute)", "EC10 decreasing (relative)")
  )
  expect_equal(length(unique(scale$map(scale$breaks))), 2)
  expect_equal(
    scale$map(scale$breaks),
    unique(
      prepare_toxval_plot(
        pred,
        est,
        NULL,
        identity,
        c(0.5, 0.025, 0.975)
      )$marks$colour
    )
  )
})

test_that("the key can be moved or omitted", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped")
  est <- plot_estimate(pred, pooled = TRUE)
  with_key <- record_base_plot(pred, est)
  without_key <- record_base_plot(pred, est, legend = "none")
  expect_gt(
    length(serialize(with_key$plot, NULL)),
    length(serialize(without_key$plot, NULL))
  )
  for (position in c("top", "left", "right")) {
    drawing <- record_base_plot(pred, est, legend = position)
    expect_s3_class(drawing$plot, "recordedplot")
    expect_identical(drawing$before, drawing$after)
    p <- ggplot2::autoplot(pred, estimates = est, legend = position)
    expect_identical(p$theme$legend.position, position)
  }
  p <- ggplot2::autoplot(pred, estimates = est, legend = "none")
  expect_null(p$scales$get_scales("colour"))
  expect_identical(p$theme$legend.position, "right")
  expect_null(ggplot2::autoplot(pred)$scales$get_scales("colour"))
  expect_error(
    record_base_plot(pred, est, legend = "middle"),
    "'arg' should be one of"
  )
  expect_error(
    ggplot2::autoplot(pred, estimates = est, legend = "middle"),
    "'arg' should be one of"
  )
})

test_that("single base keys preserve the active panel in user layouts", {
  pred <- plot_pred()
  pred2 <- pred
  pred2$curves[[1]] <- pred2$curves[[1]] + 15
  est <- plot_estimate(pred)
  pdf_file <- tempfile(fileext = ".pdf")
  draw_pair <- function(file) {
    grDevices::pdf(file, width = 7, height = 4, compress = FALSE)
    on.exit(grDevices::dev.off())
    graphics::par(mfrow = c(1, 2))
    plot(pred, estimates = est, legend = "none")
    expected_usr <- graphics::par("usr")
    expect_equal(graphics::par("mfg")[1:2], c(1, 1))
    plot(pred2, estimates = est, reference = "none")
    expect_gt(graphics::par("usr")[3], expected_usr[4])
    expect_equal(graphics::par("mfg")[1:2], c(1, 2))
    expect_no_error(graphics::abline(v = 1.5))
  }
  draw_pair(pdf_file)
  pdf_lines <- readLines(pdf_file, warn = FALSE, encoding = "latin1")
  expect_equal(
    sum(grepl("/Type /Page ", pdf_lines, fixed = TRUE, useBytes = TRUE)),
    1
  )
})

test_that("the next base frame uses the user's margins after a single key", {
  pred <- plot_pred()
  est <- plot_estimate(pred)
  for (two_panels in c(FALSE, TRUE)) {
    local({
      withr::local_pdf(
        tempfile(fileext = ".pdf"),
        width = 7,
        height = if (two_panels) 4 else 7
      )
      if (two_panels) {
        graphics::par(mfrow = c(1, 2))
      }
      expected_plt <- graphics::par("plt")
      original_mar <- graphics::par("mar")
      plot(pred, estimates = est)
      expect_equal(graphics::par("mar"), original_mar)
      expect_gt(graphics::par("plt")[3], expected_plt[3])
      graphics::plot.new()
      expect_equal(graphics::par("plt"), expected_plt)
      if (two_panels) expect_equal(graphics::par("mfg")[1:2], c(1, 2))
    })
  }
})

test_that("a single key retains panel coordinates for later base marks", {
  pred <- plot_pred()
  est <- plot_estimate(pred)
  withr::local_pdf(tempfile(fileext = ".pdf"), width = 7, height = 7)
  plot(pred, estimates = est, legend = "none")
  expected_usr <- graphics::par("usr")
  plain_plt <- graphics::par("plt")
  plot(pred, estimates = est)
  panel_usr <- graphics::par("usr")
  panel_plt <- graphics::par("plt")
  expect_equal(panel_usr, expected_usr)
  expect_gt(panel_plt[3], plain_plt[3])
  expect_no_error(graphics::abline(v = 1.5))
  expect_equal(graphics::par("usr"), panel_usr)
  expect_equal(graphics::par("plt"), panel_plt)
})

test_that("the one-shot region reset is specific to its device", {
  pred <- plot_pred()
  est <- plot_estimate(pred)
  exercise <- function() {
    old_hooks <- base::getHook("before.plot.new")
    on.exit(base::setHook("before.plot.new", old_hooks, "replace"))
    calls <- 0L
    other_hook <- function() calls <<- calls + 1L
    base::setHook("before.plot.new", other_hook, "replace")

    grDevices::pdf(tempfile(fileext = ".pdf"), width = 7, height = 7)
    first_device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(first_device), add = TRUE)
    expected_plt <- graphics::par("plt")
    plot(pred, estimates = est)
    hooks <- base::getHook("before.plot.new")
    expect_length(hooks, 2L)
    expect_true(any(vapply(hooks, identical, logical(1), other_hook)))

    grDevices::pdf(tempfile(fileext = ".pdf"), width = 7, height = 7)
    second_device <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(second_device), add = TRUE)
    custom_plt <- c(0.2, 0.8, 0.25, 0.75)
    graphics::par(plt = custom_plt)
    graphics::plot.new()
    expect_equal(graphics::par("plt"), custom_plt)
    expect_length(base::getHook("before.plot.new"), 2L)

    grDevices::dev.set(first_device)
    graphics::plot.new()
    expect_equal(graphics::par("plt"), expected_plt)
    expect_identical(base::getHook("before.plot.new"), list(other_hook))
    expect_equal(calls, 3L)
  }
  exercise()
})

test_that("single base keys work inside a four-panel layout", {
  pred <- plot_pred()
  est <- plot_estimate(pred)
  withr::local_png(
    tempfile(fileext = ".png"),
    width = 7,
    height = 6,
    units = "in",
    res = 80
  )
  graphics::layout(
    matrix(c(1, 2, 3, 4, 5, 5), 3, byrow = TRUE),
    heights = c(1, 1, 0.3)
  )
  graphics::par(mar = c(4, 4, 2, 0.5), cex = 0.8)
  positions <- vector("list", 4)
  for (i in 1:4) {
    expect_no_error(plot(pred, estimates = est, main = paste("panel", i)))
    positions[[i]] <- graphics::par("mfg")[1:2]
    expect_no_error(graphics::abline(v = 2))
  }
  expect_equal(positions, list(c(1, 1), c(1, 2), c(2, 1), c(2, 2)))
})

test_that("the key fits a short single-curve device", {
  pred <- plot_pred()
  withr::local_png(
    tempfile(fileext = ".png"),
    width = 6,
    height = 2.6,
    units = "in",
    res = 72
  )
  expect_no_error(plot(pred, estimates = plot_estimate(pred)))
})

plot_many_estimates <- function(pred, n) {
  d <- as.data.frame(plot_estimate(pred))[rep(1L, n), ]
  d$metric <- c("ecx", "ecx", "nsec", "nsec", "ecx", "ecx")[seq_len(n)]
  d$direction <- c(
    "decreasing",
    "decreasing",
    "decreasing",
    "increasing",
    "increasing",
    "increasing"
  )[seq_len(n)]
  d$proportion <- c(0.1, 0.5, NA, NA, 0.1, 0.5)[seq_len(n)]
  d$estimate <- seq(0.4, 2.6, length.out = n)
  d$conf.low <- d$estimate - 0.1
  d$conf.high <- d$estimate + 0.1
  new_toxval(d, pred$meta)
}

test_that("single keys with four or six entries fit square devices and layouts", {
  pred <- plot_pred()
  for (n in c(4L, 6L)) {
    local({
      withr::local_png(
        tempfile(fileext = ".png"),
        width = 4,
        height = 4,
        units = "in",
        res = 72
      )
      expect_no_error(plot(pred, estimates = plot_many_estimates(pred, n)))
    })
  }
  withr::local_png(
    tempfile(fileext = ".png"),
    width = 8,
    height = 4,
    units = "in",
    res = 72
  )
  graphics::par(mfrow = c(1, 2))
  est <- plot_many_estimates(pred, 4L)
  expect_no_error(plot(pred, estimates = est))
  expect_equal(graphics::par("mfg")[1:2], c(1, 1))
  expect_no_error(plot(pred, estimates = est))
  expect_equal(graphics::par("mfg")[1:2], c(1, 2))
})

test_that("single keys occupy reserved figure margins at every position", {
  pred <- plot_pred()
  est <- plot_many_estimates(pred, 4L)
  for (position in c("bottom", "top", "left", "right")) {
    est_at <- if (position == "top") plot_many_estimates(pred, 6L) else est
    rows <- unique(prepare_toxval_plot(
      pred,
      est_at,
      NULL,
      identity,
      c(0.5, 0.025, 0.975)
    )$marks[c("label", "colour")])
    local({
      withr::local_png(
        tempfile(fileext = ".png"),
        width = 6,
        height = 4,
        units = "in",
        res = 72
      )
      original_mar <- c(4, 4, 2, 0.5)
      graphics::par(mar = original_mar)
      plot(pred, estimates = est_at, legend = position, main = "Example")
      expect_equal(graphics::par("mar"), original_mar)
      horizontal <- position %in% c("bottom", "top")
      key <- graphics::legend(
        x = graphics::grconvertX(
          if (horizontal) {
            0.5
          } else if (position == "left") {
            0.01
          } else {
            0.99
          },
          from = "nfc",
          to = "user"
        ),
        y = graphics::grconvertY(
          if (position == "bottom") {
            0
          } else if (position == "top") {
            0.99
          } else {
            0.5
          },
          from = "nfc",
          to = "user"
        ),
        legend = rows$label,
        col = rows$colour,
        lwd = 2,
        ncol = plot_legend_columns(
          rows,
          position,
          graphics::par("fin")[1],
          max_columns = nrow(rows),
          cex = 0.7
        ),
        xjust = if (horizontal) {
          0.5
        } else if (position == "left") {
          0
        } else {
          1
        },
        yjust = if (position == "bottom") {
          0
        } else if (position == "top") {
          1
        } else {
          0.5
        },
        cex = 0.7,
        bty = "n",
        plot = FALSE
      )$rect
      bounds <- c(
        graphics::grconvertX(key$left, "user", "nfc"),
        graphics::grconvertX(key$left + key$w, "user", "nfc"),
        graphics::grconvertY(key$top - key$h, "user", "nfc"),
        graphics::grconvertY(key$top, "user", "nfc")
      )
      plt <- graphics::par("plt")
      expect_true(all(bounds >= -0.001 & bounds <= 1.001), info = position)
      if (position == "bottom") {
        expect_true(bounds[4] <= plt[3], info = position)
        x_title <- plt[3] -
          graphics::par("mgp")[1] *
            graphics::par("csi") *
            graphics::par("mex") /
            graphics::par("fin")[2]
        expect_true(bounds[4] < x_title, info = position)
      }
      if (position == "top") {
        expect_true(bounds[3] >= plt[4], info = position)
        expect_gte(
          ceiling(
            nrow(rows) /
              plot_legend_columns(
                rows,
                position,
                graphics::par("fin")[1],
                max_columns = nrow(rows),
                cex = 0.7
              )
          ),
          2L
        )
        main_line <- (plt[4] + 1) / 2
        expect_true(bounds[3] > main_line, info = position)
      }
      if (position == "left") {
        expect_true(bounds[2] <= plt[1], info = position)
      }
      if (position == "right") expect_true(bounds[1] >= plt[2], info = position)
    })
  }
})

test_that("base and ggplot keys contain only marks inside the x limits", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  d <- as.data.frame(plot_estimate(pred))[rep(1, 2), ]
  d$metric <- c("nsec", "ecx")
  d$proportion <- c(NA_real_, 0.1)
  d$estimate <- c(1, 2)
  est <- new_toxval(d, pred$meta)
  for (limits in list(NULL, c(1.5, 3))) {
    p <- ggplot2::autoplot(pred, estimates = est, xlim = limits)
    breaks <- p$scales$get_scales("colour")$breaks
    if (!is.null(limits)) {
      expect_false("NSEC decreasing" %in% breaks)
    }
    drawing <- record_base_plot(pred, est, xlim = limits)
    display <- paste(
      capture.output(str(unclass(drawing$plot)[[1]], max.level = 6)),
      collapse = " "
    )
    for (label in c("NSEC decreasing", "EC10 decreasing")) {
      expect_identical(grepl(label, display, fixed = TRUE), label %in% breaks)
    }
  }
})

test_that("an NA x limit uses the corresponding prediction grid endpoint", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  est <- plot_many_estimates(pred, 4L)
  p <- ggplot2::autoplot(pred, estimates = est, xlim = c(NA_real_, 2.5))
  breaks <- p$scales$get_scales("colour")$breaks
  expect_setequal(
    breaks,
    c("EC10 decreasing", "EC50 decreasing", "NSEC decreasing")
  )
  expect_false(anyNA(breaks))
  expect_equal(p$coordinates$limits$x, c(0, 2.5))
  drawing <- record_base_plot(pred, est, xlim = c(NA_real_, 2.5))
  display <- paste(
    capture.output(str(unclass(drawing$plot)[[1]], max.level = 6)),
    collapse = " "
  )
  for (label in breaks) {
    expect_true(grepl(label, display, fixed = TRUE))
  }
  expect_false(grepl("NSEC increasing", display, fixed = TRUE))
  expect_equal(
    ggplot2::autoplot(
      pred,
      estimates = est,
      xlim = c(NA, NA)
    )$coordinates$limits$x,
    c(0, 3)
  )
  expect_error(ggplot2::autoplot(pred, xlim = 1), "two finite numbers")
  expect_error(ggplot2::autoplot(pred, xlim = c(0, Inf)), "two finite numbers")
  expect_error(ggplot2::autoplot(pred, xlim = c(0, NaN)), "two finite numbers")
})

test_that("a missing estimate has no key", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  est <- plot_estimate(pred)
  est$estimate <- NA_real_
  p <- ggplot2::autoplot(pred, estimates = est)
  expect_null(p$scales$get_scales("colour"))
  expect_identical(p$theme$legend.position, "right")
  drawing <- record_base_plot(pred, est)
  display <- paste(
    capture.output(str(unclass(drawing$plot)[[1]], max.level = 6)),
    collapse = " "
  )
  expect_false(grepl("NSEC decreasing", display, fixed = TRUE))
})

test_that("turning off the ggplot key leaves colour and fill scales available", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred()
  est <- plot_estimate(pred)
  p <- ggplot2::autoplot(pred, estimates = est, legend = "none")
  line <- Filter(
    function(layer) {
      identical(layer$geom, ggplot2::GeomVline) &&
        is.null(layer$aes_params$linetype)
    },
    p$layers
  )[[1]]
  expect_false("colour" %in% names(line$mapping))
  expect_identical(line$aes_params$colour, "#D55E00")
  expect_null(p$scales$get_scales("colour"))
  expect_identical(p$theme$legend.position, "right")
  user_data <- data.frame(x = 1, y = 9, group = "user")
  expect_silent(
    p <- p +
      ggplot2::geom_point(
        data = user_data,
        ggplot2::aes(x = x, y = y, colour = group, fill = group),
        inherit.aes = FALSE,
        shape = 21
      ) +
      ggplot2::scale_colour_manual(values = c(user = "#0072B2"))
  )
  built <- ggplot2::ggplot_build(p)
  expect_identical(utils::tail(built$data, 1)[[1]]$colour, "#0072B2")
  expect_identical(built$plot$labels$fill, "group")
  bare <- ggplot2::autoplot(pred) +
    ggplot2::geom_point(
      data = user_data,
      ggplot2::aes(x = x, y = y, colour = group),
      inherit.aes = FALSE
    )
  expect_identical(ggplot2::ggplot_build(bare)$plot$labels$colour, "group")
})

test_that("a grid-end limit is dashed only when censored", {
  pred <- plot_pred()
  est <- plot_estimate(pred, censored = TRUE)
  censored <- prepare_toxval_plot(
    pred,
    est,
    NULL,
    identity,
    c(0.5, 0.025, 0.975)
  )$marks
  expect_true(censored$censored_limit)
  est$censored <- 0
  finite <- prepare_toxval_plot(
    pred,
    est,
    NULL,
    identity,
    c(0.5, 0.025, 0.975)
  )$marks
  expect_false(finite$censored_limit)
})

test_that("mismatched settings and unmatched or clipped rows warn", {
  pred <- plot_pred("grouped")
  est <- plot_estimate(pred)
  settings <- attr(est, "settings")
  settings$resolution <- 999L
  settings$n_realisation <- 4000L
  settings$extrapolate <- 9
  attr(est, "settings") <- settings
  expect_warning(
    prepare_toxval_plot(pred, est, NULL, identity, c(0.5, 0.025, 0.975)),
    "resolution, n_realisation, extrapolate"
  )
  est <- plot_estimate(pred)
  est$group <- "C"
  expect_warning(
    prepare_toxval_plot(pred, est, NULL, identity, c(0.5, 0.025, 0.975)),
    "rows match no prediction panel: 1"
  )
  est <- plot_estimate(pred)
  est$estimate <- 20
  expect_warning(
    prepare_toxval_plot(pred, est, NULL, identity, c(0.5, 0.025, 0.975)),
    "rows outside the prediction grid: 1"
  )
})

test_that("shared options govern line styles, labels and panel layout", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped")
  est <- plot_estimate(pred)
  labels <- c("First", "Second")
  p <- ggplot2::autoplot(
    pred,
    estimates = est,
    curve = "none",
    interval = "lines",
    reference = "black",
    free_y = FALSE,
    panel_labels = labels,
    ncol = 1
  )
  expect_equal(levels(p$data$panel), labels)
  expect_false(any(vapply(
    p$layers,
    function(layer) identical(layer$geom, ggplot2::GeomRibbon),
    logical(1)
  )))
  expect_true(any(vapply(
    p$layers,
    function(layer) identical(layer$aes_params$linetype, "dashed"),
    logical(1)
  )))
  refs <- Filter(
    function(layer) identical(layer$geom, ggplot2::GeomHline),
    p$layers
  )
  expect_identical(refs[[1]]$aes_params$colour, "black")
  layout <- ggplot2::ggplot_build(p)$layout$layout
  expect_equal(max(layout$ROW), 2)
  expect_equal(max(layout$COL), 1)
  expect_s3_class(
    record_base_plot(
      pred,
      est,
      interval = "lines",
      reference = "none",
      panel_labels = labels,
      ncol = 1
    )$plot,
    "recordedplot"
  )
})

test_that("default panel layout and fill scale leave room for article layers", {
  skip_if_not_installed("ggplot2")
  pred <- plot_pred("grouped")
  two <- ggplot2::autoplot(pred, estimates = plot_estimate(pred))
  two_layout <- ggplot2::ggplot_build(two)$layout$layout
  expect_equal(c(max(two_layout$ROW), max(two_layout$COL)), c(1, 2))
  expect_null(two$scales$get_scales("fill"))

  x <- 0:3
  curve <- rbind(10 - x, 11 - x)
  six <- compute_pred(
    rep(list(curve), 6),
    x,
    data.frame(response = factor(paste0("r", seq_len(6)))),
    multi_var = paste0("r", seq_len(6))
  )
  six_layout <- ggplot2::ggplot_build(ggplot2::autoplot(six))$layout$layout
  expect_equal(c(max(six_layout$ROW), max(six_layout$COL)), c(2, 3))
  six$meta$x_var <- "log_x"
  expect_identical(ggplot2::autoplot(six, xform = exp)$labels$x, "x")
})
