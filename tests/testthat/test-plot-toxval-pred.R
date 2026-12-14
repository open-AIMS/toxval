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
    after = after
  )
}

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
