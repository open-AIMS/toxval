#' Plot predicted toxicity curves and estimates
#'
#' `plot()` uses base graphics. `ggplot2::autoplot()` returns a ggplot object
#' that can receive further layers. Each curve has one panel. The curve and
#' band are summaries of its realisations at every grid value.
#'
#' A solid coloured vertical line is an estimate. Its interval is shaded when
#' `interval = "band"`; dashed limits show a censored interval or an interval
#' drawn with `interval = "lines"`. A dotted horizontal line is the NSEC
#' reference for a row with an estimate, and a grey dotted vertical line ends the tested range when the
#' prediction grid was extended. Colours distinguish metric, direction and,
#' when needed, type. EC10 decreasing is blue, EC50 decreasing sky blue,
#' NSEC decreasing vermillion, NSEC increasing orange, EC10 increasing
#' reddish purple, and EC50 increasing bluish green. Further types use unused
#' colours from the Okabe-Ito palette. For layers added by hand, these colours
#' are available from `grDevices::palette.colors(palette = "Okabe-Ito")`.
#' A legend identifies the visible estimate lines. Its entries do not include
#' interval shading, NSEC reference lines or the tested-range limit.
#'
#' `xform` must give finite, increasing coordinates. For a decreasing
#' transformation, transform the predictor and fit the model on that scale
#' before calling [toxval_predict()]. For a grid starting at zero, use
#' `control_position` to show the control on a log concentration axis, or a
#' ggplot scale such as `scales::pseudo_log_trans()` to show the full grid.
#'
#' @param x,object A [toxval_pred] object.
#' @param estimates A `toxval` result from [ecx()] or [nsec()], or a list of
#'   results. Rows are matched by `group` and `response`. Pooled rows appear in
#'   every matching response panel, since they have no single fitted curve.
#' @param data Optional data frame with numeric columns `x` and `y` on the
#'   displayed scales. For grouped or multivariate fits, include `group` or
#'   `response` columns matching `x$keys`. The `autoplot()` result uses a
#'   `panel` factor, with levels given by `panel_labels`, for added layer data.
#' @param xform Function applied to the prediction grid. Estimates must already
#'   have been computed with the same `xform`.
#' @param prob_vals Three quantile probabilities: centre, lower and upper.
#' @param curve Draw the median and band (`"band"`), only the median (`"line"`),
#'   or neither (`"none"`).
#' @param interval Draw finite estimate intervals as shaded bands or dashed
#'   limit lines. An interval with a censored upper limit has dashed limits.
#' @param reference Draw NSEC references in the estimate colour (`"metric"`),
#'   in black (`"black"`), or omit them (`"none"`).
#' @param legend Position of the estimate key: `"bottom"` (default), `"top"`,
#'   `"left"` or `"right"`. `"none"` omits it. Base graphics draws one key outside
#'   all panels when it lays out several panels itself; a single-curve key uses
#'   that panel's figure margin. The `autoplot()` key is
#'   its colour scale: a colour scale added later replaces it. With
#'   `legend = "none"`, estimate colours are fixed and the colour scale remains
#'   available for added layers. While the key is drawn, a new colour mapping
#'   without its own scale appears grey and is omitted from the key.
#' @param panel_labels Optional unique display labels, one per row of `x$keys`.
#'   They do not change how estimates or observations match the curves.
#' @param ncol Number of panel columns. Defaults to the ceiling of the square
#'   root of the number of curves. Both methods use the same panel arrangement.
#' @param free_y Whether panels use their own response ranges.
#' @param x_breaks Optional tick positions on the displayed predictor scale.
#' @param xlim Optional displayed predictor limits. Estimates outside these
#'   limits are omitted from the plot and key. Give two numbers; an `NA` limit
#'   uses the matching end of the prediction grid. With `control_position`,
#'   zero denotes the control. The resulting limits must be positive and
#'   increasing. `autoplot()` uses Cartesian
#'   limits. A later `coord_cartesian()` replaces those limits but does not
#'   change which estimates are drawn.
#' @param data_style `"muted"` draws translucent grey observations;
#'   `"black"` draws solid black observations.
#' @param xlab,ylab Axis labels. The default predictor label drops a leading
#'   `log_` when `xform` is applied.
#' @param ylim,log,main Base graphics axes and title. A single curve has
#'   no panel title or ggplot facet strip by default.
#' @param realisations Row numbers of the curve matrices to draw as light lines
#'   above the band and below the median. The same rows are drawn in every
#'   panel. `NULL` draws no realisations.
#' @param reference_labels Whether to label each drawn NSEC reference with its
#'   estimate label and response value, such as `"NSEC decreasing: 9.50"`.
#'   Has no effect when no reference is drawn.
#' @param control_position A positive position for a zero control and values at
#'   zero on a log concentration axis. It must be below each positive
#'   observation, estimate, interval limit, tested range endpoint and requested
#'   tick. Base `plot()` requires
#'   `log = "x"` (or `"xy"`); `autoplot()` adds a log10 x scale. The position
#'   receives a tick labelled `0`. The curve, band and realisations begin
#'   after a break spanning at most 16% of the log distance to the lowest panel
#'   grid maximum, and at most 75% of the log distance to the nearest positive
#'   observation, estimate, interval limit, tested range endpoint or axis tick.
#'   The nearest positive value or tick must lie at least 8% of the visible
#'   log axis width per panel column to the right of the zero tick. Automatic
#'   decade ticks count only when `x_breaks` is absent. Drawing a curve or
#'   realisation requires at least two grid values after the break in each
#'   panel. The prediction grid and estimates remain unchanged.
#' @param ... Further base graphical arguments for `plot()`; unused for
#'   `autoplot()`.
#' @return `plot()` returns `x` invisibly. `autoplot()` returns a ggplot object.
#' @seealso [toxval_predict()], [summary.toxval_pred()]
#' @examples
#' grid <- c(0, 1, 2, 3)
#' curves <- rbind(10 - grid, 11 - grid)
#' pred <- new_toxval_pred(list(curves), x_vec = grid,
#'   meta = list(x_var = "Concentration", family = "gaussian"))
#' est <- nsec(pred)
#' plot(pred, estimates = est, realisations = 1L, reference_labels = TRUE,
#'   control_position = 0.01, log = "x")
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::autoplot(pred, estimates = est, realisations = 1L,
#'     reference_labels = TRUE, control_position = 0.01)
#' }
#' @export
plot.toxval_pred <- function(
  x,
  estimates = NULL,
  data = NULL,
  xform = identity,
  prob_vals = c(0.5, 0.025, 0.975),
  curve = c("band", "line", "none"),
  interval = c("band", "lines"),
  reference = c("metric", "black", "none"),
  legend = c("bottom", "top", "left", "right", "none"),
  panel_labels = NULL,
  ncol = NULL,
  free_y = TRUE,
  x_breaks = NULL,
  data_style = c("muted", "black"),
  xlab = NULL,
  ylab = "Response",
  xlim = NULL,
  ylim = NULL,
  log = "",
  main = NULL,
  realisations = integer(),
  reference_labels = FALSE,
  control_position = NULL,
  ...
) {
  curve <- match.arg(curve)
  interval <- match.arg(interval)
  reference <- match.arg(reference)
  legend <- match.arg(legend)
  data_style <- match.arg(data_style)
  plot_validate_realisations(realisations, x)
  plot_validate_reference_labels(reference_labels)
  plot_validate_control_position(control_position, x, log)
  prepared <- prepare_toxval_plot(
    x,
    estimates,
    data,
    xform,
    prob_vals,
    panel_labels,
    include_pool = reference_labels && reference != "none"
  )
  n <- length(prepared$curves)
  control <- plot_control_layout(
    prepared,
    control_position,
    x_breaks,
    ncol,
    xlim,
    draw_lines = curve != "none" || length(realisations) > 0L
  )
  plot_xlim <- control$xlim
  prepared <- control$prepared
  ncol <- plot_ncol(ncol, n)
  visible <- plot_visible_marks(
    prepared$marks,
    plot_xlim
  )
  legend_rows <- unique(visible[c("label", "colour")])
  draw_legend <- legend != "none" && nrow(legend_rows) > 0L
  if (n > 1L) {
    old <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old), add = TRUE)
    if (draw_legend) {
      margin <- c(bottom = 0, left = 0, top = 0, right = 0)
      margin[legend] <- plot_legend_margin(legend_rows, legend)
      graphics::par(oma = pmax(old$oma, margin))
    }
    graphics::par(mfrow = c(ceiling(n / ncol), ncol))
  } else if (draw_legend) {
    old_mar <- graphics::par("mar")
    panel_plt <- NULL
    on.exit(
      {
        graphics::par(mar = old_mar)
        if (!is.null(panel_plt)) {
          graphics::par(plt = panel_plt)
          plot_reset_margin_on_next_plot(grDevices::dev.cur(), panel_plt)
        }
      },
      add = TRUE
    )
    margin <- old_mar
    side <- match(legend, c("bottom", "left", "top", "right"))
    margin[side] <- margin[side] +
      plot_legend_margin(
        legend_rows,
        legend,
        cex = 0.7,
        width = graphics::par("fin")[1],
        max_columns = nrow(legend_rows)
      )
    graphics::par(mar = margin)
  }
  if (!is.null(control_position) && plot_xlim[1L] > control_position) {
    # Axis expansion can bring the omitted zero control back into view.
    old_xaxs <- graphics::par(xaxs = "i")
    on.exit(graphics::par(old_xaxs), add = TRUE)
  }
  log_y <- grepl("y", log, fixed = TRUE)
  y_ranges <- lapply(seq_len(n), function(i) {
    panel <- prepared$curves[[i]]$panel[1]
    obs <- prepared$data[prepared$data$panel == panel, , drop = FALSE]
    marks <- visible[visible$panel == panel, , drop = FALSE]
    keep <- control$columns[[i]]
    values <- c(
      prepared$curves[[i]]$lower[keep],
      prepared$curves[[i]]$upper[keep],
      prepared$curves[[i]]$median[keep],
      if (length(realisations)) x$curves[[i]][realisations, keep, drop = FALSE],
      obs$y,
      if (reference != "none") marks$reference
    )
    if (log_y && is.null(ylim)) {
      values <- values[is.finite(values) & values > 0]
      if (!length(values)) {
        stop(
          "A logarithmic y axis requires positive response values.",
          call. = FALSE
        )
      }
    }
    y <- range(values, finite = TRUE)
    if (
      reference_labels &&
        reference != "none" &&
        is.null(ylim) &&
        any(marks$metric == "nsec" & is.finite(marks$reference))
    ) {
      y[2L] <- if (log_y) {
        10^(log10(y[2L]) + 0.08 * diff(log10(y)))
      } else {
        y[2L] + 0.08 * diff(y)
      }
    }
    y
  })
  shared_y <- range(unlist(y_ranges))
  for (i in seq_len(n)) {
    one <- prepared$curves[[i]]
    keep <- control$columns[[i]]
    panel <- one$panel[1]
    obs <- prepared$data[prepared$data$panel == panel, , drop = FALSE]
    marks <- visible[visible$panel == panel, , drop = FALSE]
    graphics::plot.default(
      one$x[keep],
      one$median[keep],
      type = "n",
      xlab = if (is.null(xlab)) plot_xlab(x, xform) else xlab,
      ylab = ylab,
      main = if (is.null(main)) {
        if (n > 1L) as.character(panel) else ""
      } else {
        main
      },
      xlim = plot_xlim,
      ylim = if (is.null(ylim)) {
        if (free_y) y_ranges[[i]] else shared_y
      } else {
        ylim
      },
      log = log,
      xaxt = if (is.null(x_breaks) && is.null(control_position)) "s" else "n",
      ...
    )
    if (n == 1L && draw_legend) {
      panel_plt <- graphics::par("plt")
    }
    if (!is.null(control_position)) {
      ticks <- if (is.null(x_breaks)) graphics::axTicks(1) else x_breaks
      ticks <- plot_control_breaks(ticks, control_position, control$tick_min)
      graphics::axis(
        1,
        at = ticks,
        labels = ifelse(ticks == control_position, "0", signif(ticks, 3))
      )
      plot_base_axis_break(control_position, control$gap_end, plot_xlim)
    } else if (!is.null(x_breaks)) {
      graphics::axis(1, at = x_breaks, labels = signif(x_breaks, 3))
    }
    usr <- graphics::par("usr")
    if (graphics::par("ylog")) {
      usr[3:4] <- 10^usr[3:4]
    }
    if (interval == "band") {
      for (j in seq_len(nrow(marks))) {
        mark <- marks[j, ]
        if (
          !is.finite(mark$estimate) ||
            mark$censored_limit ||
            !all(is.finite(c(mark$conf.low, mark$conf.high)))
        ) {
          next
        }
        graphics::rect(
          mark$conf.low,
          usr[3],
          mark$conf.high,
          usr[4],
          col = grDevices::adjustcolor(mark$colour, alpha.f = 0.15),
          border = NA
        )
      }
    }
    if (curve == "band") {
      graphics::polygon(
        c(one$x[keep], rev(one$x[keep])),
        c(one$lower[keep], rev(one$upper[keep])),
        col = grDevices::adjustcolor("grey50", alpha.f = 0.3),
        border = NA
      )
    }
    if (length(realisations)) {
      graphics::matlines(
        one$x[keep],
        t(x$curves[[i]][realisations, keep, drop = FALSE]),
        lty = 1,
        lwd = 0.8,
        col = grDevices::adjustcolor("grey35", alpha.f = 0.5)
      )
    }
    if (curve != "none") {
      graphics::lines(one$x[keep], one$median[keep], lwd = 2)
    }
    if (nrow(obs)) {
      graphics::points(
        obs$x,
        obs$y,
        pch = 16,
        col = if (data_style == "black") {
          "black"
        } else {
          grDevices::adjustcolor("grey35", alpha.f = 0.7)
        }
      )
    }
    for (j in seq_len(nrow(marks))) {
      mark <- marks[j, ]
      if (!is.finite(mark$estimate)) {
        next
      }
      if (interval == "lines" || mark$censored_limit) {
        graphics::abline(
          v = c(mark$conf.low, mark$conf.high),
          col = mark$colour,
          lty = 2
        )
      }
      graphics::abline(v = mark$estimate, col = mark$colour, lwd = 2)
      if (
        mark$metric == "nsec" &&
          reference != "none" &&
          is.finite(mark$reference)
      ) {
        graphics::abline(
          h = mark$reference,
          col = if (reference == "black") "black" else mark$colour,
          lty = 3
        )
        if (reference_labels && !is.na(mark$reference_label)) {
          usr <- graphics::par("usr")
          label <- plot_reference_label(mark)
          width <- graphics::strwidth(label, units = "inches", cex = 1)
          graphics::text(
            x = if (graphics::par("xlog")) {
              10^(usr[2] - 0.02 * diff(usr[1:2]))
            } else {
              usr[2] - 0.02 * diff(usr[1:2])
            },
            y = mark$reference,
            labels = label,
            adj = c(1, -0.4),
            cex = min(0.8, 0.9 * graphics::par("pin")[1L] / width),
            col = if (reference == "black") "black" else mark$colour
          )
        }
      }
    }
    if (!is.null(prepared$tested_end)) {
      graphics::abline(v = prepared$tested_end[i], col = "grey40", lty = 3)
    }
  }
  if (draw_legend) {
    horizontal <- legend %in% c("bottom", "top")
    graphics::legend(
      x = graphics::grconvertX(
        if (horizontal) {
          0.5
        } else if (legend == "left") {
          0.01
        } else {
          0.99
        },
        from = if (n == 1L) "nfc" else "ndc",
        to = "user"
      ),
      y = graphics::grconvertY(
        if (horizontal) {
          if (legend == "bottom") {
            if (n == 1L) 0 else 0.01
          } else {
            0.99
          }
        } else {
          0.5
        },
        from = if (n == 1L) "nfc" else "ndc",
        to = "user"
      ),
      legend = legend_rows$label,
      col = legend_rows$colour,
      lwd = 2,
      ncol = plot_legend_columns(
        legend_rows,
        legend,
        if (n == 1L) graphics::par("fin")[1] else graphics::par("din")[1],
        max_columns = if (n == 1L) nrow(legend_rows) else 2L,
        cex = if (n == 1L) 0.7 else 0.8
      ),
      xjust = if (horizontal) {
        0.5
      } else if (legend == "left") {
        0
      } else {
        1
      },
      yjust = if (horizontal) {
        if (legend == "bottom") 0 else 1
      } else {
        0.5
      },
      cex = if (n == 1L) 0.7 else 0.8,
      bty = "n",
      xpd = NA
    )
  }
  invisible(x)
}

#' @rdname plot.toxval_pred
#' @exportS3Method ggplot2::autoplot
autoplot.toxval_pred <- function(
  object,
  estimates = NULL,
  data = NULL,
  xform = identity,
  prob_vals = c(0.5, 0.025, 0.975),
  curve = c("band", "line", "none"),
  interval = c("band", "lines"),
  reference = c("metric", "black", "none"),
  legend = c("bottom", "top", "left", "right", "none"),
  panel_labels = NULL,
  ncol = NULL,
  free_y = TRUE,
  x_breaks = NULL,
  data_style = c("muted", "black"),
  xlim = NULL,
  xlab = NULL,
  ylab = "Response",
  realisations = integer(),
  reference_labels = FALSE,
  control_position = NULL,
  ...
) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("`autoplot()` requires the suggested package ggplot2.", call. = FALSE)
  }
  curve <- match.arg(curve)
  interval <- match.arg(interval)
  reference <- match.arg(reference)
  legend <- match.arg(legend)
  data_style <- match.arg(data_style)
  plot_validate_realisations(realisations, object)
  plot_validate_reference_labels(reference_labels)
  plot_validate_control_position(control_position, object, "x")
  prepared <- prepare_toxval_plot(
    object,
    estimates,
    data,
    xform,
    prob_vals,
    panel_labels,
    include_pool = reference_labels && reference != "none"
  )
  control <- plot_control_layout(
    prepared,
    control_position,
    x_breaks,
    ncol,
    xlim,
    draw_lines = curve != "none" || length(realisations) > 0L
  )
  plot_xlim <- control$xlim
  prepared <- control$prepared
  prepared$curves <- lapply(seq_along(prepared$curves), function(i) {
    prepared$curves[[i]][control$columns[[i]], , drop = FALSE]
  })
  curves <- do.call(rbind, prepared$curves)
  marks <- prepared$marks
  p <- ggplot2::ggplot(curves, ggplot2::aes(x = x, y = median))
  visible <- plot_visible_marks(
    marks,
    plot_xlim
  )
  legend_rows <- unique(visible[c("label", "colour")])
  draw_legend <- legend != "none" && nrow(legend_rows) > 0L
  if (interval == "band" && nrow(visible)) {
    solid <- visible[
      !visible$censored_limit &
        is.finite(visible$conf.low) &
        is.finite(visible$conf.high),
      ,
      drop = FALSE
    ]
    for (i in seq_len(nrow(solid))) {
      p <- p +
        ggplot2::geom_rect(
          data = solid[i, , drop = FALSE],
          ggplot2::aes(xmin = conf.low, xmax = conf.high),
          ymin = -Inf,
          ymax = Inf,
          fill = solid$colour[i],
          alpha = 0.15,
          inherit.aes = FALSE
        )
    }
  }
  if (curve == "band") {
    p <- p +
      ggplot2::geom_ribbon(
        ggplot2::aes(ymin = lower, ymax = upper),
        fill = "grey50",
        alpha = 0.3
      )
  }
  if (length(realisations)) {
    draws <- plot_realisation_data(
      object,
      prepared,
      realisations,
      control$columns
    )
    p <- p +
      ggplot2::geom_line(
        data = draws,
        ggplot2::aes(x = x, y = y, group = realisation),
        inherit.aes = FALSE,
        colour = "grey35",
        alpha = 0.5,
        linewidth = 0.6
      )
  }
  if (curve != "none") {
    p <- p + ggplot2::geom_line(colour = "black", linewidth = 0.7)
  }
  if (nrow(prepared$data)) {
    p <- p +
      ggplot2::geom_point(
        data = prepared$data,
        ggplot2::aes(x = x, y = y),
        inherit.aes = FALSE,
        colour = if (data_style == "black") "black" else "grey35",
        alpha = if (data_style == "black") 1 else 0.7
      )
  }
  for (i in seq_len(nrow(visible))) {
    mark <- visible[i, , drop = FALSE]
    if (
      (interval == "lines" || mark$censored_limit) &&
        all(is.finite(c(mark$conf.low, mark$conf.high)))
    ) {
      limits <- rbind(
        transform(mark, limit = mark$conf.low),
        transform(mark, limit = mark$conf.high)
      )
      p <- p +
        ggplot2::geom_vline(
          data = limits,
          ggplot2::aes(xintercept = limit),
          colour = mark$colour,
          linetype = "dashed"
        )
    }
    if (draw_legend) {
      p <- p +
        ggplot2::geom_vline(
          data = mark,
          ggplot2::aes(xintercept = estimate, colour = label),
          linewidth = 0.7
        )
    } else {
      p <- p +
        ggplot2::geom_vline(
          data = mark,
          ggplot2::aes(xintercept = estimate),
          colour = mark$colour,
          linewidth = 0.7
        )
    }
    if (
      mark$metric == "nsec" && reference != "none" && is.finite(mark$reference)
    ) {
      p <- p +
        ggplot2::geom_hline(
          data = mark,
          ggplot2::aes(yintercept = reference),
          colour = if (reference == "black") "black" else mark$colour,
          linetype = "dotted"
        )
      if (reference_labels && !is.na(mark$reference_label)) {
        p <- p +
          ggplot2::geom_text(
            data = mark,
            ggplot2::aes(x = Inf, y = reference),
            label = plot_reference_label(mark),
            hjust = 1.05,
            vjust = -0.4,
            colour = if (reference == "black") "black" else mark$colour,
            size = 3,
            inherit.aes = FALSE
          )
      }
    }
  }
  if (
    reference_labels &&
      reference != "none" &&
      any(visible$metric == "nsec" & is.finite(visible$reference))
  ) {
    p <- p +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0.05, 0.15))
      )
  }
  if (!is.null(prepared$tested_end)) {
    p <- p +
      ggplot2::geom_vline(
        data = data.frame(
          xintercept = prepared$tested_end,
          panel = factor(
            levels(prepared$curves[[1]]$panel),
            levels = levels(prepared$curves[[1]]$panel)
          )
        ),
        ggplot2::aes(xintercept = xintercept),
        colour = "grey40",
        linetype = "dotted"
      )
  }
  if (draw_legend) {
    p <- p +
      ggplot2::scale_colour_manual(
        values = stats::setNames(legend_rows$colour, legend_rows$label),
        breaks = legend_rows$label
      )
  }
  if (length(prepared$curves) > 1L) {
    p <- p +
      ggplot2::facet_wrap(
        ~panel,
        scales = if (free_y) "free_y" else "fixed",
        ncol = plot_ncol(ncol, length(prepared$curves))
      )
  }
  if (!is.null(control_position)) {
    breaks <- if (is.null(x_breaks)) {
      scales::breaks_log()
    } else {
      function(limits) x_breaks
    }
    p <- p +
      ggplot2::expand_limits(x = range(control_position, curves$x)) +
      ggplot2::scale_x_log10(
        breaks = function(limits) {
          plot_control_breaks(
            breaks(limits),
            control_position,
            control$tick_min
          )
        },
        labels = function(values) {
          ifelse(
            abs(log10(values / control_position)) < 1e-8,
            "0",
            as.character(signif(values, 3))
          )
        },
        expand = if (plot_xlim[1L] > control_position) {
          ggplot2::expansion(mult = c(0, 0.05))
        } else {
          ggplot2::waiver()
        },
        minor_breaks = NULL
      )
  } else if (!is.null(x_breaks)) {
    p <- p +
      ggplot2::scale_x_continuous(
        breaks = x_breaks,
        labels = signif(x_breaks, 3)
      )
  }
  if (!is.null(xlim)) {
    p <- p + ggplot2::coord_cartesian(xlim = plot_xlim)
  }
  p <- p +
    ggplot2::labs(
      x = if (is.null(xlab)) plot_xlab(object, xform) else xlab,
      y = ylab
    ) +
    ggplot2::theme_bw()
  if (!is.null(control_position)) {
    p <- plot_gg_axis_break(p, control_position, control$gap_end, plot_xlim)
  }
  if (draw_legend) {
    p <- p +
      ggplot2::labs(colour = NULL) +
      ggplot2::theme(legend.position = legend)
  }
  p
}

#' @noRd
plot_validate_realisations <- function(realisations, x) {
  if (is.null(realisations)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(realisations) ||
      anyNA(realisations) ||
      any(!is.finite(realisations)) ||
      any(realisations != floor(realisations)) ||
      any(realisations < 1 | realisations > x$meta$n_realisation)
  ) {
    stop(
      "`realisations` must contain whole row numbers from 1 to ",
      x$meta$n_realisation,
      ".",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' @noRd
plot_validate_reference_labels <- function(reference_labels) {
  if (
    !is.logical(reference_labels) ||
      length(reference_labels) != 1L ||
      is.na(reference_labels)
  ) {
    stop("`reference_labels` must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(NULL)
}

#' @noRd
plot_validate_control_position <- function(control_position, x, log) {
  if (is.null(control_position)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(control_position) ||
      length(control_position) != 1L ||
      !is.finite(control_position) ||
      control_position <= 0
  ) {
    stop(
      "`control_position` must be one finite positive number.",
      call. = FALSE
    )
  }
  if (!grepl("x", log, fixed = TRUE)) {
    stop(
      "`control_position` requires a logarithmic x axis (`log = \"x\"`).",
      call. = FALSE
    )
  }
  grid <- lapply(seq_along(x$curves), function(i) curve_grid(x, i))
  if (
    any(unlist(x$meta$x_control, use.names = FALSE) != 0) ||
      any(vapply(grid, function(one) one[1L] != 0, logical(1)))
  ) {
    stop(
      "`control_position` requires a prediction with control at zero.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' @noRd
plot_control_layout <- function(
  prepared,
  control_position,
  x_breaks = NULL,
  ncol = NULL,
  xlim = NULL,
  draw_lines = TRUE
) {
  columns <- lapply(prepared$curves, function(one) seq_len(nrow(one)))
  grid <- unlist(lapply(prepared$curves, `[[`, "x"), use.names = FALSE)
  if (is.null(control_position)) {
    return(list(
      prepared = prepared,
      columns = columns,
      gap_end = NULL,
      xlim = plot_x_limits(xlim, grid)
    ))
  }
  if (any(vapply(prepared$curves, function(one) one$x[1L] != 0, logical(1)))) {
    stop(
      "`control_position` requires `xform` to preserve zero on the displayed axis.",
      call. = FALSE
    )
  }
  maximum <- min(vapply(prepared$curves, function(one) max(one$x), numeric(1)))
  if (control_position >= maximum) {
    stop(
      "`control_position` must be below the highest displayed grid value in every panel.",
      call. = FALSE
    )
  }
  axis_limits <- plot_x_limits(xlim, c(control_position, max(grid)))
  axis_limits[axis_limits == 0] <- control_position
  if (any(axis_limits <= 0) || axis_limits[1L] >= axis_limits[2L]) {
    stop(
      "`xlim` must increase from left to right and be positive after placing the zero control.",
      call. = FALSE
    )
  }
  values <- c(
    prepared$data$x,
    prepared$marks$estimate,
    prepared$marks$conf.low,
    prepared$marks$conf.high,
    prepared$tested_end,
    x_breaks
  )
  values <- values[is.finite(values)]
  if (any(values < 0)) {
    stop(
      "`control_position` requires non-negative concentrations and ticks.",
      call. = FALSE
    )
  }
  offending <- values[values > 0 & values <= control_position]
  if (length(offending)) {
    stop(
      "`control_position` is ",
      plot_reference_value(control_position),
      ", but the lowest positive observation, estimate, interval limit, tested range endpoint or requested tick ",
      "at or below it is ",
      plot_reference_value(min(offending)),
      ".",
      call. = FALSE
    )
  }
  automatic <- if (is.null(x_breaks)) {
    10^seq(floor(log10(control_position)), ceiling(log10(maximum)))
  } else {
    numeric()
  }
  nearest <- min(c(
    values[values > control_position],
    automatic[automatic > control_position],
    maximum
  ))
  panels <- length(prepared$curves)
  minimum <- 0.08 * min(panels, plot_ncol(ncol, panels))
  width <- diff(log(axis_limits))
  separation <- log(nearest / control_position) / width
  if (
    axis_limits[1L] <= control_position &&
      axis_limits[2L] >= nearest &&
      separation < minimum
  ) {
    stop(
      "`control_position` ",
      plot_reference_value(control_position),
      " leaves less than ",
      100 * minimum,
      "% of the visible log x-axis width before ",
      plot_reference_value(nearest),
      ".",
      call. = FALSE
    )
  }
  gap <- min(
    0.16 * log(maximum / control_position),
    0.75 * log(nearest / control_position)
  )
  gap_end <- control_position * exp(gap)
  # Both graphics systems can add ticks between decades.
  tick_min <- if (is.null(x_breaks) && axis_limits[1L] <= control_position) {
    control_position * exp(max(gap / 0.75, minimum * width))
  } else {
    gap_end
  }
  columns <- lapply(prepared$curves, function(one) which(one$x > gap_end))
  if (draw_lines && any(lengths(columns) < 2L)) {
    stop(
      "Drawing a curve or realisation requires at least two grid values ",
      "after the break in every panel. Lower `control_position` or use a finer grid.",
      call. = FALSE
    )
  }
  prepared$data$x[which(prepared$data$x == 0)] <- control_position
  for (name in c("estimate", "conf.low", "conf.high")) {
    prepared$marks[[name]][which(
      prepared$marks[[name]] == 0
    )] <- control_position
  }
  list(
    prepared = prepared,
    columns = columns,
    gap_end = gap_end,
    tick_min = tick_min,
    xlim = axis_limits
  )
}

#' @noRd
plot_control_breaks <- function(raw, control_position, tick_min) {
  raw <- raw[is.finite(raw) & raw >= tick_min * (1 - 1e-12)]
  raw <- sort(raw)
  raw <- raw[!duplicated(round(log10(raw), 8))]
  c(control_position, raw)
}

#' @noRd
plot_base_axis_break <- function(control_position, gap_end, xlim) {
  if (xlim[1L] > control_position || xlim[2L] < gap_end) {
    return(invisible(NULL))
  }
  usr <- graphics::par("usr")
  bottom <- if (graphics::par("ylog")) 10^usr[3L] else usr[3L]
  ratio <- gap_end / control_position
  graphics::segments(
    control_position * ratio^0.02,
    bottom,
    gap_end,
    bottom,
    col = "white",
    lwd = 4,
    xpd = TRUE
  )
  plt_bottom <- graphics::par("plt")[3L]
  y_low <- graphics::grconvertY(plt_bottom - 0.008, "nfc", "user")
  y_high <- graphics::grconvertY(plt_bottom + 0.008, "nfc", "user")
  for (fraction in c(0.4, 0.6)) {
    graphics::segments(
      control_position * ratio^(fraction - 0.04),
      y_low,
      control_position * ratio^(fraction + 0.04),
      y_high,
      xpd = TRUE
    )
  }
  invisible(NULL)
}

#' @noRd
plot_gg_axis_break <- function(p, control_position, gap_end, xlim) {
  if (xlim[1L] > control_position || xlim[2L] < gap_end) {
    return(p)
  }
  middle <- sqrt(control_position * gap_end)
  left_end <- control_position * (gap_end / control_position)^0.18
  # Keep -Inf outside aes() so a log response scale leaves the axis in place.
  axis_segment <- function(start, end) {
    ggplot2::geom_segment(
      data = data.frame(x = start, xend = end),
      ggplot2::aes(x = x, xend = xend),
      y = -Inf,
      yend = -Inf,
      linewidth = 0.4,
      inherit.aes = FALSE
    )
  }
  p +
    axis_segment(control_position, left_end) +
    axis_segment(gap_end, Inf) +
    ggplot2::geom_text(
      data = data.frame(x = middle),
      ggplot2::aes(x = x),
      y = -Inf,
      inherit.aes = FALSE,
      label = "//",
      vjust = 0,
      size = 3
    ) +
    ggplot2::theme(
      panel.border = ggplot2::element_blank(),
      axis.line.y.left = ggplot2::element_line(colour = "black")
    )
}

#' @noRd
plot_reference_label <- function(mark) {
  value_text <- plot_reference_value(mark$reference)
  paste0(
    if ("reference_label" %in% names(mark)) {
      mark$reference_label
    } else {
      mark$label
    },
    ": ",
    value_text
  )
}

#' @noRd
plot_reference_value <- function(value) {
  rounded <- signif(value, 3)
  if (rounded != 0 && (abs(rounded) < 1e-4 || abs(rounded) >= 1e5)) {
    return(formatC(rounded, digits = 2, format = "e"))
  }
  places <- if (rounded == 0) 2L else max(0L, 2L - floor(log10(abs(rounded))))
  sprintf(paste0("%.", places, "f"), rounded)
}

#' @noRd
plot_realisation_data <- function(x, prepared, realisations, columns) {
  do.call(
    rbind,
    lapply(seq_along(prepared$curves), function(i) {
      one <- prepared$curves[[i]]
      selected <- columns[[i]]
      data.frame(
        x = rep(one$x, times = length(realisations)),
        y = as.vector(t(x$curves[[i]][realisations, selected, drop = FALSE])),
        realisation = rep(realisations, each = length(selected)),
        panel = factor(
          rep(
            as.character(one$panel[1L]),
            length(selected) * length(realisations)
          ),
          levels = levels(one$panel)
        )
      )
    })
  )
}

#' @noRd
plot_estimate_colours <- function() {
  # palette.colors() names its colours only from R 4.4, so select by position.
  palette <- grDevices::palette.colors(palette = "Okabe-Ito")
  stats::setNames(
    palette[c(6L, 3L, 7L, 2L, 8L, 4L, 5L)],
    c(
      "EC10 decreasing",
      "EC50 decreasing",
      "NSEC decreasing",
      "NSEC increasing",
      "EC10 increasing",
      "EC50 increasing",
      "other"
    )
  )
}

#' @noRd
plot_ncol <- function(ncol, n) {
  if (is.null(ncol)) {
    return(ceiling(sqrt(n)))
  }
  if (
    !is.numeric(ncol) ||
      length(ncol) != 1L ||
      is.na(ncol) ||
      !is.finite(ncol) ||
      ncol < 1 ||
      ncol != as.integer(ncol)
  ) {
    stop("`ncol` must be a positive whole number.", call. = FALSE)
  }
  as.integer(ncol)
}

#' @noRd
plot_x_limits <- function(xlim, grid) {
  grid_range <- range(grid)
  if (is.null(xlim)) {
    return(grid_range)
  }
  if (is.logical(xlim) && length(xlim) == 2L && all(is.na(xlim))) {
    xlim <- as.numeric(xlim)
  }
  if (
    !is.numeric(xlim) ||
      length(xlim) != 2L ||
      any(is.infinite(xlim) | is.nan(xlim))
  ) {
    stop("`xlim` must contain two finite numbers or `NA`.", call. = FALSE)
  }
  xlim[is.na(xlim)] <- grid_range[is.na(xlim)]
  xlim
}

#' @noRd
plot_visible_marks <- function(marks, xlim) {
  range_x <- range(xlim)
  visible <- marks[
    is.finite(marks$estimate) &
      marks$estimate >= range_x[1] &
      marks$estimate <= range_x[2],
    ,
    drop = FALSE
  ]
  if ("reference_label" %in% names(visible)) {
    # Only visible references in the same panel can share a label.
    refs <- which(visible$metric == "nsec" & is.finite(visible$reference))
    for (i in refs) {
      same <- refs[
        visible$panel[refs] == visible$panel[i] &
          visible$reference[refs] == visible$reference[i] &
          visible$label[refs] == visible$label[i]
      ]
      if (length(same) < 2L || i != same[1L]) {
        next
      }
      if (length(unique(visible$reference_label[same])) > 1L) {
        visible$reference_label[i] <- paste0(
          visible$label[i],
          " (group and pooled)"
        )
      }
      visible$reference_label[same[-1L]] <- NA_character_
    }
  }
  visible
}

#' @noRd
plot_reset_margin_on_next_plot <- function(device, panel_plt) {
  # A lazy device argument would read whichever device is active at the next plot.
  force(device)
  force(panel_plt)
  reset <- function() {
    remove_reset <- function() {
      hooks <- base::getHook("before.plot.new")
      hooks <- Filter(function(hook) !identical(hook, reset), hooks)
      base::setHook(
        "before.plot.new",
        if (length(hooks)) hooks else NULL,
        "replace"
      )
    }
    if (!device %in% grDevices::dev.list()) {
      remove_reset()
      return(invisible(NULL))
    }
    if (grDevices::dev.cur() != device) {
      return(invisible(NULL))
    }
    # Keep the drawn panel for low-level marks, then clear its plt before the next frame.
    if (isTRUE(all.equal(unname(graphics::par("plt")), unname(panel_plt)))) {
      graphics::par(mar = graphics::par("mar"))
    }
    remove_reset()
    invisible(NULL)
  }
  base::setHook("before.plot.new", reset, "prepend")
  invisible(NULL)
}

#' @noRd
plot_legend_columns <- function(
  rows,
  position,
  width,
  max_columns = 2L,
  cex = 0.8
) {
  if (!position %in% c("bottom", "top")) {
    return(1L)
  }
  text_width <- graphics::strwidth(rows$label, units = "inches", cex = cex)
  for (columns in seq.int(min(max_columns, nrow(rows)), 1L)) {
    key_rows <- ceiling(nrow(rows) / columns)
    if ((columns - 1L) * key_rows >= nrow(rows)) {
      next
    }
    column_width <- vapply(
      seq_len(columns),
      function(i) {
        from <- (i - 1L) * key_rows + 1L
        to <- min(i * key_rows, nrow(rows))
        max(text_width[from:to])
      },
      numeric(1)
    )
    # Each column needs a line sample and gaps totalling about 0.55 inches at cex 0.8.
    if (sum(column_width) + 0.55 * cex / 0.8 * columns < width) {
      return(columns)
    }
  }
  1L
}

#' @noRd
plot_legend_margin <- function(
  rows,
  position,
  cex = 0.8,
  width = graphics::par("din")[1],
  max_columns = 2L
) {
  line_height <- graphics::par("csi")
  if (position %in% c("bottom", "top")) {
    key_rows <- ceiling(
      nrow(rows) /
        plot_legend_columns(
          rows,
          position,
          width,
          max_columns = max_columns,
          cex = cex
        )
    )
    text_height <- max(graphics::strheight(
      rows$label,
      units = "inches",
      cex = cex
    ))
    # Legend rows have 1.5 line spacing and half a line of padding.
    return(ceiling(((1.5 * key_rows + 0.5) * text_height + 0.1) / line_height))
  }
  text_width <- max(graphics::strwidth(rows$label, units = "inches", cex = cex))
  # Side keys need about 0.6 inches for their line sample and gaps.
  ceiling((text_width + 0.6 * cex / 0.8 + 0.1) / line_height)
}

#' @noRd
plot_xlab <- function(x, xform) {
  if (identical(xform, identity)) {
    x$meta$x_var
  } else {
    sub("^log_", "", x$meta$x_var)
  }
}

#' @noRd
plot_base_label <- function(row) {
  metric <- if (row$metric == "ecx" && is.finite(row$proportion)) {
    paste0("EC", format(100 * row$proportion, trim = TRUE, scientific = FALSE))
  } else {
    toupper(row$metric)
  }
  paste(metric, row$direction)
}

#' @noRd
plot_row_labels <- function(rows) {
  base <- vapply(
    seq_len(nrow(rows)),
    function(i) plot_base_label(rows[i, ]),
    character(1)
  )
  type <- ifelse(is.na(rows$type), "unspecified", rows$type)
  multiple_types <- vapply(
    base,
    function(label) length(unique(type[base == label])) > 1L,
    logical(1)
  )
  ifelse(multiple_types, paste0(base, " (", type, ")"), base)
}

#' @noRd
plot_row_colours <- function(rows) {
  base <- vapply(
    seq_len(nrow(rows)),
    function(i) plot_base_label(rows[i, ]),
    character(1)
  )
  type <- ifelse(is.na(rows$type), "", rows$type)
  key <- paste(base, type, sep = "|")
  unique_key <- unique(key)
  key_base <- base[match(unique_key, key)]
  palette <- plot_estimate_colours()
  if (length(unique_key) > length(palette)) {
    stop(
      "Too many metric, direction and type combinations for the Okabe-Ito palette.",
      call. = FALSE
    )
  }
  colours <- stats::setNames(rep(NA_character_, length(unique_key)), unique_key)
  for (label in intersect(unique(key_base), names(palette))) {
    colours[unique_key[match(label, key_base)]] <- palette[[label]]
  }
  remaining <- setdiff(unname(palette), unname(colours[!is.na(colours)]))
  colours[is.na(colours)] <- remaining[seq_len(sum(is.na(colours)))]
  vapply(key, function(k) colours[[k]], character(1))
}

#' @noRd
prepare_toxval_plot <- function(
  x,
  estimates,
  data,
  xform,
  prob_vals,
  panel_labels = NULL,
  include_pool = FALSE
) {
  if (!inherits(x, "toxval_pred")) {
    stop("`x` must be a toxval_pred.", call. = FALSE)
  }
  if (!is.function(xform)) {
    stop("`xform` must be a function.", call. = FALSE)
  }
  if (
    !is.numeric(prob_vals) ||
      length(prob_vals) != 3L ||
      anyNA(prob_vals) ||
      any(prob_vals < 0 | prob_vals > 1) ||
      !(prob_vals[2] < prob_vals[1] && prob_vals[1] < prob_vals[3])
  ) {
    stop(
      "`prob_vals` must contain centre, lower and upper probabilities.",
      call. = FALSE
    )
  }
  xx <- lapply(seq_along(x$curves), function(i) xform(curve_grid(x, i)))
  if (
    any(vapply(
      seq_along(xx),
      function(i) {
        !is.numeric(xx[[i]]) ||
          length(xx[[i]]) != length(curve_grid(x, i)) ||
          any(!is.finite(xx[[i]])) ||
          any(diff(xx[[i]]) <= 0)
      },
      logical(1)
    ))
  ) {
    stop("`xform` must give finite, increasing grid values.", call. = FALSE)
  }
  keys <- x$keys
  key_cols <- names(keys)
  default_labels <- if (!length(key_cols)) {
    "Curve"
  } else {
    apply(keys, 1, paste, collapse = " / ")
  }
  if (is.null(panel_labels)) {
    panel_labels <- default_labels
  }
  if (
    !is.character(panel_labels) ||
      length(panel_labels) != nrow(keys) ||
      anyNA(panel_labels) ||
      anyDuplicated(panel_labels) ||
      any(!nzchar(panel_labels))
  ) {
    stop(
      "`panel_labels` must give one unique nonempty label per curve.",
      call. = FALSE
    )
  }
  panel <- factor(panel_labels, levels = panel_labels)
  curves <- lapply(seq_along(x$curves), function(i) {
    q <- curve_quantiles(x$curves[[i]], prob_vals)
    data.frame(
      x = xx[[i]],
      median = q[1, ],
      lower = q[2, ],
      upper = q[3, ],
      panel = factor(as.character(panel[i]), levels = levels(panel))
    )
  })
  obs <- data.frame(
    x = numeric(),
    y = numeric(),
    panel = factor(levels = levels(panel))
  )
  if (!is.null(data)) {
    if (
      !is.data.frame(data) ||
        !all(c("x", "y", key_cols) %in% names(data)) ||
        !is.numeric(data$x) ||
        !is.numeric(data$y)
    ) {
      stop(
        "`data` needs numeric `x` and `y` and the curve descriptor columns.",
        call. = FALSE
      )
    }
    obs <- do.call(
      rbind,
      lapply(seq_along(curves), function(i) {
        keep <- rep(TRUE, nrow(data))
        for (col in key_cols) {
          keep <- keep &
            as.character(data[[col]]) == as.character(keys[[col]][i])
        }
        data.frame(
          x = data$x[keep],
          y = data$y[keep],
          panel = factor(
            rep(as.character(panel[i]), sum(keep)),
            levels = levels(panel)
          )
        )
      })
    )
  }
  marks <- data.frame(
    metric = character(),
    direction = character(),
    type = character(),
    estimate = numeric(),
    conf.low = numeric(),
    conf.high = numeric(),
    reference = numeric(),
    label = character(),
    colour = character(),
    censored_limit = logical(),
    panel = factor(levels = levels(panel))
  )
  if (include_pool) {
    marks$reference_label <- character()
  }
  if (!is.null(estimates)) {
    if (!is.list(estimates) || inherits(estimates, "toxval")) {
      estimates <- list(estimates)
    }
    if (
      !length(estimates) ||
        !all(vapply(estimates, inherits, logical(1), "toxval"))
    ) {
      stop(
        "`estimates` must be toxval results or a list of them.",
        call. = FALSE
      )
    }
    for (i in seq_along(estimates)) {
      if (!all(estimates[[i]]$metric %in% c("ecx", "nsec"))) {
        stop(
          "`estimates` must contain only ecx or nsec results to plot concentrations.",
          call. = FALSE
        )
      }
      settings <- attr(estimates[[i]], "settings")
      mismatch <- character()
      for (name in c("source_class", "resolution", "n_realisation")) {
        expected <- if (name == "resolution") {
          max(x$meta$resolution)
        } else {
          x$meta[[name]]
        }
        if (!isTRUE(all.equal(settings[[name]], expected))) {
          mismatch <- c(mismatch, name)
        }
      }
      expected_extrapolate <- if (is.null(x$meta$x_original_range)) {
        NULL
      } else if (is.list(x$meta$x_range)) {
        max(vapply(x$meta$x_range, `[[`, numeric(1), 2L))
      } else {
        x$meta$x_range[2]
      }
      if (!isTRUE(all.equal(settings$extrapolate, expected_extrapolate))) {
        mismatch <- c(mismatch, "extrapolate")
      }
      if (length(mismatch)) {
        warning(
          "`estimates[[",
          i,
          "]]` settings differ from `x$meta`: ",
          paste(mismatch, collapse = ", "),
          ".",
          call. = FALSE
        )
      }
    }
    rows <- do.call(
      rbind,
      lapply(estimates, function(e) {
        d <- as.data.frame(e)
        for (col in c(
          "reference",
          "pool",
          "censored",
          "proportion",
          "type",
          key_cols
        )) {
          if (!col %in% names(d)) {
            d[[col]] <- switch(
              col,
              pool = "none",
              censored = 0,
              proportion = NA_real_,
              reference = NA_real_,
              type = NA_character_,
              NA_character_
            )
          }
        }
        d[c(
          "metric",
          "direction",
          "type",
          "estimate",
          "conf.low",
          "conf.high",
          "reference",
          "pool",
          "censored",
          "proportion",
          key_cols
        )]
      })
    )
    row_colours <- plot_row_colours(rows)
    row_labels <- plot_row_labels(rows)
    reference_row_labels <- row_labels
    if (include_pool) {
      for (label in unique(row_labels)) {
        same <- row_labels == label &
          rows$metric == "nsec" &
          is.finite(rows$reference) &
          is.finite(rows$estimate)
        if (any(rows$pool[same] == "none") && any(rows$pool[same] != "none")) {
          reference_row_labels[same & rows$pool != "none"] <- paste0(
            label,
            " (pooled)"
          )
        }
      }
    }
    unmatched <- integer()
    outside <- which(
      is.finite(rows$estimate) &
        (rows$estimate < min(unlist(xx)) | rows$estimate > max(unlist(xx)))
    )
    if (length(outside)) {
      warning(
        "Estimate rows outside the prediction grid: ",
        paste(outside, collapse = ", "),
        ". Check `xform`.",
        call. = FALSE
      )
    }
    for (i in seq_len(nrow(rows))) {
      row <- rows[i, ]
      matched <- integer()
      for (j in seq_along(curves)) {
        same <- TRUE
        for (col in key_cols) {
          if (col == "group" && row$pool != "none") {
            next
          }
          if (
            is.na(row[[col]]) ||
              as.character(row[[col]]) != as.character(keys[[col]][j])
          ) {
            same <- FALSE
          }
        }
        if (same) matched <- c(matched, j)
      }
      if (!length(matched)) {
        unmatched <- c(unmatched, i)
      }
      if (!is.finite(row$estimate)) {
        next
      }
      for (j in matched) {
        end <- max(xx[[j]])
        censored_limit <- is.finite(row$conf.high) &&
          abs(row$conf.high - end) <= 1e-8 * max(1, abs(end)) &&
          isTRUE(row$censored > 0)
        entry <- list(
          row$metric,
          row$direction,
          row$type,
          row$estimate,
          row$conf.low,
          row$conf.high,
          row$reference,
          row_labels[i],
          row_colours[i],
          censored_limit,
          panel[j]
        )
        if (include_pool) {
          entry <- c(entry, list(reference_row_labels[i]))
        }
        marks[nrow(marks) + 1L, ] <- entry
      }
    }
    if (length(unmatched)) {
      warning(
        "Estimate rows match no prediction panel: ",
        paste(unmatched, collapse = ", "),
        ". Check `group` and `response`.",
        call. = FALSE
      )
    }
  }
  tested_end <- if (!is.null(x$meta$x_original_range)) {
    if (is.list(x$meta$x_original_range)) {
      vapply(
        x$meta$x_original_range,
        function(range) xform(range[2]),
        numeric(1)
      )
    } else {
      rep(xform(x$meta$x_original_range[2]), length(x$curves))
    }
  } else {
    NULL
  }
  list(curves = curves, data = obs, marks = marks, tested_end = tested_end)
}

utils::globalVariables(c(
  "x",
  "y",
  "median",
  "lower",
  "upper",
  "panel",
  "conf.low",
  "conf.high",
  "limit",
  "estimate",
  "label",
  "xintercept",
  "xend",
  "reference",
  "realisation"
))
