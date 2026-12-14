#' Plot predicted toxicity curves and estimates
#'
#' `plot()` uses base graphics. `ggplot2::autoplot()` returns a ggplot object
#' that can receive further layers. Each curve has one panel. The curve and
#' band are summaries of its realisations at every grid value.
#'
#' A solid coloured vertical line is an estimate. Its interval is shaded when
#' `interval = "band"`; dashed limits show a censored interval or an interval
#' drawn with `interval = "lines"`. A dotted horizontal line is the NSEC
#' reference, and a grey dotted vertical line ends the tested range when the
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
#' before calling [toxval_predict()]. A base plot with a grid starting at zero
#' cannot use `log = "x"`; use a ggplot scale such as
#' `scales::pseudo_log_trans()` on the `autoplot()` result instead.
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
#'   uses the matching end of the prediction grid. `autoplot()` uses Cartesian
#'   limits. A later `coord_cartesian()` replaces those limits but does not
#'   change which estimates are drawn.
#' @param data_style `"muted"` draws translucent grey observations;
#'   `"black"` draws solid black observations.
#' @param xlab,ylab Axis labels. The default predictor label drops a leading
#'   `log_` when `xform` is applied.
#' @param ylim,log,main Base graphics axes and title. A single curve has
#'   no panel title or ggplot facet strip by default.
#' @param ... Further base graphical arguments for `plot()`; unused for
#'   `autoplot()`.
#' @return `plot()` returns `x` invisibly. `autoplot()` returns a ggplot object.
#' @seealso [toxval_predict()]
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
  ...
) {
  curve <- match.arg(curve)
  interval <- match.arg(interval)
  reference <- match.arg(reference)
  legend <- match.arg(legend)
  data_style <- match.arg(data_style)
  prepared <- prepare_toxval_plot(
    x,
    estimates,
    data,
    xform,
    prob_vals,
    panel_labels
  )
  n <- length(prepared$curves)
  ncol <- plot_ncol(ncol, n)
  plot_xlim <- plot_x_limits(
    xlim,
    unlist(lapply(prepared$curves, `[[`, "x"), use.names = FALSE)
  )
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
  y_ranges <- lapply(seq_len(n), function(i) {
    panel <- prepared$curves[[i]]$panel[1]
    obs <- prepared$data[prepared$data$panel == panel, , drop = FALSE]
    marks <- visible[visible$panel == panel, , drop = FALSE]
    range(
      c(
        prepared$curves[[i]]$lower,
        prepared$curves[[i]]$upper,
        obs$y,
        if (reference != "none") marks$reference
      ),
      finite = TRUE
    )
  })
  shared_y <- range(unlist(y_ranges))
  for (i in seq_len(n)) {
    one <- prepared$curves[[i]]
    panel <- one$panel[1]
    obs <- prepared$data[prepared$data$panel == panel, , drop = FALSE]
    marks <- visible[visible$panel == panel, , drop = FALSE]
    graphics::plot.default(
      one$x,
      one$median,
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
      xaxt = if (is.null(x_breaks)) "s" else "n",
      ...
    )
    if (n == 1L && draw_legend) {
      panel_plt <- graphics::par("plt")
    }
    if (!is.null(x_breaks)) {
      graphics::axis(1, at = x_breaks, labels = signif(x_breaks, 3))
    }
    usr <- graphics::par("usr")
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
        c(one$x, rev(one$x)),
        c(one$lower, rev(one$upper)),
        col = grDevices::adjustcolor("grey50", alpha.f = 0.3),
        border = NA
      )
    }
    if (curve != "none") {
      graphics::lines(one$x, one$median, lwd = 2)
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
  prepared <- prepare_toxval_plot(
    object,
    estimates,
    data,
    xform,
    prob_vals,
    panel_labels
  )
  curves <- do.call(rbind, prepared$curves)
  marks <- prepared$marks
  plot_xlim <- plot_x_limits(xlim, curves$x)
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
    }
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
  if (!is.null(x_breaks)) {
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
  if (draw_legend) {
    p <- p +
      ggplot2::labs(colour = NULL) +
      ggplot2::theme(legend.position = legend)
  }
  p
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
  marks[
    is.finite(marks$estimate) &
      marks$estimate >= range_x[1] &
      marks$estimate <= range_x[2],
    ,
    drop = FALSE
  ]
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
  panel_labels = NULL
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
    q <- apply(
      x$curves[[i]],
      2,
      stats::quantile,
      probs = prob_vals,
      na.rm = TRUE
    )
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
        marks[nrow(marks) + 1L, ] <- list(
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
  "reference"
))
