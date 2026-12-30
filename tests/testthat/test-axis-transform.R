library(grid)
library(ggplot2)
library(ggbreak)

## A transformed axis, e.g. `scale_y_log10()`, stores its breaks in transformed
## units, so the ends of the subplot intervals have to be mapped back one by one.
## `grid.draw.ggcut()` applied the inverse of the transform to the whole list of
## intervals instead, which failed with
## "non-numeric argument to binary operator" as soon as a cut was combined with a
## transform.  `scale_x_break()` and `scale_wrap()` always did it element-wise.

set.seed(1)
dat <- data.frame(x = rnorm(200, 10, 3), y = rnorm(200, 10, 3))

## the labels of one axis may live in a single text grob that carries the whole
## vector, so collect `grob$label` as a vector rather than one element
axis_tick_labels <- function(plot, side = 'l') {
  g <- grid.force(ggplotGrob(suppressMessages(grid.draw(plot, recording = FALSE))))
  out <- character()
  walk <- function(grob, path = '') {
    if (inherits(grob, 'text') && grepl(paste0('/axis-', side, '-'), path) &&
        !is.null(grob$label)) {
      out <<- c(out, as.character(grob$label))
    }
    if (inherits(grob, 'gTree') && length(grob$children) > 0) {
      for (i in seq_along(grob$children)) {
        walk(grob$children[[i]], paste0(path, '/', names(grob$children)[i]))
      }
    }
  }
  walk(g)
  out[nzchar(out)]
}

draw <- function(plot) suppressMessages(grid.draw(plot, recording = FALSE))

test_that('a cut works on a transformed axis', {
  log_y <- ggplot(dat, aes(x, y)) + geom_point() + scale_y_log10()
  log_x <- ggplot(dat, aes(x, y)) + geom_point() + scale_x_log10()

  expect_silent(draw(log_y + scale_y_cut(8)))
  expect_silent(draw(log_x + scale_x_cut(10)))
  expect_silent(draw(log_y + scale_y_cut(c(4, 8), which = 1:3,
                                         scales = c(2, 1, 2))))
  expect_silent(draw(log_x + scale_x_cut(c(8, 12), which = 2)))
})

test_that('the cut of a transformed axis keeps the ticks of the transform', {
  log_y <- ggplot(dat, aes(x, y)) + geom_point() + scale_y_log10()

  ## the panel of a cut ends exactly at the cut point, so the log axis of the
  ## subplot carries it as a tick; before the fix nothing was drawn at all
  labels <- axis_tick_labels(log_y + scale_y_cut(8))
  expect_true('8' %in% labels)
  expect_true(length(labels) >= 4)
  expect_false(any(grepl('^[0-9]+[.][0-9]+$', labels)))
})

test_that('breaks and wraps still work on a transformed axis', {
  log_y <- ggplot(dat, aes(x, y)) + geom_point() + scale_y_log10()
  log_x <- ggplot(dat, aes(x, y)) + geom_point() + scale_x_log10()

  expect_silent(draw(log_y + scale_y_break(c(7, 13))))
  expect_silent(draw(log_x + scale_x_break(c(8, 12))))
  expect_silent(draw(log_y + scale_wrap(2)))
  expect_silent(draw(log_x + scale_wrap(2)))
})

find_inner_assembled <- function(p) {
  outer <- ggplotGrob(p)
  panel <- outer$grobs[[which(outer$layout$name == "panel")[1]]]
  walk <- function(g) {
    if (inherits(g, "gtable")) {
      if (sum(grepl("^panel-[0-9]+$", g$layout$name)) >= 2) return(g)
      for (ch in g$grobs) {
        r <- walk(ch)
        if (!is.null(r)) return(r)
      }
    } else if (inherits(g, "gTree")) {
      for (ch in g$children) {
        r <- walk(ch)
        if (!is.null(r)) return(r)
      }
    }
    NULL
  }
  walk(panel)
}

test_that('scale_y_reverse() and scale_x_reverse() preserve positive break space and bridge support', {
  d_rev <- data.frame(x = c(0, 4), y = c(0, 40))

  ## Reversed y-axis: top window is [0, 10], bottom window is [30, 40];
  ## margin swap previously zeroed both adjacent margins so the gap collapsed to 0 mm.
  p_yrev <- ggplot(d_rev, aes(x, y)) + geom_line() +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_reverse() +
    scale_y_break(c(10, 30), space = 0.4, expand = FALSE, bridge = TRUE)
  gt_y <- find_inner_assembled(p_yrev)
  expect_false(is.null(gt_y))
  pan_y <- gt_y$layout[grepl("^panel-[0-9]+$", gt_y$layout$name), ]
  pan_y <- pan_y[order(pan_y$t), ]
  gap_rows <- seq(pan_y$b[1] + 1L, pan_y$t[2] - 1L)
  gap_y_mm <- sum(convertHeight(gt_y$heights[gap_rows], "mm", valueOnly = TRUE))
  expect_gt(gap_y_mm, 3.5)
  ## Bridge grob is inserted in the gap on reversed y-axis as well (bottom [30,40] -> top [0,10])
  b_y <- gt_y$grobs[grep("^ggbreak-bridge-", gt_y$layout$name)]
  expect_length(b_y, 1)
  expect_equal(sort(c(as.numeric(b_y[[1]]$x0), as.numeric(b_y[[1]]$x1))), c(0.25, 0.75), tolerance = 1e-6)

  ## Reversed x-axis: left window is [30, 40], right window is [0, 10]
  p_xrev <- ggplot(d_rev, aes(y, x)) + geom_line() +
    scale_y_continuous(expand = c(0, 0)) +
    scale_x_reverse() +
    scale_x_break(c(10, 30), space = 0.4, expand = FALSE, bridge = TRUE)
  gt_x <- find_inner_assembled(p_xrev)
  expect_false(is.null(gt_x))
  pan_x <- gt_x$layout[grepl("^panel-[0-9]+$", gt_x$layout$name), ]
  pan_x <- pan_x[order(pan_x$l), ]
  gap_cols <- seq(pan_x$r[1] + 1L, pan_x$l[2] - 1L)
  gap_x_mm <- sum(convertWidth(gt_x$widths[gap_cols], "mm", valueOnly = TRUE))
  expect_gt(gap_x_mm, 3.5)
  b_x <- gt_x$grobs[grep("^ggbreak-bridge-", gt_x$layout$name)]
  expect_length(b_x, 1)
})

test_that('multi-break ticklabels stay isolated per window and do not mutate caller plot scales', {
  d_multi <- data.frame(x = 1:6, y = c(1, 5, 22, 28, 110, 190))
  base_scale <- scale_y_continuous(breaks = c(0, 5, 10))
  p0 <- ggplot(d_multi, aes(x, y)) + geom_point() + base_scale
  orig_breaks <- p0$scales$get_scales("y")$breaks

  pb <- p0 +
    scale_y_break(c(10, 20), ticklabels = c(22, 28)) +
    scale_y_break(c(30, 100), ticklabels = c(120, 180))

  labels <- axis_tick_labels(pb, side = "l")
  ## Earlier windows keep their own ticklabels instead of being overwritten by the last break
  expect_true(all(c("5", "22", "28", "120", "180") %in% labels))
  ## Caller's original plot scale ggproto object was never mutated in place
  expect_identical(p0$scales$get_scales("y")$breaks, orig_breaks)
  expect_identical(pb$scales$get_scales("y")$breaks, orig_breaks)
})
