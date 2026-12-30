#' @importFrom grid grid.draw
#' @method grid.draw ggbreak
#' @importFrom ggplotify as.ggplot
#' @importFrom ggplot2 coord_cartesian
#' @importFrom ggplot2 xlab
#' @importFrom ggplot2 ylab
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 element_blank
#' @importFrom aplot plot_list
#' @importFrom stats setNames

## A plot can carry more than one of the scales `ggbreak` adds, because each of
## them is recorded in the class of the plot.  Only two combinations of them can
## be drawn: a break on the x axis together with a break on the y axis
## (`render_dual_break()`), and a single scale on one axis.  Every other
## combination used to reach `aplot::plot_list()` with the second class still on
## the subplots, and `plot_list()` *draws* a plot that still carries one of these
## classes -- `ggfun::is.ggbreak()` is TRUE for all three of them, so it calls
## `ggbreak2ggplot()` on it -- instead of treating it as a plain plot.  The
## figure came out as a rendering of one scale nested inside the windows of the
## other, announced by nothing but a "Coordinate system already present"
## message: a wrong figure, and a silently wrong one.  Say what is supported
## instead, see #31.
check_scale_combination <- function(plot, drawn) {
    other <- setdiff(intersect(class(plot), ggbreak_scale_class), drawn)
    if (!length(other)) {
        return(invisible(NULL))
    }
    abort(c(
        paste0(scale_label(plot, drawn), " cannot be combined with ",
               scale_label(plot, other[1L]), "."),
        i = paste0("A plot can be broken on both axes (`scale_x_break()` with ",
                   "`scale_y_break()`) and one axis can be cut, but a ",
                   "wrapping, breaking or cutting scale cannot be used ",
                   "together with a different one of them.")
    ))
}

ggbreak_scale_class <- c("ggbreak", "ggwrap", "ggcut")

## The scale a class stands for, written the way the user wrote it.
scale_label <- function(plot, cls) {
    if (identical(cls, "ggwrap")) {
        return("`scale_wrap()`")
    }
    if (identical(cls, "ggcut")) {
        axis <- attr(plot, "axis_cut")$axis
        return(paste0("`scale_", if (is.null(axis)) "x" else axis, "_cut()`"))
    }
    if (is.null(attr(plot, "axis_break_x"))) "`scale_y_break()`" else "`scale_x_break()`"
}

## Dual-axis break rendering: creates an Nx * Ny 2D grid of subplots
render_dual_break <- function(x, axis_break_x, axis_break_y, gb = NULL) {
    if (is.null(gb)) {
        gb <- ggplot2::ggplot_build(x)
    }
    coord_fun <- check_coord_flip(plot = x)
    is_flip <- identical(coord_fun, "coord_flip")

    # Process x-axis breaks
    xb <- extract_axis_break(object = axis_break_x)
    rng_x <- ggrange2(plot = x, var = "x", gb = gb)
    res_x <- combine_range(xb$breaks, rng_x, xb$scales, xb$ticklabs, bridges = xb$bridges)
    x_breaks <- res_x$breaks
    x_bridges <- res_x$bridges
    x_relrange <- compute_relative_range(breaks = x_breaks, scales = res_x$scales, rng = rng_x)
    if (!rng_x$flagrev %in% c("identity", "reverse")) {
        x_breaks <- lapply(x_breaks, function(i) rng_x$inversefun(i))
    }

    # Process y-axis breaks
    yb <- extract_axis_break(object = axis_break_y)
    rng_y <- ggrange2(plot = x, var = "y", gb = gb)
    res_y <- combine_range(yb$breaks, rng_y, yb$scales, yb$ticklabs, bridges = yb$bridges)
    y_breaks <- res_y$breaks
    y_bridges <- res_y$bridges
    y_relrange <- compute_relative_range(breaks = y_breaks, scales = res_y$scales, rng = rng_y)
    if (!rng_y$flagrev %in% c("identity", "reverse")) {
        y_breaks <- lapply(y_breaks, function(i) rng_y$inversefun(i))
    }

    if (is_flip) {
        ## Under coord_flip(), x is vertical (rows, top-to-bottom) and y is horizontal (columns, left-to-right)
        x_breaks <- rev(x_breaks)
        x_relrange <- rev(x_relrange)
        row_bridges <- rev(x_bridges)
        col_bridges <- y_bridges
        ncol_grid <- length(y_breaks)
        nrow_grid <- length(x_breaks)
        col_widths <- y_relrange
        row_heights <- x_relrange
        margin_col <- yb$space
        margin_row <- xb$space
        rev_col <- rng_y$flagrev
        rev_row <- rng_x$flagrev
    } else {
        # Reverse y for top-to-bottom layout (high values at top)
        y_breaks <- rev(y_breaks)
        y_relrange <- rev(y_relrange)
        col_bridges <- x_bridges
        row_bridges <- rev(y_bridges)
        ncol_grid <- length(x_breaks)
        nrow_grid <- length(y_breaks)
        col_widths <- x_relrange
        row_heights <- y_relrange
        margin_col <- xb$space
        margin_row <- yb$space
        rev_col <- rng_x$flagrev
        rev_row <- rng_y$flagrev
    }

    # Handle labels
    totallabs <- extract_totallabs(plot = x)
    if (length(totallabs) > 0) {
        x <- .remove_axis_lab(x, totallabs)
    }

    # A label belongs to the cell that holds its point, see #35
    x <- release_repel_labels(x, "x")
    x <- release_repel_labels(x, "y")

    # Clone ScalesList and modified Scale ggproto objects so caller's input plot is never mutated
    x <- clone_plot_scales(x)
    expand_x <- convert_expand(xb$expand)
    expand_y <- convert_expand(yb$expand)
    scaleind_x <- find_scale_index(x, "x")
    scaleind_y <- find_scale_index(x, "y")
    if (!is.null(scaleind_x)) {
        sc_x <- copy_ggproto(x$scales$scales[[scaleind_x]])
        sc_x$expand <- expand_x
        x$scales$scales[[scaleind_x]] <- sc_x
    } else {
        x <- suppressMessages(x + auto_axis_scale(x, "x", expand_x, gb = gb))
    }
    if (!is.null(scaleind_y)) {
        sc_y <- copy_ggproto(x$scales$scales[[scaleind_y]])
        sc_y$expand <- expand_y
        x$scales$scales[[scaleind_y]] <- sc_y
    } else {
        x <- suppressMessages(x + auto_axis_scale(x, "y", expand_y, gb = gb))
    }

    manual_guide <- .extract_manual_guide_box(x, gb = gb)
    legendpos <- if (!is.null(manual_guide)) theme(legend.position = "none") else check_legend_position(plot = x)
    other_coord_args <- list()

    # Build 2D grid: row-major order (top-to-bottom, left-to-right)
    plots <- vector("list", ncol_grid * nrow_grid)
    idx <- 0L
    for (row_i in seq_len(nrow_grid)) {
        row_type <- if (nrow_grid == 1L) "first"
                    else if (row_i == 1L) "last"       # top row
                    else if (row_i == nrow_grid) "first" # bottom row
                    else "other"

        for (col_j in seq_len(ncol_grid)) {
            col_type <- if (ncol_grid == 1L) "first"
                        else if (col_j == 1L) "first"      # left column
                        else if (col_j == ncol_grid) "last"  # right column
                        else "other"

            idx <- idx + 1L
            te <- subplot_theme_2d(
                plot = x,
                col_type = col_type, row_type = row_type,
                margin_x = margin_col, margin_y = margin_row,
                rev_x = rev_col, rev_y = rev_row
            )

            xlim_cell <- if (is_flip) c(x_breaks[[row_i]][1], x_breaks[[row_i]][2]) else c(x_breaks[[col_j]][1], x_breaks[[col_j]][2])
            ylim_cell <- if (is_flip) c(y_breaks[[col_j]][1], y_breaks[[col_j]][2]) else c(y_breaks[[row_i]][1], y_breaks[[row_i]][2])

            plots[[idx]] <- suppressMessages(
                x + do.call(coord_fun, c(list(xlim = xlim_cell, ylim = ylim_cell), other_coord_args)) + te
            )
        }
    }

    g <- plot_list(
        gglist = setNames(plots, NULL),
        ncol = ncol_grid, nrow = nrow_grid,
        widths = col_widths,
        heights = row_heights,
        guides = if (!is.null(manual_guide)) NULL else "collect",
        output = "patchwork"
    ) & legendpos

    newxlab <- if (is_flip) totallabs$y else totallabs$x
    newylab <- if (is_flip) totallabs$x else totallabs$y
    totallabs$x <- NULL
    totallabs$y <- NULL

    g <- blank_patch_background(g)
    if (any(col_bridges)) {
        g <- add_line_bridges(g, "col", bridges = col_bridges)
    }
    if (any(row_bridges)) {
        g <- add_line_bridges(g, "row", bridges = row_bridges)
    }
    gaps <- if (is_flip) {
        c(if (!is.null(yb$symbol)) "col", if (!is.null(xb$symbol)) "row")
    } else {
        c(if (!is.null(xb$symbol)) "col", if (!is.null(yb$symbol)) "row")
    }
    g <- add_break_marks(g, x, gaps)
    if (!is.null(manual_guide)) {
        g <- add_facet_guide_box(g, manual_guide)
    }
    hl <- hoist_bottom_axis_title(g, x, newxlab)
    g <- hl$plot
    newxlab <- hl$label

    g <- ggplotify::as.ggplot(g) + xlab(newxlab) + ylab(newylab)
    g <- set_label(g, totallabs = totallabs, p2 = x)

    return(g)
}

## Break a discrete axis.
render_discrete_break <- function(x, axis_break, gb = NULL){
    axis_breaks <- extract_axis_break(object = axis_break)
    axis   <- axis_breaks$axis
    breaks <- axis_breaks$breaks

    if (is.null(gb)) {
        gb <- ggplot2::ggplot_build(x)
    }
    levels <- ggrange2(plot = x, var = axis, gb = gb)$axis_range
    idx <- discrete_break_index(breaks, levels)

    render_discrete_panels(
        x        = x,
        axis     = axis,
        idx      = idx,
        margin   = axis_breaks$space,
        marks    = !is.null(axis_breaks$symbol),
        relrange = discrete_relative_range(idx, axis_breaks$scales),
        gb       = gb
    )
}

## Lay out the panels of a discrete axis.  `idx` holds, for every panel, the
## positions of the levels it shows, in the order in which they are drawn.
render_discrete_panels <- function(x, axis, idx, margin, marks = FALSE, relrange, gb = NULL){
    nbreaks <- length(idx)
    if (is.null(gb)) {
        gb <- ggplot2::ggplot_build(x)
    }
    levels <- ggrange2(plot = x, var = axis, gb = gb)$axis_range
    coord_fun <- check_coord_flip(plot = x)
    totallabs <- extract_totallabs(plot = x)
    if (length(totallabs) > 0){
        x <- .remove_axis_lab(x, totallabs)
    }
    x <- clone_plot_scales(x)

    ## a discrete axis has no `reverse` transform; `flagrev` is NULL for it and
    ## `subplot_theme()` only compares it against "reverse"
    gg <- lapply(seq_len(nbreaks), function(i){
        type <- if (i == 1) "first" else if (i == nbreaks) "last" else "other"
        suppressMessages(
            split_discrete_scale(levels[idx[[i]]], plot = x, axis = axis, gb = gb) +
            subplot_theme(plot = x, axis = axis, type = type, margin = margin,
                          rev = "")
        )
    })

    ## the panel holding the first levels is the leftmost one, or the bottom one
    ## for a vertical axis, which is what `coord_flip()` turns the x axis into
    vertical <- (axis == "y" && coord_fun == "coord_cartesian") ||
                (axis == "x" && coord_fun == "coord_flip")
    if (vertical){
        gg <- rev(gg)
        relrange <- rev(relrange)
    }

    manual_guide <- .extract_manual_guide_box(x, gb = gb)
    legendpos <- if (!is.null(manual_guide)) theme(legend.position = "none") else check_legend_position(plot = x)
    g_mode <- if (!is.null(manual_guide)) NULL else "collect"
    if (vertical){
        pg <- plot_list(gglist = setNames(gg, NULL), ncol = 1, heights = relrange,
                        guides = g_mode, output = "patchwork") & legendpos
    }else{
        pg <- plot_list(gglist = setNames(gg, NULL), nrow = 1, widths = relrange,
                        guides = g_mode, output = "patchwork") & legendpos
    }

    newxlab <- switch(coord_fun, coord_flip = totallabs$y, coord_cartesian = totallabs$x)
    newylab <- switch(coord_fun, coord_flip = totallabs$x, coord_cartesian = totallabs$y)
    totallabs$x <- NULL
    totallabs$y <- NULL

    pg <- blank_patch_background(pg)
    if (marks) {
        pg <- add_break_marks(pg, x, if (vertical) "row" else "col")
    }
    if (!is.null(manual_guide)) {
        pg <- add_facet_guide_box(pg, manual_guide)
    }
    hl <- hoist_bottom_axis_title(pg, x, newxlab)
    pg <- hl$plot
    newxlab <- hl$label

    g <- ggplotify::as.ggplot(pg) + xlab(newxlab) + ylab(newylab)
    g <- set_label(g, totallabs = totallabs, p2 = x)
    return(g)
}
## Start a new page *before* the subplots are built.
##
## Building a ggplot on a device that has no current page makes R start one:
## `ggplot_gtable()` converts `line`/`strwidth` units and that conversion needs
## a page.  Nothing is ever drawn on the page it starts, so saving a broken
## plot with `pdf()` or `ggsave()` used to give two pages, one of them blank
## (#73).  Starting the page here means the build reuses it.
newpage_if_recording <- function(recording) {
    if (recording) grid::grid.newpage()
}

## Assemble the window subplots into one figure.
##
## `along` says which way the windows are stacked: "row" for `ncol = 1`, "col"
## for `nrow = 1`.  When the plot is faceted along that same direction the
## subplots are cut along the facet grid first, so that the windows of a facet
## row (column) stay together, see `nest_facet_windows()` and #55.
##
## Returns the figure and, separately, the legend that `patchwork` could not
## collect out of the pieces; the caller has to put that back after it has
## blanked the background of the figure.
##
## The nested path returns the figure already assembled as a gtable, because
## `patchwork` cannot line the pieces up, see `nest_facet_windows()`.
assemble_windows <- function(gglist, sizes, along, legendpos, marks = FALSE, gb = NULL) {
    nest <- nest_facet_windows(gglist, sizes, along, marks = marks)
    if (!is.null(nest)) {
        return(list(plot = nest$plot, guide = nest$guide, nested = TRUE))
    }
    manual_guide <- if (length(gglist) > 0L) .extract_manual_guide_box(gglist[[1L]], gb = gb) else NULL
    eff_legendpos <- if (!is.null(manual_guide)) theme(legend.position = "none") else legendpos
    g_mode <- if (!is.null(manual_guide)) NULL else "collect"
    pg <- if (along == "row") {
        plot_list(gglist = setNames(gglist, NULL), ncol = 1, heights = sizes,
                  guides = g_mode, output = "patchwork")
    } else {
        plot_list(gglist = setNames(gglist, NULL), nrow = 1, widths = sizes,
                  guides = g_mode, output = "patchwork")
    }
    list(plot = pg & eff_legendpos, guide = manual_guide, nested = FALSE)
}

#' @method grid.draw ggbreak
#' @export
grid.draw.ggbreak <- function(x, recording = TRUE) {
    newpage_if_recording(recording)
    check_scale_combination(x, "ggbreak")
    class(x) <- class(x)[class(x) != "ggbreak"]
    x <- check_xy_intercept(plot=x)
    ref_gb <- ggplot2::ggplot_build(x)

    axis_break_x <- attr(x, 'axis_break_x')
    axis_break_y <- attr(x, 'axis_break_y')
    has_x <- !is.null(axis_break_x)
    has_y <- !is.null(axis_break_y)

    if (has_x && has_y) {
        g <- render_dual_break(x, axis_break_x, axis_break_y, gb = ref_gb)
        if (recording) {
            grid::grid.draw(drawable_grob(g))
        }
        return(invisible(g))
    }

    if (has_x) {
        axis_break <- axis_break_x
    } else {
        axis_break <- axis_break_y
    }

    axis_breaks <- extract_axis_break(object=axis_break)
    axis <- axis_breaks$axis
    rng <- ggrange2(plot=x, var=axis, gb = ref_gb)

    ## a discrete scale has no transform, so `flagrev` is NULL and the numeric
    ## limits of `coord_cartesian()` cannot express a panel of it, see #68
    if (is.null(rng$flagrev)){
        g <- render_discrete_break(x, axis_break, gb = ref_gb)
        if (recording){
            grid::grid.draw(drawable_grob(g))
        }
        return(invisible(g))
    }

    x <- release_repel_labels(x, axis)
    x <- clone_plot_scales(x)

    margin <- axis_breaks$space
    breaks <- axis_breaks$breaks
    expand <- axis_breaks$expand
    scales <- axis_breaks$scales
    ticklabs <- axis_breaks$ticklabs
    marks <- !is.null(axis_breaks$symbol)
    res <- combine_range(breaks, rng, scales, ticklabs, bridges = axis_breaks$bridges)
    breaks <- res$breaks
    scales <- res$scales
    ticklabs <- res$ticklabs
    bridges_vec <- res$bridges

    totallabs <- extract_totallabs(plot=x)
    if (length(totallabs) > 0){
        x <- .remove_axis_lab(x, totallabs)
    }
    nbreaks <- length(breaks)
    subplottheme1 <- subplot_theme(plot=x, axis=axis, type="first", margin = margin, rev = rng$flagrev)
    subplottheme2 <- subplot_theme(plot=x, axis=axis, type="other", margin = margin, rev = rng$flagrev)
    subplottheme3 <- subplot_theme(plot=x, axis=axis, type="last", margin = margin, rev = rng$flagrev)
    coord_fun <- check_coord_flip(plot=x)
    ## the limits of the axis that is *not* being broken, #59
    otherlim <- other_axis_limits(x, axis)
    relrange <- compute_relative_range(breaks=breaks, scales=scales, rng=rng)
    legendpos <- check_legend_position(plot=x)
    facet_guide <- NULL
    if (!rng$flagrev %in% c("identity","reverse")){
        breaks <- lapply(breaks, function(i)rng$inversefun(i))
    }
    scaleind <- find_scale_index(x, axis)
    expand <- convert_expand(expand=expand)
    another.axis = FALSE
    if (!is.null(scaleind)){
        sc_cloned <- copy_ggproto(x$scales$scales[[scaleind]])
        sc_cloned$expand <- expand
        x$scales$scales[[scaleind]] <- sc_cloned
        if (!inherits(sc_cloned$name, "waiver")){
            axis.title <- sc_cloned$name
            x <- remove_axis_title(x, axis, coord_fun)
        }else{
            axis.title <- NULL
        }
        if (has_secondary_axis(sc_cloned)){
            axis.sec.title <- sc_cloned$secondary.axis$name
            x <- remove_axis_title(x, axis, coord_fun, second = TRUE)
        }else{
            axis.sec.title <- NULL
        }
    }else{
        ## the plot has no scale of its own for this axis, so take the automatic
        ## one instead of a plain continuous scale, otherwise a date or datetime
        ## axis would be drawn as numbers from here on
        x <- suppressMessages(x + auto_axis_scale(x, axis, expand = expand, gb = ref_gb))
        scaleind <- find_scale_index(x, axis)
        another_axis <- setdiff(c('x', 'y'), axis)
        another_scaleind <- find_scale_index(x, another_axis)
        if (!is.null(another_scaleind) && !inherits(x$scales$scales[[another_scaleind]]$name, "waiver")){
            axis.title <- x$scales$scales[[another_scaleind]]$name
            x <- remove_axis_title(x, another_axis, coord_fun)
            another.axis = TRUE
        }else{
            axis.title <- NULL
        }
        if (!is.null(another_scaleind) && has_secondary_axis(x$scales$scales[[another_scaleind]])){
            axis.sec.title <- x$scales$scales[[another_scaleind]]$secondary.axis$name
            x <- remove_axis_title(x, another_axis, coord_fun, second = TRUE)
            another.axis = TRUE
        }else{
            axis.sec.title <- NULL
        }
    }
    newxlab <- switch(coord_fun, coord_flip=totallabs$y, coord_cartesian=totallabs$x)
    newylab <- switch(coord_fun, coord_flip=totallabs$x, coord_cartesian=totallabs$y)
    if(axis == 'x') {
        p1 <- suppressMessages(x + do.call(coord_fun, list(xlim = c(breaks[[1]][1], breaks[[1]][2]), ylim = otherlim)) + subplottheme1)

        pp1 <- suppressMessages(lapply(breaks[-c(1, nbreaks)], function(i)
                            x + do.call(coord_fun, list(xlim=c(i[1], i[2]), ylim = otherlim)) +
                            subplottheme2))

        pp2 <- suppressMessages(x + do.call(coord_fun, list(xlim = c(breaks[[nbreaks]][1], breaks[[nbreaks]][2]), ylim = otherlim)) +
               subplottheme3)

        if (length(ticklabs) > 1){
            newticklabs <- ticklabs[-length(ticklabs)]
            for (i in seq_len(length(newticklabs))){
                if (!is.null(newticklabs[[i]])){
                    pp1[[i]] <- set_subplot_ticklabels(pp1[[i]], scaleind, newticklabs[[i]])
                }
            }
        }

        if (!is.null(ticklabs[[length(ticklabs)]])) {
            if (rng$flagrev != "reverse") {
                pp2 <- set_subplot_ticklabels(pp2, scaleind, ticklabs[[length(ticklabs)]])
            } else {
                p1 <- set_subplot_ticklabels(p1, scaleind, ticklabs[[length(ticklabs)]])
            }
        }

        if (coord_fun == "coord_flip") {
            aw <- assemble_windows(c(list(pp2), rev(pp1), list(p1)),
                                   c(rev(relrange[-1]), relrange[1]), "row", legendpos, marks, gb = ref_gb)
            along <- "row"
            gap_bridges <- rev(bridges_vec)
        } else {
            aw <- assemble_windows(c(list(p1), pp1, list(pp2)), relrange, "col", legendpos, marks, gb = ref_gb)
            along <- "col"
            gap_bridges <- bridges_vec
        }
        g <- aw$plot
        facet_guide <- aw$guide
        nested <- aw$nested
    } else {
        breaks <- rev(breaks)
        ticklabs <- rev(ticklabs)

        p1 <- suppressMessages(x + do.call(coord_fun, list(ylim = c(breaks[[nbreaks]][1], breaks[[nbreaks]][2]), xlim = otherlim)) + subplottheme1)

        pp1 <- suppressMessages(lapply(breaks[-c(1, nbreaks)], function(i)
                      x + do.call(coord_fun, list(ylim=c(i[1], i[2]), xlim = otherlim)) +
                            subplottheme2))

        pp2 <- suppressMessages(x + do.call(coord_fun, list(ylim = c(breaks[[1]][1], breaks[[1]][2]), xlim = otherlim)) +
               subplottheme3)

        if (length(ticklabs) > 1){
            newticklabs <- ticklabs[-1]
            for (i in seq_len(length(newticklabs))){
                if (!is.null(newticklabs[[i]])){
                    pp1[[i]] <- set_subplot_ticklabels(pp1[[i]], scaleind, newticklabs[[i]])
                }
            }
        }

        if (!is.null(ticklabs[[1]])) {
            if (rng$flagrev != "reverse") {
                pp2 <- set_subplot_ticklabels(pp2, scaleind, ticklabs[[1]])
            } else {
                p1 <- set_subplot_ticklabels(p1, scaleind, ticklabs[[1]])
            }
        }

        if (coord_fun == "coord_flip") {
            aw <- assemble_windows(c(list(p1), rev(pp1), list(pp2)), relrange, "col", legendpos, marks, gb = ref_gb)
            along <- "col"
            gap_bridges <- bridges_vec
        } else {
            aw <- assemble_windows(c(list(pp2), pp1, list(p1)),
                                   c(rev(relrange[-1]), relrange[1]), "row", legendpos, marks, gb = ref_gb)
            along <- "row"
            gap_bridges <- rev(bridges_vec)
        }
        g <- aw$plot
        facet_guide <- aw$guide
        nested <- aw$nested
    }

    totallabs$x <- NULL
    totallabs$y <- NULL

    g <- blank_patch_background(g)
    ## the piece of a line that the break hides, drawn in the space between the
    ## windows, see #33.  `blank_patch_background()` runs first because it needs
    ## the assembled figure as `patchwork` hands it over, and the nested facet
    ## path is left alone: there the windows are bound into a facet grid instead
    ## of being stacked, so the two ends of a line are not across from each other
    if (any(gap_bridges) && !nested) {
        g <- add_line_bridges(g, along, bridges = gap_bridges)
    }
    ## break marks go in the same cells; a nested facet grid has drawn its own,
    ## one facet at a time, because its gaps between facets are not breaks (#87)
    if (marks && !nested) {
        g <- add_break_marks(g, x, along)
    }
    if (!is.null(facet_guide)) {
        g <- add_facet_guide_box(g, facet_guide)
    }
    hl <- hoist_bottom_axis_title(g, x, newxlab)
    g <- hl$plot
    newxlab <- hl$label

    g <- ggplotify::as.ggplot(g) + xlab(newxlab) + ylab(newylab)
    
    g <- check_axis_title(
            plot = g, 
            axis = axis, 
            coord_fun = coord_fun,
            axis.title = axis.title, 
            axis.sec.title = axis.sec.title,
            another.axis = another.axis
         )

    g <- set_label(g, totallabs = totallabs, p2 = x)

    if (recording){
        grid::grid.draw(drawable_grob(g))
    }
    invisible(g)
}

#' @method grid.draw ggwrap
#' @export
grid.draw.ggwrap <- function(x, recording=TRUE){
    newpage_if_recording(recording)
    check_scale_combination(x, "ggwrap")
    class(x) <- class(x)[class(x) != "ggwrap"]
    x <- check_xy_intercept(plot=x)
    ref_gb <- ggplot2::ggplot_build(x)
    axis_wrap <- attr(x, "axis_wrap")
    totallabs <- extract_totallabs(plot=x)
    if (length(totallabs) > 0){
        x <- .remove_axis_lab(x, totallabs)
    }
    x <- clone_plot_scales(x)
    nstep <- axis_wrap$n
    expand <- axis_wrap$expand
    rngrev <- ggrange2(plot=x, 'x', gb = ref_gb)
    rng <- rngrev$axis_range
    if (!is.null(rngrev$flagrev) && rngrev$flagrev == "reverse"){
        rng <- rev(-1 * (rng))
    }
    
    if (!is.null(rngrev$flagrev)) {
        breaks <- seq(rng[1], rng[2], length.out=nstep + 1)
        if (!rngrev$flagrev %in% c("identity", "reverse")){
            breaks <- rngrev$inversefun(breaks)
        }
        x <- release_repel_labels(x, "x")
        x <- add_expand(plot = x, expand = expand, axis = "x", gb = ref_gb)
        ## keep the y limits the user set, #59
        wrap_ylim <- other_axis_limits(x, "x")
        gg <- lapply(seq_len(length(breaks)-1), function(i) x + coord_cartesian(xlim=c(breaks[i], breaks[i+1]), ylim = wrap_ylim))
    }else{
        limits <- split_discrete_range(x = rng, n = nstep) 
        gg <- lapply(limits, split_discrete_scale, plot=x, axis='x', gb = ref_gb)
    }
    ## the windows of a wrap carry no axis title of their own -- the outer ggplot
    ## draws it once, below the figure or hoisted above a bottom legend.
    blank_axis_titles <- theme(axis.title.x = element_blank(),
                               axis.title.y = element_blank())
    gg <- lapply(gg, function(w) w + blank_axis_titles)
    legendpos <- check_legend_position(plot=x)
    pg <- plot_list(gglist=setNames(gg, NULL), ncol=1, guides="collect", output = "patchwork") & legendpos

    pg <- blank_patch_background(pg)
    hl <- hoist_bottom_axis_title(pg, x, totallabs$x)
    pg <- hl$plot
    totallabs["x"] <- list(hl$label)

    g <- set_label(as.ggplot(pg), totallabs=totallabs, p2=x)
    if (recording){
        grid::grid.draw(drawable_grob(g))
    }

    invisible(g)

}

#' @method grid.draw ggcut
#' @export
grid.draw.ggcut <- function(x, recording=TRUE){
    newpage_if_recording(recording)
    check_scale_combination(x, "ggcut")
    class(x) <- class(x)[class(x) != "ggcut"]
    x <- check_xy_intercept(plot=x)
    ref_gb <- ggplot2::ggplot_build(x)
    axis_cut <- attr(x, "axis_cut")
    axis <- axis_cut$axis
    margin <- axis_cut$space
    expand <- axis_cut$expand
    totallabs <- extract_totallabs(plot=x)
    if (length(totallabs) > 0){
        x <- .remove_axis_lab(x, totallabs)
    }
    rngrev <- ggrange2(plot=x, var = axis, gb = ref_gb)

    ## a discrete scale has no transform, so `flagrev` is NULL and its panels
    ## cannot be expressed with `coord_cartesian()`, see #68
    if (is.null(rngrev$flagrev)){
        idx <- discrete_cut_index(axis_cut$breaks, rngrev$axis_range)
        relrange <- discrete_cut_relative_range(idx, axis_cut$which, axis_cut$scales)
        g <- render_discrete_panels(x = x, axis = axis, idx = idx,
                                    margin = axis_cut$space,
                                    relrange = relrange,
                                    gb = ref_gb)
        if (recording){
            grid::grid.draw(drawable_grob(g))
        }
        return(invisible(g))
    }

    x <- release_repel_labels(x, axis)
    x <- clone_plot_scales(x)

    breaks_relrange <- compute_ggcut_breaks_relrange(ggcut_params=axis_cut, rngrev=rngrev)
    breaks <- breaks_relrange$breaks
    relrange <- breaks_relrange$relrange

    nbreaks <- length(breaks)
    subplottheme1 <- subplot_theme(plot=x, axis=axis, type="first", margin = margin, rev = rngrev$flagrev)
    subplottheme2 <- subplot_theme(plot=x, axis=axis, type="other", margin = margin, rev = rngrev$flagrev)
    subplottheme3 <- subplot_theme(plot=x, axis=axis, type="last", margin = margin, rev = rngrev$flagrev)
    coord_fun <- check_coord_flip(plot=x)
    ## the limits of the axis that is *not* being cut, #59
    otherlim <- other_axis_limits(x, axis)
    newxlab <- switch(coord_fun, coord_flip=totallabs$y, coord_cartesian=totallabs$x)
    newylab <- switch(coord_fun, coord_flip=totallabs$x, coord_cartesian=totallabs$y)
    legendpos <- check_legend_position(plot=x)
    facet_guide <- NULL
    if (!rngrev$flagrev %in% c("identity", "reverse")){
        breaks <- lapply(breaks, function(i) rngrev$inversefun(i))
    }
    x <- add_expand(plot = x, expand = expand, axis = axis, gb = ref_gb)
    if(axis == 'x') {
        p1 <- suppressMessages(x + do.call(coord_fun, list(xlim = c(breaks[[1]][1], breaks[[1]][2]), ylim = otherlim)) + subplottheme1)
        pp1 <- suppressMessages(lapply(breaks[-c(1, nbreaks)], function(i)
                            x + do.call(coord_fun, list(xlim=c(i[1], i[2]), ylim = otherlim)) +
                            subplottheme2))
        pp2 <- suppressMessages(x + do.call(coord_fun, list(xlim = c(breaks[[nbreaks]][1], breaks[[nbreaks]][2]), ylim = otherlim)) +
               subplottheme3)
        aw <- if (coord_fun == "coord_flip") {
            assemble_windows(c(list(pp2), rev(pp1), list(p1)), relrange, "row", legendpos, gb = ref_gb)
        } else {
            assemble_windows(c(list(p1), pp1, list(pp2)), relrange, "col", legendpos, gb = ref_gb)
        }
        g <- aw$plot
        facet_guide <- aw$guide
    } else {
        breaks <- rev(breaks)
        p1 <- suppressMessages(x + do.call(coord_fun, list(ylim = c(breaks[[nbreaks]][1], breaks[[nbreaks]][2]), xlim = otherlim)) + subplottheme1)
        pp1 <- suppressMessages(lapply(breaks[-c(1, nbreaks)], function(i)
                      x + do.call(coord_fun, list(ylim=c(i[1], i[2]), xlim = otherlim)) +
                            subplottheme2))
        pp2 <- suppressMessages(x + do.call(coord_fun, list(ylim = c(breaks[[1]][1], breaks[[1]][2]), xlim = otherlim)) +
               subplottheme3)
        aw <- if (coord_fun == "coord_flip") {
            assemble_windows(c(list(p1), rev(pp1), list(pp2)), relrange, "col", legendpos, gb = ref_gb)
        } else {
            assemble_windows(c(list(pp2), pp1, list(p1)), relrange, "row", legendpos, gb = ref_gb)
        }
        g <- aw$plot
        facet_guide <- aw$guide
    }
    totallabs$x <- NULL
    totallabs$y <- NULL

    g <- blank_patch_background(g)
    if (!is.null(facet_guide)) {
        g <- add_facet_guide_box(g, facet_guide)
    }
    hl <- hoist_bottom_axis_title(g, x, newxlab)
    g <- hl$plot
    newxlab <- hl$label

    g <- ggplotify::as.ggplot(g) + xlab(newxlab) + ylab(newylab)
    g <- set_label(g, totallabs = totallabs, p2 = x)
    if (recording){
        grid::grid.draw(drawable_grob(g))
    }
    
    invisible(g)

}
