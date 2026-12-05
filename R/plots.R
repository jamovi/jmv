#' Correlation matrix plot
#'
#' A grid of panels for each pair of variables: scatter plots with a
#' regression line below the diagonal, the variable names (and optionally
#' their densities) on the diagonal, and optionally the correlations
#' (with significance stars) above it.
#'
#' @param data A named list of numeric vectors, one for each variable
#' @param method The correlation for the upper panels: `'pearson'`,
#'     `'spearman'` or `'kendall'`
#' @param density `TRUE` to show the densities on the diagonal
#' @param stats `TRUE` to show the correlations above the diagonal
#' @param ggtheme The ggplot2 theme to use
#' @param theme The jamovi theme, for the colours
#' @return A ggplot, or `NULL` when there is nothing to plot
#' @keywords internal
plotCorrMatrix = function(data, method='pearson', density=FALSE, stats=FALSE, ggtheme, theme) {

    columns <- names(data)
    nVars <- length(columns)

    if (nVars == 0)
        return(NULL)

    # one panel per pair of variables: the column's variable on x and
    # the row's on y, so that free scales give each its own axis
    panel <- function(i, j, df) {
        df$row <- factor(columns[i], levels=columns)
        df$col <- factor(columns[j], levels=columns)
        df
    }
    range01 <- function(x) range(x, na.rm=TRUE)

    points <- bins <- lines <- dens <- names <- labels <- blank <- used <- list()
    for (i in seq_len(nVars)) {
        for (j in seq_len(nVars)) {
            x <- data[[j]]
            y <- data[[i]]
            xRange <- range01(x)
            yRange <- range01(y)
            # keeps the scales of all panels, also those left empty
            blank[[length(blank) + 1]] <- panel(i, j, data.frame(x=xRange, y=yRange))

            if (i > j) {
                scatter <- summariseScatter(x, y)
                if ( ! is.null(scatter$points))
                    points[[length(points) + 1]] <- panel(i, j, scatter$points)
                if ( ! is.null(scatter$bins))
                    bins[[length(bins) + 1]] <- panel(i, j, scatter$bins)
                if ( ! is.null(scatter$line))
                    lines[[length(lines) + 1]] <- panel(i, j, scatter$line)
                used[[length(used) + 1]] <- panel(i, j, data.frame(x=0))
            } else if (i == j) {
                used[[length(used) + 1]] <- panel(i, j, data.frame(x=0))
                # the variable's name at the top, above its density (scaled
                # to the lower part of the row's range)
                label <- paste(strwrap(columns[i], width=15), collapse='\n')
                top <- if (density) yRange[1] + .88 * diff(yRange) else mean(yRange)
                names[[length(names) + 1]] <- panel(i, j, data.frame(
                    x=mean(xRange), y=top, label=label))

                x <- x[ ! is.na(x)]
                if (density && length(unique(x)) > 1) {
                    d <- stats::density(x)
                    dens[[length(dens) + 1]] <- panel(i, j, data.frame(
                        x=d$x, ymin=yRange[1], y=yRange[1] + d$y / max(d$y) * .7 * diff(yRange)))
                }
            } else if (stats) {
                used[[length(used) + 1]] <- panel(i, j, data.frame(x=0))
                test <- try(suppressWarnings(stats::cor.test(x, y, method=method)), silent=TRUE)
                label <- '\u2014'
                if ( ! base::inherits(test, 'try-error')) {
                    r <- unname(test$estimate)
                    p <- test$p.value
                    stars <- if (p < .001) '***' else if (p < .01) '**' else if (p < .05) '*' else ''
                    # (+ 0 turns a rounded -0 into 0)
                    label <- paste0(sprintf('%.2f', round(r, 2) + 0), stars)
                }
                labels[[length(labels) + 1]] <- panel(i, j, data.frame(
                    x=mean(xRange), y=mean(yRange), label=label))
            }
        }
    }

    # the theme's panel background and border, drawn only behind the
    # panels in use, so that the empty ones stay blank
    background <- ggplot2::calc_element('panel.background', ggtheme)
    border <- ggplot2::calc_element('panel.border', ggtheme)
    if (inherits(background, 'element_blank'))
        background <- list(fill=NA, colour=NA)
    if (inherits(border, 'element_blank'))
        border <- list(colour=background$colour)

    p <- ggplot(do.call(rbind, blank), aes(x=x, y=y)) +
        geom_blank() +
        facet_grid(row ~ col, scales='free') +
        scale_x_continuous(n.breaks=3) +
        scale_y_continuous(n.breaks=3)

    if (length(used) > 0) {
        p <- p + geom_rect(
            data=do.call(rbind, used), inherit.aes=FALSE,
            xmin=-Inf, xmax=Inf, ymin=-Inf, ymax=Inf,
            fill=background$fill, colour=border$colour)
    }

    if (length(labels) > 0) {
        p <- p + geom_text(
            data=do.call(rbind, labels), aes(label=label),
            size=4, colour=theme$color[1])
    }

    if (length(bins) > 0) {
        p <- p + geom_tile(
            data=do.call(rbind, bins), aes(width=w, height=h, alpha=share),
            fill=theme$color[1], na.rm=TRUE)
    }
    if (length(points) > 0) {
        points <- do.call(rbind, points)
        # point area by the number of cases at the same place
        p <- p + geom_point(data=points, aes(size=n), alpha=.35, colour=theme$color[1], na.rm=TRUE)
    }
    if (length(lines) > 0) {
        p <- p + geom_segment(
            data=do.call(rbind, lines), aes(xend=xend, yend=yend),
            colour=theme$color[1], linewidth=.6)
    }
    nMax <- if (length(points) > 0) max(points$n) else 1
    p <- p +
        # single cases keep their usual size (.8) when there are few at
        # each place; the largest count gets at most size 6
        scale_size_area(max_size=min(.8 * sqrt(nMax), 6), limits=c(0, nMax), guide='none') +
        scale_alpha_continuous(range=c(.15, .9), limits=c(0, 1), guide='none')

    if (length(dens) > 0) {
        p <- p +
            geom_ribbon(data=do.call(rbind, dens), aes(ymin=ymin, ymax=y),
                        fill=theme$fill[2], alpha=.7) +
            geom_line(data=do.call(rbind, dens), colour=theme$color[1], linewidth=.4)
    }

    p <- p + geom_text(data=do.call(rbind, names), aes(label=label),
                       size=3.5, fontface='bold', colour=theme$color[1], lineheight=.9)

    p <- p + ggtheme +
        theme(
            axis.text=element_text(size=8),
            axis.title.x=element_blank(),
            axis.title.y=element_blank(),
            strip.text.x=element_blank(),
            strip.text.y=element_blank(),
            strip.background.x=element_blank(),
            strip.background.y=element_blank(),
            panel.background=element_blank(),
            panel.border=element_blank())

    return(p)
}

#' Summarise a scatter plot
#'
#' Keeps the number of shapes to draw small, whatever the number of cases:
#' cases at the same place are drawn as one point (with their count), and
#' with more than `maxPoints` distinct places the data are binned instead.
#' The regression line is fitted to all the cases.
#'
#' @param x,y The numeric values; cases missing either are dropped
#' @param maxPoints The most distinct points to draw before binning
#' @param nBins The number of bins along each axis when binning
#' @return A list with `points` (`x`, `y`, `n`), or `bins` (`x`, `y`,
#'     `w`, `h`, `n`, and `share` of the largest bin's count), and `line`
#'     (`x`, `y`, `xend`, `yend`); each `NULL` when not applicable
#' @keywords internal
summariseScatter = function(x, y, maxPoints=1000, nBins=25) {
    keep <- ! is.na(x) & ! is.na(y)
    x <- x[keep]
    y <- y[keep]
    result <- list(points=NULL, bins=NULL, line=NULL)
    if (length(x) == 0)
        return(result)

    counts <- stats::aggregate(list(n=rep(1, length(x))), list(x=x, y=y), sum)
    if (nrow(counts) <= maxPoints) {
        result$points <- counts
    } else {
        # the bins' centres, sizes and counts, over the range of the data
        # (a constant variable gets a single bin of width 1)
        w <- max(diff(range(x)), nBins) / nBins
        h <- max(diff(range(y)), nBins) / nBins
        bx <- pmin(floor((x - min(x)) / w), nBins - 1)
        by <- pmin(floor((y - min(y)) / h), nBins - 1)
        b <- stats::aggregate(list(n=rep(1, length(x))), list(bx=bx, by=by), sum)
        result$bins <- data.frame(
            x=min(x) + (b$bx + .5) * w, y=min(y) + (b$by + .5) * h,
            w=w, h=h, n=b$n, share=b$n / max(b$n))
    }

    if (length(unique(x)) > 1) {
        fit <- stats::coef(stats::lm(y ~ x))
        ends <- range(x)
        result$line <- data.frame(
            x=ends[1], xend=ends[2],
            y=fit[1] + fit[2] * ends[1], yend=fit[1] + fit[2] * ends[2])
    }
    result
}
