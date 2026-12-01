#' Correlation matrix plot
#'
#' A grid of panels for each pair of variables, with the variable names
#' along the bottom and the left: scatter plots with a regression line below
#' the diagonal, optionally the densities on the diagonal, and optionally
#' the correlations (with significance stars) above it. The axes show no
#' values, as the plot is for seeing the patterns.
#'
#' @param data A named list of numeric vectors, one for each variable
#' @param methods The correlations for the upper panels, one line each:
#'     any of `'pearson'`, `'spearman'` and `'kendall'`
#' @param density `TRUE` to show the densities on the diagonal
#' @param stats `TRUE` to show the correlations above the diagonal
#' @param alternative The alternative hypothesis for the stars:
#'     `'two.sided'`, `'greater'` or `'less'`
#' @param correlation A function `(row, col, method)` giving `c(r=, p=)` for
#'     a pair, to reuse correlations computed already; by default they're
#'     computed with `cor.test()`
#' @param panelWidth,panelHeight The size of a panel in px, to shorten
#'     names that don't fit
#' @param caption A note below the plot, shown with the correlations, to
#'     say what the stars mean
#' @param ggtheme The ggplot2 theme to use
#' @param theme The jamovi theme, for the colours
#' @return A ggplot, or `NULL` when there is nothing to plot
#' @keywords internal
plotCorrMatrix = function(data, methods='pearson', density=FALSE, stats=FALSE, alternative='two.sided',
                          caption=NULL, correlation=NULL, panelWidth=100, panelHeight=100, ggtheme, theme) {

    columns <- names(data)
    nVars <- length(columns)

    if (nVars == 0)
        return(NULL)

    if (is.null(correlation)) {
        correlation <- function(row, col, method) {
            test <- try(suppressWarnings(stats::cor.test(
                data[[row]], data[[col]], method=method, alternative=alternative)), silent=TRUE)
            if (base::inherits(test, 'try-error'))
                return(NULL)
            c(r=unname(test$estimate), p=test$p.value)
        }
    }

    # one panel per pair of variables: the column's variable on x and
    # the row's on y, so that free scales give each its own axis
    panel <- function(i, j, df) {
        df$row <- factor(columns[i], levels=columns)
        df$col <- factor(columns[j], levels=columns)
        df
    }
    # a variable with no values (e.g. text) gets an arbitrary range
    range01 <- function(x) if (all(is.na(x))) c(0, 1) else range(x, na.rm=TRUE)

    points <- bins <- lines <- dens <- labels <- blank <- used <- list()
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
                x <- x[ ! is.na(x)]
                if (density && length(unique(x)) > 1) {
                    d <- stats::density(x)
                    dens[[length(dens) + 1]] <- panel(i, j, data.frame(
                        x=d$x, ymin=yRange[1], y=yRange[1] + d$y / max(d$y) * .9 * diff(yRange)))
                }
            } else if (stats) {
                used[[length(used) + 1]] <- panel(i, j, data.frame(x=0))
                # one line per correlation, named by its symbol: r, rho, tau
                symbols <- c(pearson='r', spearman='\u03c1', kendall='\u03c4')
                label <- paste(vapply(methods, function(method) {
                    result <- correlation(columns[j], columns[i], method)
                    r <- suppressWarnings(as.numeric(result[['r']]))
                    p <- suppressWarnings(as.numeric(result[['p']]))
                    if (length(r) != 1 || is.na(r))
                        return(paste(symbols[[method]], '= \u2014'))
                    stars <- if (is.na(p) || p >= .05) '' else if (p < .001) '***' else if (p < .01) '**' else '*'
                    # (+ 0 turns a rounded -0 into 0)
                    value <- formatC(round(r, 2) + 0, format='f', digits=2, decimal.mark=getOption('OutDec'))
                    paste0(symbols[[method]], ' = ', value, stars)
                }, ''), collapse='\n')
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

    # text sizes from the theme: the names act as axis titles, the
    # correlations as axis text
    titleSize <- ggplot2::calc_element('axis.title.x', ggtheme)$size
    textSize <- ggplot2::calc_element('axis.text.x', ggtheme)$size

    # names wrap onto two lines at most, and end in an ellipsis where
    # they still don't fit their panel, measured in the theme's font
    font <- grid::gpar(fontsize=titleSize, fontfamily=ggplot2::calc_element('axis.title.x', ggtheme)$family)
    shorten <- function(name, room) {
        fits <- function(text) {
            width <- grid::convertWidth(grid::grobWidth(grid::textGrob(text, gp=font)), 'pt', valueOnly=TRUE)
            width <= room - 8
        }
        words <- strsplit(name, ' ', fixed=TRUE)[[1]]
        if (length(words) == 0)
            return(name)
        lines <- words[1]
        for (word in words[-1]) {
            joined <- paste(lines[length(lines)], word)
            if (fits(joined))
                lines[length(lines)] <- joined
            else
                lines <- c(lines, word)
        }
        if (length(lines) > 2)
            lines <- c(lines[1], paste(lines[-1], collapse=' '))
        lines <- vapply(lines, function(line) {
            if (fits(line))
                return(line)
            while (nchar(line) > 1 && ! fits(paste0(line, '\u2026')))
                line <- substr(line, 1, nchar(line) - 1)
            paste0(line, '\u2026')
        }, '', USE.NAMES=FALSE)
        paste(lines, collapse='\n')
    }

    p <- ggplot(do.call(rbind, blank), aes(x=x, y=y)) +
        geom_blank() +
        # the names label the columns at the bottom and the rows on the left,
        # like axis titles for the scatter plots below the diagonal
        facet_grid(row ~ col, scales='free', switch='both',
                   labeller=ggplot2::labeller(
                       col=function(x) vapply(x, shorten, '', room=panelWidth, USE.NAMES=FALSE),
                       row=function(x) vapply(x, shorten, '', room=panelHeight, USE.NAMES=FALSE)))

    if (length(used) > 0) {
        p <- p + geom_rect(
            data=do.call(rbind, used), inherit.aes=FALSE,
            xmin=-Inf, xmax=Inf, ymin=-Inf, ymax=Inf,
            fill=background$fill, colour=border$colour)
    }

    if (stats && ! is.null(caption))
        p <- p + labs(caption=caption)

    if (length(labels) > 0) {
        p <- p + geom_text(
            data=do.call(rbind, labels), aes(label=label),
            size=textSize / ggplot2::.pt, colour=theme$color[1])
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

    p <- p + ggtheme +
        theme(
            # the plot shows the patterns; the correlations give the numbers
            # (the x and y elements too, as the theme may set those)
            axis.text.x=element_blank(),
            axis.text.y=element_blank(),
            axis.ticks.x=element_blank(),
            axis.ticks.y=element_blank(),
            axis.title.x=element_blank(),
            axis.title.y=element_blank(),
            plot.caption=element_text(colour=theme$color[1], hjust=1, margin=margin(8, 0, 0, 0)),
            plot.caption.position='plot',
            strip.placement='outside',
            strip.clip='off',
            strip.text.x.bottom=element_text(size=titleSize, colour=theme$color[1], margin=margin(4, 0, 4, 0)),
            strip.text.y.left=element_text(size=titleSize, colour=theme$color[1], angle=90, margin=margin(0, 4, 0, 4)),
            strip.background=element_blank(),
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
        # the bins' start and size along an axis, over the range of the data
        # (a constant variable gets a single bin of width 1, centred on it)
        grid <- function(v) {
            span <- diff(range(v))
            if (span == 0)
                return(c(start=min(v) - .5, size=1))
            c(start=min(v), size=span / nBins)
        }
        gx <- grid(x)
        gy <- grid(y)
        bx <- pmin(floor((x - gx[['start']]) / gx[['size']]), nBins - 1)
        by <- pmin(floor((y - gy[['start']]) / gy[['size']]), nBins - 1)
        b <- stats::aggregate(list(n=rep(1, length(x))), list(bx=bx, by=by), sum)
        result$bins <- data.frame(
            x=gx[['start']] + (b$bx + .5) * gx[['size']], y=gy[['start']] + (b$by + .5) * gy[['size']],
            w=gx[['size']], h=gy[['size']], n=b$n, share=b$n / max(b$n))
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
