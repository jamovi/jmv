#' Path diagram layout
#'
#' Positions of the path diagram's nodes and arcs, in units of one
#' indicator row (70 px): indicators on the left, factors on the right.
#'
#' @param loadings A data frame with the factor (`lhs`) and indicator
#'     (`rhs`) of each loading
#' @param covs A data frame with the two factors or two indicators
#'     (`lhs`, `rhs`) of each covariance
#' @return A list with the node positions and sizes, the covariances
#'     split into factor and residual covariances, the plot limits, and
#'     the plot's `width` and `height` in px
#' @keywords internal
pathDiagramLayout = function(loadings, covs) {
    unit <- 70
    factors <- unique(loadings$lhs)
    vars <- unique(loadings$rhs)

    # node sizes that fit the longest label, in the 12.8 pt text of
    # jamovi's themes (a character about .55 em wide on average)
    # shortcut: estimated, as measuring needs a device that isn't open
    # yet; measure if labels in wider fonts overflow
    char <- 0.55 * 12.8 / unit
    boxW <- max(0.4, (12 / unit) + char / 2 * max(nchar(vars)))
    boxH <- 0.3
    rx <- max(0.45, (16 / unit) + char / 2 * max(nchar(factors)))
    ry <- 0.4

    varY <- stats::setNames(rev(seq_along(vars)), vars)
    facY <- sapply(factors, function(f) mean(varY[loadings$rhs[loadings$lhs == f]]))
    facX <- boxW + 2 + rx

    # arcs bulge outwards, a bit more for longer arcs
    bulge <- function(y0, y1) 0.45 + 0.12 * abs(y0 - y1)
    facCovs <- covs[covs$lhs %in% factors & covs$rhs %in% factors, ]
    varCovs <- covs[covs$lhs %in% vars & covs$rhs %in% vars, ]

    # neighbouring factors are joined straight down; factors further
    # apart by an arc that passes right of those between: further out
    # the more it passes, and arcs passing as many apart from each other
    facRank <- stats::setNames(rank(-facY), factors)
    span <- unname(abs(facRank[facCovs$lhs] - facRank[facCovs$rhs]))
    nth <- stats::ave(span, span, FUN=seq_along)
    step <- 0.2 + 0.15 * max(c(0, table(span[span > 1])))
    facPeak <- ifelse(span > 1, facX + rx + 0.3 + step * (span - 2) + 0.15 * (nth - 1), NA)
    right <- max(facX + rx, facPeak, na.rm=TRUE)
    left <- -boxW - if (nrow(varCovs) > 0) max(bulge(varY[varCovs$lhs], varY[varCovs$rhs])) else 0
    xlim <- c(left - 0.3, right + 0.3)
    ylim <- c(0.4, length(vars) + 0.6)

    list(
        vars=varY, factors=facY, facX=facX, boxW=boxW, boxH=boxH, rx=rx, ry=ry,
        facCovs=facCovs, varCovs=varCovs, bulge=bulge, facRank=facRank, facPeak=facPeak,
        xlim=xlim, ylim=ylim,
        unit=unit, width=round(unit * diff(xlim)), height=round(unit * diff(ylim))
    )
}

#' Path diagram
#'
#' Indicators as boxes on the left and factors as ellipses on the right,
#' with arrows for the loadings and double-headed arcs for the factor
#' and residual covariances.
#'
#' @inheritParams pathDiagramLayout
#' @param ggtheme The ggplot2 theme to use
#' @param theme The jamovi theme, for the colours
#' @return A ggplot
#' @keywords internal
plotPathDiagram = function(loadings, covs, ggtheme, theme) {

    l <- pathDiagramLayout(loadings, covs)

    # arrows stop a line's width short of the shapes they point at: half
    # for the shape's border, half for the arrowhead's outline (lines
    # are linewidth * .pt * 0.75 pt wide, at l$unit pt a unit)
    weight <- 0.6
    gap <- weight * ggplot2::.pt * 0.75 / l$unit

    # a curved double-headed arrow from (x, y0) to (x, y1), bulging
    # by `bulge` in direction dir (quadratic Bezier, peaking at the bulge)
    arc <- function(x, y0, y1, dir, id, bulge=l$bulge(y0, y1)) {
        t <- seq(0, 1, length.out=40)
        cx <- x + dir * 2 * bulge
        data.frame(
            x=(1 - t)^2 * x + 2 * (1 - t) * t * cx + t^2 * x,
            y=(1 - t)^2 * y0 + 2 * (1 - t) * t * (y0 + y1) / 2 + t^2 * y1,
            id=id
        )
    }

    # where a line from the factor's centre in direction (dx, dy)
    # leaves its ellipse
    edge <- function(dx, dy) 1 / sqrt((dx / l$rx)^2 + (dy / l$ry)^2)

    # loadings: from the ellipse's edge to the box's right edge
    fy <- l$factors[loadings$lhs]
    vy <- l$vars[loadings$rhs]
    dx <- l$boxW - l$facX
    dy <- vy - fy
    k <- edge(dx, dy)
    arrows <- data.frame(
        x=l$facX + k * dx, y=fy + k * dy,
        xend=l$boxW + gap, yend=vy
    )

    # factor covariances: neighbours straight down from one ellipse to
    # the next; factors further apart by arcs leaving the ellipses to the
    # lower/upper right, flatter the further apart they are, so that the
    # longer arcs nest around the shorter ones without sharing their ends
    straight <- list()
    arcs <- list()
    for (i in seq_len(nrow(l$facCovs))) {
        pair <- c(l$facCovs$lhs[i], l$facCovs$rhs[i])
        y <- sort(l$factors[pair], decreasing=TRUE)
        span <- abs(diff(l$facRank[pair]))
        if (span == 1) {
            straight[[length(straight) + 1]] <- data.frame(
                x=l$facX, y=y[1] - l$ry - gap, xend=l$facX, yend=y[2] + l$ry + gap)
            next
        }
        a <- (40 - 30 * (span - 2) / max(1, length(l$factors) - 3)) * pi / 180
        k <- edge(cos(a), sin(a)) + gap
        x <- l$facX + k * cos(a)
        arcs[[length(arcs) + 1]] <- arc(
            x, y[1] - k * sin(a), y[2] + k * sin(a), 1, length(arcs), bulge=l$facPeak[i] - x)
    }
    for (i in seq_len(nrow(l$varCovs))) {
        y <- l$vars[c(l$varCovs$lhs[i], l$varCovs$rhs[i])]
        arcs[[length(arcs) + 1]] <- arc(-l$boxW - gap, y[1], y[2], -1, length(arcs))
    }

    ellipses <- do.call(rbind, lapply(names(l$factors), function(f) {
        t <- seq(0, 2 * pi, length.out=60)
        data.frame(x=l$facX + l$rx * cos(t), y=l$factors[[f]] + l$ry * sin(t), f=f)
    }))
    nodes <- data.frame(
        x=c(rep(0, length(l$vars)), rep(l$facX, length(l$factors))),
        y=c(l$vars, l$factors),
        label=c(names(l$vars), names(l$factors))
    )

    arrowHead <- function(ends='last') arrow(length=unit(9, 'pt'), angle=22, type='closed', ends=ends)
    line <- theme$color[1]
    # labels as large as the theme's axis text (jamovi passes its theme
    # together with scales, as a list)
    textTheme <- if (inherits(ggtheme, 'theme')) ggtheme else ggtheme[[1]]
    textSize <- ggplot2::calc_element('axis.text.x', textTheme)$size

    p <- ggplot() +
        geom_segment(
            data=arrows, aes(x=x, y=y, xend=xend, yend=yend),
            arrow=arrowHead(), colour=line, linewidth=weight)

    if (length(straight) > 0) {
        p <- p + geom_segment(
            data=do.call(rbind, straight), aes(x=x, y=y, xend=xend, yend=yend),
            arrow=arrowHead('both'), colour=line, linewidth=weight)
    }

    if (length(arcs) > 0) {
        p <- p + geom_path(
            data=do.call(rbind, arcs), aes(x=x, y=y, group=id),
            arrow=arrowHead('both'), colour=line, linewidth=weight)
    }

    p + geom_tile(
            data=nodes[seq_along(l$vars), ], aes(x=x, y=y),
            width=2 * l$boxW, height=2 * l$boxH,
            fill=theme$fill[1], colour=line, linewidth=weight) +
        geom_polygon(
            data=ellipses, aes(x=x, y=y, group=f),
            fill=theme$fill[2], colour=line, linewidth=weight) +
        geom_text(data=nodes, aes(x=x, y=y, label=label), size=textSize / ggplot2::.pt, colour=line) +
        coord_fixed(xlim=l$xlim, ylim=l$ylim, expand=FALSE) +
        ggtheme +
        theme(
            axis.line=element_blank(), axis.ticks=element_blank(),
            axis.text.x=element_blank(), axis.text.y=element_blank(),
            axis.title.x=element_blank(), axis.title.y=element_blank(),
            panel.grid.major.x=element_blank(), panel.grid.major.y=element_blank(),
            panel.grid.minor.x=element_blank(), panel.grid.minor.y=element_blank(),
            panel.border=element_blank(),
            panel.background=element_rect(fill='transparent', colour=NA),
            plot.background=element_rect(fill='transparent', colour=NA),
            plot.margin=margin(0, 0, 0, 0))
}
