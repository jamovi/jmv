#' Path diagram layout
#'
#' Positions of the path diagram's nodes and arcs, in units of one
#' indicator row (50 px): indicators on the left, factors on the right.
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
    unit <- 50
    factors <- unique(loadings$lhs)
    vars <- unique(loadings$rhs)

    # node sizes that fit the longest label (about .14 units a character)
    boxW <- max(0.4, 0.15 + 0.07 * max(nchar(vars)))
    boxH <- 0.3
    rx <- max(0.45, 0.15 + 0.07 * max(nchar(factors)))
    ry <- 0.45

    varY <- stats::setNames(rev(seq_along(vars)), vars)
    facY <- sapply(factors, function(f) mean(varY[loadings$rhs[loadings$lhs == f]]))
    facX <- boxW + 2.5 + rx

    # arcs bulge outwards, a bit more for longer arcs
    bulge <- function(y0, y1) 0.45 + 0.12 * abs(y0 - y1)
    facCovs <- covs[covs$lhs %in% factors & covs$rhs %in% factors, ]
    varCovs <- covs[covs$lhs %in% vars & covs$rhs %in% vars, ]
    right <- facX + rx + if (nrow(facCovs) > 0) max(bulge(facY[facCovs$lhs], facY[facCovs$rhs])) else 0
    left <- -boxW - if (nrow(varCovs) > 0) max(bulge(varY[varCovs$lhs], varY[varCovs$rhs])) else 0
    xlim <- c(left - 0.3, right + 0.3)
    ylim <- c(0.4, length(vars) + 0.6)

    list(
        vars=varY, factors=facY, facX=facX, boxW=boxW, boxH=boxH, rx=rx, ry=ry,
        facCovs=facCovs, varCovs=varCovs, bulge=bulge, xlim=xlim, ylim=ylim,
        width=round(unit * diff(xlim)), height=round(unit * diff(ylim))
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

    # a curved double-headed arrow from (x, y0) to (x, y1), bulging
    # in direction dir (quadratic Bezier with its peak at the bulge)
    arc <- function(x, y0, y1, dir, id) {
        t <- seq(0, 1, length.out=40)
        cx <- x + dir * 2 * l$bulge(y0, y1)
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
        xend=l$boxW, yend=vy
    )

    # factor covariances leave the ellipses to the lower/upper right:
    # steeply for neighbours, flatter the further apart the factors
    # are, so that the longer (and wider) arcs nest around the
    # shorter ones without crossing them or sharing their ends
    rank <- stats::setNames(rank(-l$factors), names(l$factors))
    arcs <- list()
    for (i in seq_len(nrow(l$facCovs))) {
        pair <- c(l$facCovs$lhs[i], l$facCovs$rhs[i])
        y <- sort(l$factors[pair], decreasing=TRUE)
        span <- abs(diff(rank[pair]))
        a <- (65 - 55 * (span - 1) / max(1, length(l$factors) - 2)) * pi / 180
        k <- edge(cos(a), sin(a))
        arcs[[length(arcs) + 1]] <- arc(
            l$facX + k * cos(a), y[1] - k * sin(a), y[2] + k * sin(a), 1, length(arcs))
    }
    for (i in seq_len(nrow(l$varCovs))) {
        y <- l$vars[c(l$varCovs$lhs[i], l$varCovs$rhs[i])]
        arcs[[length(arcs) + 1]] <- arc(-l$boxW, y[1], y[2], -1, length(arcs))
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

    arrowHead <- arrow(length=unit(6, 'pt'), type='closed')
    line <- theme$color[1]

    p <- ggplot() +
        geom_segment(
            data=arrows, aes(x=x, y=y, xend=xend, yend=yend),
            arrow=arrowHead, colour=line, linewidth=0.6)

    if (length(arcs) > 0) {
        p <- p + geom_path(
            data=do.call(rbind, arcs), aes(x=x, y=y, group=id),
            arrow=arrow(length=unit(6, 'pt'), type='closed', ends='both'),
            colour=line, linewidth=0.6)
    }

    p + geom_tile(
            data=nodes[seq_along(l$vars), ], aes(x=x, y=y),
            width=2 * l$boxW, height=2 * l$boxH,
            fill=theme$fill[1], colour=line, linewidth=0.6) +
        geom_polygon(
            data=ellipses, aes(x=x, y=y, group=f),
            fill=theme$fill[2], colour=line, linewidth=0.6) +
        geom_text(data=nodes, aes(x=x, y=y, label=label), size=4, colour=line) +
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
