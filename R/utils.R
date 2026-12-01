
#' @import jmvcore
NULL

# aggregate from R 3.3 for use in R 3.2

#' @importFrom stats aggregate.data.frame
aggregate <- function (x, by, FUN, ..., simplify = TRUE, drop = TRUE)
{
    if (!is.data.frame(x))
        x <- as.data.frame(x)
    FUN <- match.fun(FUN)
    if (NROW(x) == 0L)
        stop("no rows to aggregate")
    if (NCOL(x) == 0L) {
        x <- data.frame(x = rep(1, NROW(x)))
        return(aggregate.data.frame(x, by, function(x) 0L)[seq_along(by)])
    }
    if (!is.list(by))
        stop("'by' must be a list")
    if (is.null(names(by)) && length(by))
        names(by) <- paste("Group", seq_along(by), sep = ".")
    else {
        nam <- names(by)
        ind <- which(!nzchar(nam))
        names(by)[ind] <- paste("Group", ind, sep = ".")
    }
    nrx <- NROW(x)
    if (any(lengths(by) != nrx))
        stop("arguments must have same length")
    y <- as.data.frame(by, stringsAsFactors = FALSE)
    keep <- complete.cases(by)
    y <- y[keep, , drop = FALSE]
    x <- x[keep, , drop = FALSE]
    nrx <- NROW(x)
    ident <- function(x) {
        y <- as.integer(as.factor(x))
        z <- gsub(" ", "0", format(y, scientific = FALSE))
        return(z)
    }
    grp <- if (ncol(y)) {
        grp <- lapply(rev(y), ident)
        names(grp) <- NULL
        do.call(paste, c(grp, list(sep = ".")))
    }
    else integer(nrx)
    if (!drop && ncol(y)) {
        y <- expand.grid(lapply(y, function(e) sort(unique(e))))
        lev <- lapply(rev(y), ident)
        names(lev) <- NULL
        lev <- do.call(paste, c(lev, list(sep = ".")))
        grp <- factor(grp, levels = lev)
    }
    else y <- y[match(sort(unique(grp)), grp, 0L), , drop = FALSE]
    nry <- NROW(y)
    z <- lapply(x, function(e) {
        ans <- lapply(X = split(e, grp), FUN = FUN, ...)
        if (simplify && length(len <- unique(lengths(ans))) ==
            1L) {
            if (len == 1L) {
                cl <- lapply(ans, oldClass)
                cl1 <- cl[[1L]]
                ans <- unlist(ans, recursive = FALSE)
                if (!is.null(cl1) && all(sapply(cl, function(x) identical(x,
                                                                          cl1))))
                    class(ans) <- cl1
            }
            else if (len > 1L)
                ans <- matrix(unlist(ans, recursive = FALSE),
                              nrow = nry, ncol = len, byrow = TRUE, dimnames = {
                                  if (!is.null(nms <- names(ans[[1L]])))
                                      list(NULL, nms)
                                  else NULL
                              })
        }
        ans
    })
    len <- length(y)
    for (i in seq_along(z)) y[[len + i]] <- z[[i]]
    names(y) <- c(names(by), names(x))
    row.names(y) <- NULL
    y
}

#' Confidence interval for Cohen's d
#'
#' Inverts the noncentral t distribution of the t statistic belonging to
#' `d` (as SPSS), for one sample or paired data (`n2` missing) or for two
#' independent samples with a pooled standard deviation. psych's `d.ci()`
#' does the same, but finds the limits only to about 1e-4.
#'
#' @param d Cohen's d
#' @param n1,n2 The sample sizes; `n2` `NULL` for one sample or pairs
#' @param alpha 1 minus the confidence level
#' @return The lower and upper limits, `NA` when they can't be found
#' @keywords internal
cohensDCI = function(d, n1, n2=NULL, alpha=.05) {
    if (is.null(n2)) {
        k <- 1 / sqrt(n1)
        df <- n1 - 1
    } else {
        k <- sqrt(1 / n1 + 1 / n2)
        df <- n1 + n2 - 2
    }
    t <- d / k
    if ( ! is.finite(t) || df < 1)
        return(c(NA, NA))

    # the noncentrality for which t is at the given quantile
    ncp <- function(p) tryCatch(
        stats::uniroot(
            function(x) suppressWarnings(stats::pt(t, df, x)) - p,
            interval=c(min(-5, -10 * abs(t)), max(5, 10 * abs(t))),
            tol=1e-10)$root,
        error=function(e) NA)

    c(ncp(1 - alpha / 2), ncp(alpha / 2)) * k
}

tapply = function (X, INDEX, FUN = NULL, ..., simplify = TRUE, drop = TRUE)
{
    FUN <- if (!is.null(FUN))
        match.fun(FUN)
    if (!is.list(INDEX))
        INDEX <- list(INDEX)
    INDEX <- lapply(INDEX, as.factor)
    nI <- length(INDEX)
    if (!nI)
        stop("'INDEX' is of length zero")
    if (!all(lengths(INDEX) == length(X)))
        stop("arguments must have same length")
    namelist <- lapply(INDEX, levels)
    extent <- lengths(namelist, use.names = FALSE)
    cumextent <- cumprod(extent)
    if (cumextent[nI] > .Machine$integer.max)
        stop("total number of levels >= 2^31")
    storage.mode(cumextent) <- "integer"
    ngroup <- cumextent[nI]
    group <- as.integer(INDEX[[1L]])
    if (nI > 1L)
        for (i in 2L:nI) group <- group + cumextent[i - 1L] *
        (as.integer(INDEX[[i]]) - 1L)
    if (is.null(FUN))
        return(group)
    levels(group) <- as.character(seq_len(ngroup))
    class(group) <- "factor"
    ans <- split(X, group)
    names(ans) <- NULL
    if (drop) {
        index <- as.logical(lengths(ans))
    } else {
        index <- rep(TRUE, length(ans))
    }
    ans <- lapply(X = ans[index], FUN = FUN)
    if (simplify && all(lengths(ans) == 1L)) {
        ansmat <- array(dim = extent, dimnames = namelist)
        ans <- unlist(ans, recursive = FALSE)
    } else {
        ansmat <- array(vector("list", prod(extent)), dim = extent,
                        dimnames = namelist)
    }
    if (length(ans)) {
        ansmat[index] <- ans
    }
    ansmat
}

#' Weighted quantiles
#'
#' Treats the weights as frequencies: R's default (type 7) quantile of
#' the data with each value repeated by its weight, interpolated in the
#' same way for non-integer weights (as Hmisc's `wtd.quantile()`).
#' Values with zero weight are dropped.
#'
#' @param x A numeric vector without missing values
#' @param weights Non-negative weights, one for each value in `x`
#' @param probs Probabilities between 0 and 1
#' @return The quantiles, one for each of `probs`
#' @keywords internal
wtdQuantile = function(x, weights, probs) {
    keep <- weights > 0
    x <- x[keep]
    weights <- weights[keep]

    values <- sort(unique(x))
    cumWeights <- cumsum(as.vector(rowsum(weights, x)))
    n <- cumWeights[length(cumWeights)]

    # the value at (possibly non-integer) position k in the sorted data
    at <- function(k) values[pmin(findInterval(k, cumWeights, left.open=TRUE) + 1, length(values))]

    pos <- 1 + (n - 1) * probs
    low <- pmax(floor(pos), 1)
    high <- pmin(low + 1, n)
    frac <- pos %% 1
    (1 - frac) * at(low) + frac * at(high)
}

#' ROC curve
#'
#' The true and false positive rates when classifying as positive the
#' cases scoring at or above each cutoff: `Inf` (no positives), then the
#' distinct scores from high to low (as ROCR's `prediction()`).
#'
#' @param scores The predicted scores, e.g. fitted probabilities
#' @param labels The observed classes, coded 0 and 1
#' @param weights Frequency weights, one for each case; cases with zero
#'     weight are dropped
#' @return A data frame with columns `cutoff`, `tpr` and `fpr`
#' @keywords internal
rocCurve = function(scores, labels, weights=rep(1, length(scores))) {
    keep <- weights > 0
    scores <- scores[keep]
    labels <- labels[keep]
    weights <- weights[keep]

    # rowsum() groups by -scores, i.e. from the highest score down
    tp <- cumsum(rowsum(weights * (labels == 1), -scores)[, 1])
    fp <- cumsum(rowsum(weights * (labels == 0), -scores)[, 1])

    data.frame(
        cutoff=c(Inf, sort(unique(scores), decreasing=TRUE)),
        tpr=c(0, tp) / tp[length(tp)],
        fpr=c(0, fp) / fp[length(fp)])
}

#' Area under the ROC curve
#'
#' Sums the trapezoids under the curve, so tied scores count half.
#'
#' @param roc A ROC curve from `rocCurve()`
#' @return The area under the curve
#' @keywords internal
rocAUC = function(roc) {
    sum(diff(roc$fpr) * (roc$tpr[-1] + roc$tpr[-nrow(roc)]) / 2)
}

listItems <- function(self, items, quote = '\'') {

    items <- vapply(items, function(x) paste0(quote, x, quote), '', USE.NAMES=FALSE)

    if (length(items) == 1) {

        l <- items

    } else if (length(items) == 2) {

        l <- jmvcore::format(.('{item1} and {item2}'), item1=items[1], item2=items[2])

    } else {

        l <- items[1]
        for (i in seq(2, length(items)-1))
            l <- jmvcore::format(.('{list}, {nextItem}'), list=l, nextItem=items[i])
        l <- jmvcore::format(.('{list}, and {lastItem}'), list=l, lastItem=items[length(items)])
    }

    return(l)
}

#' Set a global analysis notice
#'
#' @param self The analysis object
#' @param message The message to set
#' @param name The name of the notice
#' @param type The type of the notice
#' @keywords internal
setAnalysisNotice = function(self, message, name, type) {
    notice <- jmvcore::Notice$new(
        options = self$options,
        name = 'warningMessage',
        type = jmvcore::NoticeType$STRONG_WARNING
    )
    notice$setContent(message)
    self$results$insert(1, notice)
}

#' Set treatment contrasts on the factors of a data frame
#'
#' The contrasts travel with the data (and the model frame), so the
#' results don't depend on the global `contrasts` option.
#'
#' @param data The data frame
#' @return The data frame with treatment contrasts on its factors
#' @keywords internal
setTreatmentContrasts = function(data) {
    for (name in names(data)) {
        if (is.factor(data[[name]]) && nlevels(data[[name]]) > 1)
            stats::contrasts(data[[name]]) <- 'contr.treatment'
    }
    return(data)
}

#' Evaluate an expression with emmeans options set
#'
#' The previous emmeans options are restored afterwards, so the analysis
#' doesn't change them for the rest of the R session.
#'
#' @param expr The expression to evaluate
#' @param ... The emmeans options, passed to `emmeans::emm_options()`
#' @return The value of `expr`
#' @keywords internal
withEmmOptions = function(expr, ...) {
    old <- options('emmeans')
    on.exit(options(old))
    emmeans::emm_options(...)
    expr
}
