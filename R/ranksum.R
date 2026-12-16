#' Mann-Whitney U test
#'
#' The rank sum test, its Hodges-Lehmann estimate and the estimate's
#' confidence interval, computed without `wilcox.test()`, whose result for
#' tied data differs between R versions.
#'
#' The p-value is exact, from the permutation distribution of the rank sum
#' given the data (ties as midranks), when both groups have fewer than 50
#' cases; otherwise it comes from the normal approximation with the
#' tie-corrected variance and a continuity correction. A two-sided exact p
#' counts the arrangements at least as far from the mean as the observed one,
#' as StatXact, SAS, coin and SPSS do.
#'
#' The estimate is the median of the pairwise differences `x - y`. Its
#' interval runs between two of the ordered differences, chosen from the
#' distribution of U without ties (exact below 50 cases a group, normal
#' otherwise), so its coverage is at least the nominal level (Hollander &
#' Wolfe). When no pair of differences reaches that level, the interval is
#' unbounded.
#'
#' @param x,y The two groups, without missing values
#' @param alternative `'two.sided'`, `'greater'` (x tends to be greater) or
#'     `'less'`
#' @param confLevel The confidence level of the interval
#' @return A list with `u` (U for `x`: the pairs where x is greater, ties
#'     counted as half), `p`, `estimate`, `cil`, `ciu`, and `exact` (whether
#'     p is exact)
#' @keywords internal
rankSumTest = function(x, y, alternative='two.sided', confLevel=0.95) {

    stopifnot( ! anyNA(x), ! anyNA(y))

    m <- length(x)
    n <- length(y)
    N <- m + n
    ranks <- rank(c(x, y))
    u <- sum(ranks[seq_len(m)]) - m * (m + 1) / 2
    exact <- m < 50 && n < 50

    if (exact) {
        # on the doubled scale, as midranks are multiples of 1/2
        ranks2 <- as.integer(round(2 * ranks))
        if (anyDuplicated(ranks2)) {
            counts <- rankSumNull(ranks2, m)
        } else {
            # without ties R's own distribution of U is the same, and faster
            counts <- numeric(N * (N + 1) + 1)
            counts[2 * (0:(m * n) + m * (m + 1) / 2) + 1] <- stats::dwilcox(0:(m * n), m, n)
        }
        p <- exactP(counts, 2 * sum(ranks[seq_len(m)]), m * (N + 1), alternative)
    } else {
        ties <- table(ranks)
        sigma <- sqrt(m * n / 12 * ((N + 1) - sum(ties ^ 3 - ties) / (N * (N - 1))))
        p <- normalP(u - m * n / 2, sigma, alternative)
    }

    # the k-th smallest of the m * n differences x - y, without forming them
    ys <- sort(y)
    tol <- 1e-12 * max(1, abs(x), abs(y))
    # (for each x, the ys below x - t: the pairs above t)
    below <- function(t) findInterval(x - t - tol, ys, left.open=TRUE)
    count <- function(t) sum(n - below(t))
    nextAbove <- function(t) {
        b <- below(t)
        min((x - ys[pmax(b, 1)])[b > 0])
    }
    between <- function(lo, hi) {
        from <- below(hi)
        len <- below(lo) - from
        rep(x, len) - ys[sequence(len, from=from + 1)]
    }
    kth <- function(k) selectOrdered(k, count, nextAbove, between,
                                     min(x) - max(y) - 1, max(x) - min(y), 2 * N)

    ci <- orderStatisticCI(kth, m * n, confLevel, alternative, function(alpha) {
        if (exact) {
            # the distribution of U without ties
            exactK(stats::dwilcox(0:(m * n), m, n), alpha)
        } else {
            max(1, round(m * n / 2 - stats::qnorm(1 - alpha) * sqrt(m * n * (N + 1) / 12)))
        }
    })

    list(u=u, p=p, estimate=orderedMedian(kth, m * n, count, nextAbove),
         cil=ci[1], ciu=ci[2], exact=exact)
}

#' The permutation distribution of a rank sum
#'
#' @param ranks2 The pooled ranks doubled, as integers (so midranks fit)
#' @param m The size of the group whose rank sum it is
#' @return The number of ways each doubled rank sum arises: element `i` for
#'     the sum `i - 1`
#' @keywords internal
rankSumNull = function(ranks2, m) {
    N <- length(ranks2)
    ranks2 <- sort(ranks2)
    before <- c(0, cumsum(ranks2))  # before[j + 1]: the sum of the j smallest
    # ways[s + 1, j + 1]: the ways to choose j of the items so far summing to s
    ways <- matrix(0, before[N + 1] + 1, m + 1)
    ways[1, 1] <- 1
    for (i in seq_len(N)) {
        r <- ranks2[i]
        # j downwards, so each item is chosen once; only the js that can
        # still reach m by the last item, over the sums j of the first
        # i - 1 items can make
        for (j in (min(i, m) - 1):max(0, m - N + i - 1)) {
            from <- (before[j + 1] + 1):(before[i] - before[i - j] + 1)
            ways[from + r, j + 2] <- ways[from + r, j + 2] + ways[from, j + 1]
        }
    }
    ways[, m + 1]
}

#' The p-value from an exact distribution
#'
#' @param counts The number of ways each value arises: element `i` for the
#'     value `i - 1`
#' @param observed,expected The observed value and the distribution's mean
#' @param alternative `'two.sided'`, `'greater'` or `'less'`
#' @return The p-value; two-sided, the probability of a value at least as far
#'     from the mean as the observed one
#' @keywords internal
exactP = function(counts, observed, expected, alternative) {
    values <- seq_along(counts) - 1
    prob <- counts / sum(counts)
    tol <- 1e-7
    p <- switch(alternative,
        greater=sum(prob[values >= observed - tol]),
        less=sum(prob[values <= observed + tol]),
        sum(prob[abs(values - expected) >= abs(observed - expected) - tol]))
    min(1, p)
}

#' The p-value from the normal approximation, with a continuity correction
#'
#' @param diff The statistic minus its mean
#' @param sigma The statistic's standard deviation
#' @param alternative `'two.sided'`, `'greater'` or `'less'`
#' @keywords internal
normalP = function(diff, sigma, alternative) {
    correction <- switch(alternative, greater=0.5, less=-0.5, sign(diff) * 0.5)
    z <- (diff - correction) / sigma
    switch(alternative,
        greater=stats::pnorm(z, lower.tail=FALSE),
        less=stats::pnorm(z),
        2 * min(stats::pnorm(z), stats::pnorm(z, lower.tail=FALSE)))
}

#' The position of an interval's lower bound among ordered values
#'
#' @param counts The distribution of the statistic without ties, from 0
#' @param alpha The probability allowed in one tail
#' @return The smallest k with P(statistic <= k) > alpha; 0 when even the
#'     most extreme values leave more than alpha in the tail
#' @keywords internal
exactK = function(counts, alpha) {
    cdf <- cumsum(counts) / sum(counts)
    which(cdf > alpha + 1e-12)[1] - 1
}

#' The k-th smallest of many values that are never formed
#'
#' Bisects on the value until at most `limit` values lie between the bounds,
#' then picks from those. Where one value occurs too often for the bounds to
#' get there, steps up through the values that occur instead. Memory grows
#' with the cases rather than with their pairs.
#'
#' @param k Which value, from 1
#' @param count A function of t giving how many values are at most t
#' @param nextAbove A function of t giving the smallest value above t
#' @param between A function of lo and hi giving the values above lo and at
#'     most hi
#' @param lo,hi Bounds with `count(lo) < k <= count(hi)`
#' @param limit The most values to pick from at once
#' @keywords internal
selectOrdered = function(k, count, nextAbove, between, lo, hi, limit) {
    nLo <- count(lo)
    nHi <- count(hi)
    for (i in 1:60) {
        if (nHi - nLo <= limit)
            return(sort(between(lo, hi))[k - nLo])
        mid <- (lo + hi) / 2
        nMid <- count(mid)
        if (nMid >= k) {
            hi <- mid
            nHi <- nMid
        } else {
            lo <- mid
            nLo <- nMid
        }
    }
    repeat {
        value <- nextAbove(lo)
        if (count(value) >= k)
            return(value)
        lo <- value
    }
}

#' The median of many values that are never formed
#'
#' @param kth A function of k giving the k-th smallest value
#' @param M The number of values
#' @param count,nextAbove As for `selectOrdered()`, to step from the lower
#'     middle value to the upper one
#' @keywords internal
orderedMedian = function(kth, M, count, nextAbove) {
    if (M %% 2 == 1)
        return(kth((M + 1) / 2))
    lower <- kth(M / 2)
    upper <- if (count(lower) >= M / 2 + 1) lower else nextAbove(lower)
    (lower + upper) / 2
}

#' An interval between two ordered values
#'
#' @param kth A function of k giving the k-th smallest of the pairwise
#'     differences or Walsh averages
#' @param M Their number
#' @param confLevel The confidence level
#' @param alternative `'two.sided'`, `'greater'` or `'less'`
#' @param position A function of the tail probability giving k, the lower
#'     bound's position (0 for none)
#' @return The lower and upper bounds: the k-th value from each end, or
#'     infinite on a side that's open or that no value reaches
#' @keywords internal
orderStatisticCI = function(kth, M, confLevel, alternative, position) {
    alpha <- 1 - confLevel
    k <- position(if (alternative == 'two.sided') alpha / 2 else alpha)
    lower <- if (k >= 1 && alternative != 'less') kth(k) else -Inf
    upper <- if (k >= 1 && alternative != 'greater') kth(M + 1 - k) else Inf
    c(lower, upper)
}
