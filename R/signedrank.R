#' Wilcoxon signed-rank test
#'
#' The signed-rank test, its Hodges-Lehmann estimate and the estimate's
#' confidence interval, computed without `wilcox.test()`, whose result for
#' tied data differs between R versions.
#'
#' Zero differences are left out of the test, as in Wilcoxon's test. The
#' p-value is exact, from the distribution of W over the ways to give the
#' ranks signs (ties as midranks), when fewer than 50 differences are left;
#' otherwise it comes from the normal approximation with the tie-corrected
#' variance and a continuity correction. A two-sided exact p counts the sign
#' patterns at least as far from the mean as the observed one.
#'
#' The estimate is the median of the Walsh averages of all differences,
#' zeros included, as SPSS's: the zeros are observations of the difference.
#' Its interval runs between two of the ordered Walsh averages, chosen from
#' the distribution without ties (exact below 50 differences, normal
#' otherwise), so its coverage is at least the nominal level. When no pair of
#' averages reaches that level, the interval is unbounded.
#'
#' @param d The differences, without missing values
#' @param alternative `'two.sided'`, `'greater'` (the differences tend to be
#'     positive) or `'less'`
#' @param confLevel The confidence level of the interval
#' @return A list with `w` (the sum of the ranks of the positive
#'     differences), `p`, `estimate`, `cil`, `ciu`, `exact` (whether p is
#'     exact) and `nZero` (the zero differences left out of the test)
#' @keywords internal
signedRankTest = function(d, alternative='two.sided', confLevel=0.95) {

    stopifnot( ! anyNA(d))

    nonZero <- d[d != 0]
    n <- length(nonZero)
    ranks <- rank(abs(nonZero))
    w <- sum(ranks[nonZero > 0])
    exact <- n < 50

    if (exact) {
        # on the doubled scale, as midranks are multiples of 1/2
        ranks2 <- as.integer(round(2 * ranks))
        p <- exactP(signedRankNull(ranks2), 2 * w, sum(ranks2) / 2, alternative)
    } else {
        ties <- table(ranks)
        sigma <- sqrt(n * (n + 1) * (2 * n + 1) / 24 - sum(ties ^ 3 - ties) / 48)
        p <- normalP(w - n * (n + 1) / 4, sigma, alternative)
    }

    # the k-th smallest of the Walsh averages (d_i + d_j) / 2, i <= j,
    # without forming them
    nAll <- length(d)
    ds <- sort(d)
    first <- seq_len(nAll) - 1
    tol <- 1e-12 * max(1, abs(d))
    # (for each d_i, the last j >= i - 1 whose average with it is at most t)
    upTo <- function(t) pmax(findInterval(2 * t - ds + tol, ds), first)
    count <- function(t) sum(upTo(t) - first)
    nextAbove <- function(t) {
        j <- upTo(t) + 1
        ok <- j <= nAll
        min((ds[ok] + ds[j[ok]]) / 2)
    }
    between <- function(lo, hi) {
        from <- upTo(lo)
        len <- upTo(hi) - from
        (rep(ds, len) + ds[sequence(len, from=from + 1)]) / 2
    }
    kth <- function(k) selectOrdered(k, count, nextAbove, between, ds[1] - 1, ds[nAll], 2 * nAll)
    M <- nAll * (nAll + 1) / 2

    ci <- orderStatisticCI(kth, M, confLevel, alternative, function(alpha) {
        if (nAll < 50) {
            # the distribution of W without ties: the doubled sums are even
            counts <- signedRankNull(2L * seq_len(nAll))
            exactK(counts[seq(1, length(counts), by=2)], alpha)
        } else {
            max(1, round(M / 2 - stats::qnorm(1 - alpha) * sqrt(nAll * (nAll + 1) * (2 * nAll + 1) / 24)))
        }
    })

    list(w=w, p=p, estimate=orderedMedian(kth, M, count, nextAbove), cil=ci[1], ciu=ci[2],
         exact=exact, nZero=sum(d == 0))
}

#' The distribution of a signed-rank sum
#'
#' @param ranks2 The ranks doubled, as integers (so midranks fit)
#' @return The number of sign patterns giving each doubled sum of the
#'     positive ranks: element `i` for the sum `i - 1`
#' @keywords internal
signedRankNull = function(ranks2) {
    total <- sum(ranks2)
    ways <- c(1, numeric(total))
    for (r in ranks2)
        ways <- ways + c(numeric(r), ways[seq_len(total + 1 - r)])
    ways
}
