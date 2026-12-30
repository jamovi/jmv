# Two groups with ties across them, as in testttestis.R; the references
# are SPSS 31's:
#   a: 2.5, 3, 4.5, 6
#   b: 1, 1.5, 2, 3, 4.5, 6
#   10 values in 210 ways to choose the 4 of a
a <- c(2.5, 3, 4.5, 6)
b <- c(1, 1.5, 2, 3, 4.5, 6)

# Two groups without ties: 9 values in 126 ways to choose the 4 of a
noTiesA <- c(4, 6.5, 9, 10)
noTiesB <- c(1.5, 2, 3, 5, 7)

# Two groups of 60 with many ties, for the normal approximation
bigA <- (0:59 * 7) %% 11
bigB <- (0:59 * 5) %% 9

testthat::test_that("rankSumTest: U counts the pairs where x is greater, ties as half", {
    # GIVEN two groups with ties across them
    # WHEN the rank sum test is computed
    r <- jmv:::rankSumTest(a, b)

    # THEN U counts the pairs where a is greater, each tie as half
    #   3 + 3.5 + 4.5 + 5.5 = 16.5
    testthat::expect_equal(r$u, 16.5)
})

testthat::test_that("rankSumTest: exact two-sided p with ties counts outcomes as far from the mean", {
    # GIVEN two groups of four and six, with ties
    # WHEN the rank sum test is computed
    r <- jmv:::rankSumTest(a, b)

    # THEN p is exact: the share of the 210 arrangements whose rank sum is
    # at least as far from its mean as the observed one, 78 of them
    #   SPSS .371; R 4.6 doubles the one-sided p instead, .400
    testthat::expect_true(r$exact)
    testthat::expect_equal(r$p, 78 / 210)
})

testthat::test_that("rankSumTest: exact one-sided p", {
    # GIVEN two groups, with and without ties
    # WHEN the hypothesis is that the first is greater
    # THEN p is the share of arrangements with a rank sum at least as large
    #   with ties 42 of 210 (SPSS .200), without 7 of 126
    testthat::expect_equal(jmv:::rankSumTest(a, b, "greater")$p, 42 / 210)
    testthat::expect_equal(jmv:::rankSumTest(noTiesA, noTiesB, "greater")$p, 7 / 126)
})

testthat::test_that("rankSumTest: exact one-sided p for the other direction", {
    # GIVEN two groups without ties, where the first tends to be greater
    # WHEN the hypothesis is that the first is less
    # THEN p is the share of arrangements with a rank sum at most as large
    #   U for a is 17; U is 18 or more in 4 of the 126 arrangements
    testthat::expect_equal(jmv:::rankSumTest(noTiesA, noTiesB, "less")$p, 122 / 126)
})

testthat::test_that("rankSumTest: without ties both two-sided rules agree", {
    # GIVEN two groups without ties, whose distribution is symmetric
    # WHEN the rank sum test is computed
    # THEN p is twice the one-sided p
    testthat::expect_equal(jmv:::rankSumTest(noTiesA, noTiesB)$p, 14 / 126)
})

testthat::test_that("rankSumTest: Hodges-Lehmann estimate is the median of the pairwise differences", {
    # GIVEN two groups of four and six
    # WHEN the rank sum test is computed
    # THEN the estimate is the median of the 24 differences a - b (SPSS)
    testthat::expect_equal(jmv:::rankSumTest(a, b)$estimate, 1.25)
})

testthat::test_that("rankSumTest: exact interval from the ordered differences", {
    # GIVEN two groups of four and six
    # WHEN the rank sum test is computed
    r <- jmv:::rankSumTest(a, b)

    # THEN the interval runs from the 3rd to the 22nd of the 24 ordered
    # differences, as P(U <= 2) = 4/210 is the last tail below .025
    #   SPSS and R 4.6.0: -2 to 4
    testthat::expect_equal(c(r$cil, r$ciu), c(-2, 4))
})

testthat::test_that("rankSumTest: one-sided interval is open on one side", {
    # GIVEN two groups of four and six
    # WHEN the hypothesis is that the first is greater
    r <- jmv:::rankSumTest(a, b, "greater")

    # THEN the interval has a lower bound only
    testthat::expect_equal(r$ciu, Inf)
    testthat::expect_true(is.finite(r$cil))
})

testthat::test_that("rankSumTest: interval is unbounded when no difference reaches the level", {
    # GIVEN a group of one and a group of two, so 3 arrangements
    # WHEN the rank sum test is computed
    r <- jmv:::rankSumTest(1, c(2, 3))

    # THEN no pair of differences covers 95%, so the interval is unbounded
    testthat::expect_equal(c(r$cil, r$ciu), c(-Inf, Inf))

    # AND p is still given
    testthat::expect_equal(r$p, 2 / 3)
})

testthat::test_that("rankSumTest: normal approximation from 50 cases in a group", {
    # GIVEN two groups of 60 with ties
    # WHEN the rank sum test is computed
    r <- jmv:::rankSumTest(bigA, bigB)

    # THEN p comes from the normal approximation, corrected for ties and
    # continuity (SPSS, without the continuity correction, .068)
    testthat::expect_false(r$exact)
    testthat::expect_equal(r$u, 2146.5)
    testthat::expect_equal(r$p, 0.06804605152, tolerance = 1e-9)

    # AND the estimate and its interval match SPSS
    testthat::expect_equal(c(r$estimate, r$cil, r$ciu), c(1, 0, 2))
})

testthat::test_that("rankSumTest: a group of 50 already uses the normal approximation", {
    # GIVEN a group of 49 or 50 against a group of 10
    # WHEN the rank sum test is computed
    # THEN only the group of 49 gets an exact p
    testthat::expect_true(jmv:::rankSumTest(1:49, 1:10 + 0.5)$exact)
    testthat::expect_false(jmv:::rankSumTest(1:50, 1:10 + 0.5)$exact)
})

testthat::test_that("rankSumTest: memory grows with the cases, not with the pairs", {
    # GIVEN two groups of 3000, so 9 million pairwise differences (72 MB)
    x <- (0:2999 * 7) %% 101
    y <- (0:2999 * 5) %% 97

    # WHEN the rank sum test is computed
    maxUsedMb <- function() { g <- gc(); sum(g[, ncol(g)]) }
    gc(reset = TRUE)
    before <- maxUsedMb()
    r <- jmv:::rankSumTest(x, y)
    used <- maxUsedMb() - before

    # THEN it never holds all the differences at once: it uses less than half
    # of what they alone would take
    testthat::expect_lt(used, 36)
    testthat::expect_false(r$exact)
})
