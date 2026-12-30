# Six differences with a zero and ties, as in testttestps.R; the references
# are SPSS 31's (signs flipped from its post - pre):
#   without the zero, ranks of the sizes 1, 1, 2, 2, 3: 1.5, 1.5, 3.5, 3.5, 5
#   5 differences, so 32 ways to give them signs
d0 <- c(0, 1, -1, 2, 2, 3)

# Six differences without zeros or ties: 64 ways to give them signs
dNoTies <- c(1, -0.5, 2, 2.5, 3, 4)

# 70 differences with zeros and ties, for the normal approximation
dBig <- ((0:69 * 13) %% 9) - 3

testthat::test_that("signedRankTest: W sums the ranks of the positive differences, without zeros", {
    # GIVEN differences with a zero and ties
    # WHEN the signed-rank test is computed
    r <- jmv:::signedRankTest(d0)

    # THEN W sums the positive ranks, the zero left out
    #   1.5 + 3.5 + 3.5 + 5 = 13.5
    testthat::expect_equal(r$w, 13.5)
    testthat::expect_equal(r$nZero, 1)
})

testthat::test_that("signedRankTest: exact two-sided p with ties", {
    # GIVEN differences with a zero and ties
    # WHEN the signed-rank test is computed
    r <- jmv:::signedRankTest(d0)

    # THEN p is exact: 6 of the 32 ways to give the ranks signs are at least
    # as far from the mean of 7.5 (SPSS .188)
    testthat::expect_true(r$exact)
    testthat::expect_equal(r$p, 6 / 32)
})

testthat::test_that("signedRankTest: exact one-sided p", {
    # GIVEN differences with and without ties
    # WHEN the hypothesis is that they are positive
    # THEN p is the share of sign patterns with a W at least as large
    #   with ties 3 of 32 (SPSS .094), without 2 of 64
    testthat::expect_equal(jmv:::signedRankTest(d0, "greater")$p, 3 / 32)
    testthat::expect_equal(jmv:::signedRankTest(dNoTies, "greater")$p, 2 / 64)
})

testthat::test_that("signedRankTest: exact one-sided p for the other direction", {
    # GIVEN differences without ties, mostly positive (W = 20)
    # WHEN the hypothesis is that they are negative
    # THEN p is the share of sign patterns with a W of 20 or less
    #   all but the 1 pattern with W = 21
    testthat::expect_equal(jmv:::signedRankTest(dNoTies, "less")$p, 63 / 64)
})

testthat::test_that("signedRankTest: estimate is the median of the Walsh averages, zeros included", {
    # GIVEN differences with and without a zero
    # WHEN the signed-rank test is computed
    # THEN the estimate is the median of the Walsh averages of all of them
    #   with the zero 1, as SPSS (1.5 without it)
    testthat::expect_equal(jmv:::signedRankTest(d0)$estimate, 1)
    testthat::expect_equal(jmv:::signedRankTest(dNoTies)$estimate, 2)
})

testthat::test_that("signedRankTest: exact interval keeps at least the nominal coverage", {
    # GIVEN six differences, so 21 Walsh averages
    # WHEN the signed-rank test is computed
    # THEN the interval runs from the 1st to the 21st Walsh average, as
    # P(T <= 0) = 1/64 is the last tail below .025: coverage 96.9%
    #   (SPSS gives -0.5 to 2.5 for d0, which covers only 93.75%)
    r <- jmv:::signedRankTest(d0)
    testthat::expect_equal(c(r$cil, r$ciu), c(-1, 3))
    r <- jmv:::signedRankTest(dNoTies)
    testthat::expect_equal(c(r$cil, r$ciu), c(-0.5, 4))
})

testthat::test_that("signedRankTest: interval is unbounded for very few differences", {
    # GIVEN two differences, so 4 sign patterns
    # WHEN the signed-rank test is computed
    r <- jmv:::signedRankTest(c(1, 2))

    # THEN no pair of Walsh averages covers 95%, so the interval is unbounded
    testthat::expect_equal(c(r$cil, r$ciu), c(-Inf, Inf))
})

testthat::test_that("signedRankTest: normal approximation from 50 non-zero differences", {
    # GIVEN 70 differences, 62 of them non-zero, with ties
    # WHEN the signed-rank test is computed
    r <- jmv:::signedRankTest(dBig)

    # THEN p comes from the normal approximation, corrected for ties and
    # continuity (SPSS .002)
    testthat::expect_false(r$exact)
    testthat::expect_equal(r$w, 1412.5)
    testthat::expect_equal(r$p, 0.002125617739, tolerance = 1e-9)

    # AND the estimate and its interval match SPSS
    testthat::expect_equal(c(r$estimate, r$cil, r$ciu), c(1, 0.5, 1.5))
})

testthat::test_that("signedRankTest: memory grows with the differences, not with their pairs", {
    # GIVEN 8000 differences, so 32 million Walsh averages (256 MB)
    d <- ((0:7999 * 13) %% 101) - 40

    # WHEN the signed-rank test is computed
    maxUsedMb <- function() { g <- gc(); sum(g[, ncol(g)]) }
    gc(reset = TRUE)
    before <- maxUsedMb()
    r <- jmv:::signedRankTest(d)
    used <- maxUsedMb() - before

    # THEN it never holds all the Walsh averages at once: it uses less than
    # half of what they alone would take
    testthat::expect_lt(used, 128)
    testthat::expect_false(r$exact)
})
