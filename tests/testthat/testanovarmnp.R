# Nine cases measured three times, with ties within cases and m2 missing in
# the eighth, used throughout this file
rmnpData <- data.frame(
    m1 = c(4, 3, 6, 2, 5, 3, 1, 5, 4),
    m2 = c(6, 5, 6, 4, 7, 3, 4, NA, 8),
    m3 = c(7, 5, 9, 3, 8, 6, 5, 6, 7)
)

# Statistics

testthat::test_that("anovaRMNP: Friedman test", {
    # GIVEN three measures, with ties within cases and one case incomplete
    # WHEN the test is run
    r <- jmv::anovaRMNP(rmnpData, measures = c("m1", "m2", "m3"))

    # THEN χ² is corrected for ties, using the 8 complete cases
    #   Reference: NPAR TESTS /FRIEDMAN in SPSS 31
    testthat::expect_equal(cellValue(r$table, 1, "stat"), 11.241379, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$table, 1, "df"), 2)
    testthat::expect_equal(cellValue(r$table, 1, "p"), 0.0036221422, tolerance = 1e-6)
})

testthat::test_that("anovaRMNP: Durbin-Conover pairwise comparisons", {
    # GIVEN three measures, with rank sums 9, 17.5 and 21.5 over 8 cases
    # WHEN the pairwise comparisons are requested
    r <- jmv::anovaRMNP(rmnpData, measures = c("m1", "m2", "m3"), pairs = TRUE)
    table <- r$comp$asDF

    # THEN each pair's difference in rank sums is divided by
    # sqrt(2 (b A - sum(R²)) / ((b - 1) (k - 1))), with b = 8 cases, k = 3
    # measures, A the sum of squared ranks (110.5) and 14 df
    #   Reference: Conover (1999), Practical Nonparametric Statistics, 5.8
    se <- sqrt(2 * (8 * 110.5 - (9^2 + 17.5^2 + 21.5^2)) / 14)
    t <- c(8.5, 12.5, 4) / se
    testthat::expect_equal(table$i1, c("m1", "m1", "m2"))
    testthat::expect_equal(table$i2, c("m2", "m3", "m3"))
    testthat::expect_equal(table$stat, t, tolerance = 1e-6)
    testthat::expect_equal(table$p, 2 * pt(t, 14, lower.tail = FALSE), tolerance = 1e-6)
})

testthat::test_that("anovaRMNP: Durbin-Conover comparisons match a published example", {
    # GIVEN Ctl, New and Old for 10 cases
    data <- data.frame(
        Ctl = c(18, 49, 33, 19, 24, 17, 48, 22, 35, 30),
        New = c(81, 32, 42, 62, 37, 44, 38, 47, 49, 31),
        Old = c(48, 31, 25, 22, 30, 30, 32, 15, 64, 50)
    )

    # WHEN the pairwise comparisons are requested
    r <- jmv::anovaRMNP(data, measures = c("Ctl", "New", "Old"), pairs = TRUE)

    # THEN they are the published ones
    #   Reference: real-statistics.com, Conover test; PMCMRplus 4.0
    #   durbinAllPairsTest()
    testthat::expect_equal(r$comp$asDF$stat, c(2.5, 0.5, 2.0))
    testthat::expect_equal(r$comp$asDF$p, c(0.02230802, 0.62313246, 0.06082147), tolerance = 1e-6)
})

testthat::test_that("anovaRMNP: descriptives use the complete cases", {
    # GIVEN three measures, with m2 missing in the eighth case
    # WHEN the descriptives are requested
    r <- jmv::anovaRMNP(rmnpData, measures = c("m1", "m2", "m3"), desc = TRUE)
    table <- r$desc$asDF

    # THEN the means and medians leave out that case for every measure
    testthat::expect_equal(table$level, c("m1", "m2", "m3"))
    testthat::expect_equal(table$mean, c(28, 43, 50) / 8)
    testthat::expect_equal(table$median, c(3.5, 5.5, 6.5))
})

testthat::test_that("anovaRMNP: names with spaces, symbols and other scripts", {
    # GIVEN three measures with spaces, symbols and non-Latin letters in
    # their names
    data <- rmnpData
    names(data) <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月")

    # WHEN the test, comparisons and descriptives are requested
    r <- jmv::anovaRMNP(data, measures = names(data), pairs = TRUE, desc = TRUE)

    # THEN the results are named after them
    testthat::expect_equal(cellValue(r$table, 1, "stat"), 11.241379, tolerance = 1e-6)
    testthat::expect_equal(r$comp$asDF$i2, c("y^2 * ш", "cov-1 / 月", "cov-1 / 月"))
    testthat::expect_equal(r$comp$asDF$stat[3], 1.8017705, tolerance = 1e-6)
    testthat::expect_equal(r$desc$asDF$level, names(data))
})

# Plots

testthat::test_that("anovaRMNP: plot of means and of medians", {
    for (type in c("means", "medians")) {
        # GIVEN three measures
        # WHEN the plot is requested
        r <- jmv::anovaRMNP(rmnpData, measures = c("m1", "m2", "m3"), plots = TRUE, plotType = type)

        # THEN it renders
        expectRenders(r$plot)
    }
})
