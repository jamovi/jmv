# Seven scores, tested against 5 throughout this file:
#   score: 4, 6.5, 8.5, 10, 2.5, 8, 9.5
#   mean 7, sum of squares 48, variance 8
#   differences from 5: -1, 1.5, 3.5, 5, -2.5, 3, 4.5
#     none zero, and no two the same size
sevenScores <- data.frame(score = c(4, 6.5, 8.5, 10, 2.5, 8, 9.5))

# Six scores with one at 5 and ties, for the Wilcoxon signed-rank test:
#   differences from 5: 0, 1, -1, 2, 2, 3
#   without the zero, ranks of the sizes 1, 1, 2, 2, 3: 1.5, 1.5, 3.5, 3.5, 5
#   positive ranks 1.5 + 3.5 + 3.5 + 5 = 13.5 of 1 + 2 + 3 + 4 + 5 = 15
withTies <- data.frame(score = c(5, 6, 4, 7, 7, 8))

# Statistics

testthat::test_that("ttestOneS: Student's t, df and p", {
    # GIVEN seven scores
    # WHEN they are tested against 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5)

    # THEN t is the difference from 5 over the standard error
    #   se = sqrt(8 / 7) = 1.069045
    #   t  = (7 - 5) / 1.069045 = 1.870829
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), 1.870829, tolerance = 1e-6)

    # AND df is n - 1 = 6
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 6)

    # AND p is two-sided
    #   Reference: 2 * pt(-1.870829, 6) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.1105517, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: the test value is 0 by default", {
    # GIVEN seven scores
    # WHEN no test value is given
    r <- jmv::ttestOneS(sevenScores, vars = "score")

    # THEN t is the mean over the standard error
    #   t = 7 / sqrt(8 / 7) = 6.547900
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), 6.547900, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: Wilcoxon W and its exact p without zeros or ties", {
    # GIVEN seven scores whose differences from 5 have no zeros and no ties
    # WHEN the Wilcoxon signed-rank test is run against 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE)

    # THEN W is the sum of the ranks of the positive differences
    #   sizes 1, 1.5, 2.5, 3, 3.5, 4.5, 5 rank 1 to 7; 1 and 2.5 are negative
    #   W = 28 - (1 + 3) = 24
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[wilc]"), 24)

    # AND p is the exact two-sided p
    #   W is 24 or more, or 4 or less, in 14 of the 128 ways to give the
    #   ranks signs
    testthat::expect_equal(cellValue(r$ttest, "score", "p[wilc]"), 14 / 128)
})

testthat::test_that("ttestOneS: Wilcoxon drops scores at the test value, with an exact p", {
    # GIVEN six scores, one at 5, with ties
    # WHEN the Wilcoxon signed-rank test is run against 5
    r <- jmv::ttestOneS(withTies, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE)

    # THEN W is the sum of the positive ranks, without the zero
    #   W = 13.5
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[wilc]"), 13.5)

    # AND p is exact, ties included: 6 of the 32 ways to give the five ranks
    # signs are at least as far from the mean of 7.5
    #   Reference: SPSS 31, exact two-sided .188
    testthat::expect_equal(cellValue(r$ttest, "score", "p[wilc]"), 6 / 32)
})

testthat::test_that("ttestOneS: one-sided Wilcoxon p", {
    # GIVEN seven scores, mostly above 5
    # WHEN the hypothesis is that they are greater than 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE, hypothesis = "gt")

    # THEN p is the exact one-sided p
    #   W is 24 or more in 7 of the 128 ways to give the ranks signs
    testthat::expect_equal(cellValue(r$ttest, "score", "p[wilc]"), 7 / 128)
})

testthat::test_that("ttestOneS: Bayes factor and its error", {
    # GIVEN seven scores
    # WHEN the Bayes factor against 5 is requested, with the default prior width 0.707
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, bf = TRUE)

    # THEN BF10 and its error match BayesFactor for the differences from 5
    #   Reference: ttestBF(x = c(-1, 1.5, 3.5, 5, -2.5, 3, 4.5), rscale = 0.707)
    #   in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 1.118221, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 0.0002218522, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: Bayes factor with another prior width", {
    # GIVEN seven scores
    # WHEN the Bayes factor against 5 is requested with prior width 1
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, bf = TRUE, bfPrior = 1)

    # THEN BF10 and its error match BayesFactor
    #   Reference: ttestBF(x = c(-1, 1.5, 3.5, 5, -2.5, 3, 4.5), rscale = 1)
    #   in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 0.9872774, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 4.611052e-08, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: one-sided Bayes factor", {
    # GIVEN seven scores
    # WHEN the hypothesis is that they are greater than 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, bf = TRUE, hypothesis = "gt")

    # THEN BF10 is for a positive difference only
    #   Reference: ttestBF(x = c(-1, 1.5, 3.5, 5, -2.5, 3, 4.5), rscale = 0.707,
    #   nullInterval = c(0, Inf)) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 2.073136, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 2.069017e-07, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: one-sided p when the scores are expected to be greater", {
    # GIVEN seven scores
    # WHEN the hypothesis is that they are greater than 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, hypothesis = "gt")

    # THEN p is the upper tail of t = 1.870829 on 6 df, half the two-sided p
    #   Reference: pt(1.870829, 6, lower.tail = FALSE) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.05527587, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: one-sided p when the scores are expected to be smaller", {
    # GIVEN seven scores
    # WHEN the hypothesis is that they are smaller than 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, hypothesis = "lt")

    # THEN p is the lower tail of t = 1.870829 on 6 df
    #   Reference: pt(1.870829, 6) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.9447241, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: mean difference and its confidence interval", {
    # GIVEN seven scores
    # WHEN the mean difference from 5 and its 95% CI are requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, meanDiff = TRUE, ci = TRUE)

    # THEN the difference is 7 - 5 = 2
    testthat::expect_equal(cellValue(r$ttest, "score", "md[stud]"), 2)

    # AND its CI is 2 +/- qt(0.975, 6) * sqrt(8 / 7), around the difference
    # rather than the mean
    #   Reference: t.test(c(4, 6.5, 8.5, 10, 2.5, 8, 9.5), mu = 5)$conf.int - 5
    #   in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[stud]"), -0.6158588, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[stud]"), 4.615859, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: confidence interval of the mean difference at another width", {
    # GIVEN seven scores
    # WHEN the 90% CI of the mean difference from 5 is requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, meanDiff = TRUE, ci = TRUE, ciWidth = 90)

    # THEN it is 2 +/- qt(0.95, 6) * sqrt(8 / 7)
    #   Reference: t.test(c(4, 6.5, 8.5, 10, 2.5, 8, 9.5), mu = 5,
    #   conf.level = 0.9)$conf.int - 5 in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[stud]"), -0.0773471, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[stud]"), 4.077347, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: Cohen's d and its confidence interval", {
    # GIVEN seven scores
    # WHEN Cohen's d against 5 and its 95% confidence interval are requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, effectSize = TRUE, ciES = TRUE)

    # THEN d is the difference from 5 over the standard deviation
    #   d = 2 / sqrt(8) = 0.7071068
    testthat::expect_equal(cellValue(r$ttest, "score", "es[stud]"), 0.7071068, tolerance = 1e-6)

    # AND its confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST /TESTVAL=5 /VARIABLES=score /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.95) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, "score", "ciles[stud]"), -0.1526837, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciues[stud]"), 1.522598, tolerance = 1e-5)
})

testthat::test_that("ttestOneS: Cohen's d confidence interval at another width", {
    # GIVEN seven scores
    # WHEN Cohen's d against 5 and its 90% confidence interval are requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, effectSize = TRUE, ciES = TRUE, ciWidthES = 90)

    # THEN the confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST /TESTVAL=5 /VARIABLES=score /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.90) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, "score", "ciles[stud]"), -0.02063122, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciues[stud]"), 1.385322, tolerance = 1e-5)
})

testthat::test_that("ttestOneS: Hodges-Lehmann estimate and its confidence interval", {
    # GIVEN seven scores
    # WHEN the Wilcoxon test against 5 is run with the estimate and its CI
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN the estimate is the median of the 28 Walsh averages of the
    # differences from 5
    testthat::expect_equal(cellValue(r$ttest, "score", "md[wilc]"), 2.125, tolerance = 1e-6)

    # AND its interval runs from the 3rd to the 26th Walsh average, as
    # P(W <= 2) = 3/128 is the last tail below .025
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[wilc]"), -1, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[wilc]"), 4.5, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: Hodges-Lehmann estimate keeps scores at the test value", {
    # GIVEN six scores, one at 5, with ties
    # WHEN the Wilcoxon test against 5 is run with the estimate and its CI
    r <- jmv::ttestOneS(withTies, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN the estimate is the median of the Walsh averages of all six
    # differences from 5, the zero included (SPSS 31)
    testthat::expect_equal(cellValue(r$ttest, "score", "md[wilc]"), 1)

    # AND its interval runs from the smallest to the largest Walsh average
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[wilc]"), -1)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[wilc]"), 3)
})

testthat::test_that("ttestOneS: rank-biserial correlation", {
    # GIVEN seven scores, mostly above 5
    # WHEN the rank-biserial correlation is requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE, effectSize = TRUE)

    # THEN it is the share of the rank sum that is positive minus the share
    # that is negative, so it has the sign of the difference from 5
    #   r = (24 - 4) / 28 = 0.7142857
    testthat::expect_equal(cellValue(r$ttest, "score", "es[wilc]"), 0.7142857, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: rank-biserial correlation leaves out scores at the test value", {
    # GIVEN six scores, one at 5
    # WHEN the rank-biserial correlation is requested
    r <- jmv::ttestOneS(withTies, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE, effectSize = TRUE)

    # THEN the rank sum is that of the five other scores
    #   r = (13.5 - 1.5) / 15 = 0.8
    testthat::expect_equal(cellValue(r$ttest, "score", "es[wilc]"), 0.8, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: descriptives", {
    # GIVEN seven scores
    # WHEN the descriptives are requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", desc = TRUE)

    # THEN N, mean and median are shown
    testthat::expect_equal(cellValue(r$descriptives, "score", "num"), 7)
    testthat::expect_equal(cellValue(r$descriptives, "score", "mean"), 7)
    testthat::expect_equal(cellValue(r$descriptives, "score", "median"), 8)

    # AND the SD is sqrt(8) = 2.828427, and the SE is sqrt(8 / 7) = 1.069045
    testthat::expect_equal(cellValue(r$descriptives, "score", "sd"), 2.828427, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$descriptives, "score", "se"), 1.069045, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: Shapiro-Wilk test", {
    # GIVEN seven scores
    # WHEN the normality test is requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, norm = TRUE)

    # THEN it tests the differences from 5
    #   Reference: shapiro.test(c(-1, 1.5, 3.5, 5, -2.5, 3, 4.5)) in R 4.6.0
    testthat::expect_equal(cellValue(r$normality, "score", "w"), 0.9136066, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$normality, "score", "p"), 0.42141, tolerance = 1e-6)
})

# Output shape

testthat::test_that("ttestOneS: one row per variable, in the order given", {
    # GIVEN two variables
    data <- data.frame(sevenScores, other = c(1, 2, 3, 4, 5, 6, 7))

    # WHEN both are tested, other first
    r <- jmv::ttestOneS(data, vars = c("other", "score"))

    # THEN the table has a row for each, in that order
    testthat::expect_equal(r$ttest$asDF[["var[stud]"]], c("other", "score"))
})

# Data handling

testthat::test_that("ttestOneS: missing values are excluded per variable by default", {
    # GIVEN a second variable, missing in the last row
    data <- data.frame(sevenScores, other = c(1, 2, 3, 4, 5, 6, NA))

    # WHEN both are tested
    r <- jmv::ttestOneS(data, vars = c("score", "other"), testValue = 5)

    # THEN score still uses all seven rows: df = 7 - 1
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 6)
})

testthat::test_that("ttestOneS: listwise exclusion drops rows missing in any variable", {
    # GIVEN a second variable, missing in the last row
    data <- data.frame(sevenScores, other = c(1, 2, 3, 4, 5, 6, NA))

    # WHEN both are tested with listwise exclusion
    r <- jmv::ttestOneS(data, vars = c("score", "other"), testValue = 5, miss = "listwise")

    # THEN score loses that row too: df = 6 - 1 = 5
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 5)

    # AND t uses the first six scores
    #   Reference: t.test(c(4, 6.5, 8.5, 10, 2.5, 8), mu = 5) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), 1.359225, tolerance = 1e-6)
})

testthat::test_that("ttestOneS: variable names with spaces", {
    # GIVEN seven scores, in a variable with a space in its name
    data <- data.frame(`my score` = sevenScores$score, check.names = FALSE)

    # WHEN they are tested against 5
    r <- jmv::ttestOneS(data, vars = "my score", testValue = 5)

    # THEN the result is the same as with a plain name
    testthat::expect_equal(cellValue(r$ttest, "my score", "stat[stud]"), 1.870829, tolerance = 1e-6)
})

# Rejections and notices

testthat::test_that("ttestOneS: footnote with fewer than two observations", {
    # GIVEN one score
    data <- data.frame(score = 5)

    # WHEN the t-test is run
    r <- jmv::ttestOneS(data, vars = "score")

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Variable does not contain enough observations")
})

testthat::test_that("ttestOneS: footnote for infinite values", {
    # GIVEN scores with an infinite value
    data <- data.frame(score = c(4, 6.5, Inf, 10, 2.5, 8, 9.5))

    # WHEN the t-test is run
    r <- jmv::ttestOneS(data, vars = "score")

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Variable contains infinite values")
})

testthat::test_that("ttestOneS: Wilcoxon footnote says the p-value is exact", {
    # GIVEN seven scores
    # WHEN the Wilcoxon signed-rank test is run against 5
    r <- jmv::ttestOneS(sevenScores, vars = "score", testValue = 5, students = FALSE, wilcoxon = TRUE)

    # THEN p has a footnote saying it's exact
    cell <- r$ttest$getCell(rowKey = "score", "p[wilc]")
    testthat::expect_equal(unlist(cell$footnotes), "Exact p-value")
})

testthat::test_that("ttestOneS: Wilcoxon footnote for infinite values", {
    # GIVEN scores with an infinite value
    data <- data.frame(score = c(4, 6.5, Inf, 10, 2.5, 8, 9.5))

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestOneS(data, vars = "score", students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Variable contains infinite values")
})

testthat::test_that("ttestOneS: footnote when every score is the same", {
    # GIVEN scores that are all 3
    data <- data.frame(score = c(3, 3, 3, 3))

    # WHEN the t-test is run
    r <- jmv::ttestOneS(data, vars = "score", testValue = 1)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestOneS: Wilcoxon footnote when every score is at the test value", {
    # GIVEN scores that are all 3
    data <- data.frame(score = c(3, 3, 3, 3))

    # WHEN the Wilcoxon signed-rank test is run against 3
    r <- jmv::ttestOneS(data, vars = "score", testValue = 3, students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestOneS: Bayes factor footnote when every score is at the test value", {
    # GIVEN scores that are all 3
    data <- data.frame(score = c(3, 3, 3, 3))

    # WHEN the Bayes factor against 3 is requested
    r <- jmv::ttestOneS(data, vars = "score", testValue = 3, students = FALSE, bf = TRUE)

    # THEN BF10 is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[bf]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestOneS: Wilcoxon footnote when a variable has no observations", {
    # GIVEN a variable whose values are all missing
    data <- data.frame(score = c(NA_real_, NA, NA))

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestOneS(data, vars = "score", students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Variable does not contain enough observations")
})

testthat::test_that("ttestOneS: Shapiro-Wilk footnote with fewer than three observations", {
    # GIVEN two observations
    data <- data.frame(score = c(1, 2))

    # WHEN the normality test is requested
    r <- jmv::ttestOneS(data, vars = "score", norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$normality$getCell(rowKey = "score", "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too few observations (N < 3) to compute statistic")
})

testthat::test_that("ttestOneS: Shapiro-Wilk footnote with more than 5000 observations", {
    # GIVEN 5001 observations, more than shapiro.test() accepts
    data <- data.frame(score = as.numeric(1:5001))

    # WHEN the normality test is requested
    r <- jmv::ttestOneS(data, vars = "score", norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$normality$getCell(rowKey = "score", "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too many observations (N > 5000) to compute statistic")
})

# Plots

testthat::test_that("ttestOneS: draws the descriptives plot", {
    # GIVEN seven scores
    # WHEN the descriptives plot is requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", plots = TRUE)

    # THEN it renders
    expectRenders(r$plots)
})

testthat::test_that("ttestOneS: draws the Q-Q plot", {
    # GIVEN seven scores
    # WHEN the Q-Q plot is requested
    r <- jmv::ttestOneS(sevenScores, vars = "score", qq = TRUE)

    # THEN it renders
    expectRenders(r$qq[[1]])
})
