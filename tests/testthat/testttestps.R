# Six pairs, used throughout this file:
#   pre:  5, 4.5, 5, 8.5, 5.5, 9   mean 6.25, sum of squares 19.375, variance 3.875
#   post: 4, 5,   3, 6,   2.5, 5   mean 4.25, sum of squares 8.875,  variance 1.775
#   differences pre - post: 1, -0.5, 2, 2.5, 3, 4
#     mean 2, sum of squares 12.5, variance 2.5
#     no zeros, and no two the same size
prePost <- data.frame(
    pre = c(5, 4.5, 5, 8.5, 5.5, 9),
    post = c(4, 5, 3, 6, 2.5, 5)
)
prePostPair <- list(list(i1 = "pre", i2 = "post"))

# Six pairs whose differences include a zero and ties, for the Wilcoxon
# signed-rank test:
#   differences pre - post: 0, 1, -1, 2, 2, 3
#   without the zero, ranks of the sizes 1, 1, 2, 2, 3: 1.5, 1.5, 3.5, 3.5, 5
#   positive ranks 1.5 + 3.5 + 3.5 + 5 = 13.5 of 1 + 2 + 3 + 4 + 5 = 15
withZero <- data.frame(
    pre = c(4, 5, 3, 6, 4, 7),
    post = c(4, 4, 4, 4, 2, 4)
)

# Statistics

testthat::test_that("ttestPS: Student's t, df and p", {
    # GIVEN six pairs
    # WHEN the paired t-test is run (the default)
    r <- jmv::ttestPS(prePost, pairs = prePostPair)

    # THEN t is the mean difference over its standard error
    #   se = sqrt(2.5 / 6) = 0.6454972
    #   t  = 2 / 0.6454972 = 3.098387
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[stud]"), 3.098387, tolerance = 1e-6)

    # AND df is n - 1 = 5
    testthat::expect_equal(cellValue(r$ttest, 1, "df[stud]"), 5)

    # AND p is two-sided
    #   Reference: 2 * pt(-3.098387, 5) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, 1, "p[stud]"), 0.02690233, tolerance = 1e-6)
})

testthat::test_that("ttestPS: Wilcoxon W and its exact p without zeros or ties", {
    # GIVEN six pairs whose differences have no zeros and no ties
    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is the sum of the ranks of the positive differences
    #   sizes 0.5, 1, 2, 2.5, 3, 4 rank 1 to 6; only 0.5 is negative
    #   W = 21 - 1 = 20
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[wilc]"), 20)

    # AND p is the exact two-sided p
    #   W is 20 or more, or 1 or less, in 4 of the 64 ways to give the
    #   ranks signs
    testthat::expect_equal(cellValue(r$ttest, 1, "p[wilc]"), 4 / 64)
})

testthat::test_that("ttestPS: Wilcoxon drops zero differences, with an exact p", {
    # GIVEN six pairs whose differences include a zero and ties
    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(withZero, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is the sum of the positive ranks, without the zero
    #   W = 13.5
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[wilc]"), 13.5)

    # AND p is exact, ties included: 6 of the 32 ways to give the five ranks
    # signs are at least as far from the mean of 7.5
    #   Reference: SPSS 31, exact two-sided .188
    testthat::expect_equal(cellValue(r$ttest, 1, "p[wilc]"), 6 / 32)
})

testthat::test_that("ttestPS: one-sided Wilcoxon p", {
    # GIVEN six pairs, where pre tends to be greater
    # WHEN the hypothesis is that pre is greater than post
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, hypothesis = "oneGreater")

    # THEN p is the exact one-sided p, half the two-sided one
    #   W is 20 or more in 2 of the 64 ways to give the ranks signs
    testthat::expect_equal(cellValue(r$ttest, 1, "p[wilc]"), 2 / 64)
})

testthat::test_that("ttestPS: Bayes factor and its error", {
    # GIVEN six pairs
    # WHEN the Bayes factor is requested, with the default prior width 0.707
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, bf = TRUE)

    # THEN BF10 and its error match BayesFactor
    #   Reference: ttestBF(x = c(5, 4.5, 5, 8.5, 5.5, 9), y = c(4, 5, 3, 6, 2.5, 5),
    #   paired = TRUE, rscale = 0.707) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[bf]"), 3.29338, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "err[bf]"), 7.797316e-07, tolerance = 1e-6)
})

testthat::test_that("ttestPS: Bayes factor with another prior width", {
    # GIVEN six pairs
    # WHEN the Bayes factor is requested with prior width 1
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, bf = TRUE, bfPrior = 1)

    # THEN BF10 and its error match BayesFactor
    #   Reference: ttestBF(x = c(5, 4.5, 5, 8.5, 5.5, 9), y = c(4, 5, 3, 6, 2.5, 5),
    #   paired = TRUE, rscale = 1) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[bf]"), 3.36143, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "err[bf]"), 8.10199e-08, tolerance = 1e-6)
})

testthat::test_that("ttestPS: one-sided Bayes factor", {
    # GIVEN six pairs
    # WHEN the hypothesis is that pre is greater than post
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, bf = TRUE, hypothesis = "oneGreater")

    # THEN BF10 is for a positive difference only
    #   Reference: ttestBF(x = c(5, 4.5, 5, 8.5, 5.5, 9), y = c(4, 5, 3, 6, 2.5, 5),
    #   paired = TRUE, rscale = 0.707, nullInterval = c(0, Inf)) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[bf]"), 6.431901, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "err[bf]"), 3.425194e-05, tolerance = 1e-6)
})

testthat::test_that("ttestPS: one-sided p when the first variable is expected to be greater", {
    # GIVEN six pairs, where pre tends to be greater
    # WHEN the hypothesis is that pre is greater than post
    r <- jmv::ttestPS(prePost, pairs = prePostPair, hypothesis = "oneGreater")

    # THEN p is the upper tail of t = 3.098387 on 5 df, half the two-sided p
    #   Reference: pt(3.098387, 5, lower.tail = FALSE) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, 1, "p[stud]"), 0.01345117, tolerance = 1e-6)
})

testthat::test_that("ttestPS: one-sided p when the first variable is expected to be smaller", {
    # GIVEN six pairs, where pre tends to be greater
    # WHEN the hypothesis is that pre is smaller than post
    r <- jmv::ttestPS(prePost, pairs = prePostPair, hypothesis = "twoGreater")

    # THEN p is the lower tail of t = 3.098387 on 5 df
    #   Reference: pt(3.098387, 5) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, 1, "p[stud]"), 0.9865488, tolerance = 1e-6)
})

testthat::test_that("ttestPS: mean difference and its standard error", {
    # GIVEN six pairs
    # WHEN the mean difference is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, meanDiff = TRUE)

    # THEN it is the mean of the differences, 2
    testthat::expect_equal(cellValue(r$ttest, 1, "md[stud]"), 2)

    # AND its standard error is sqrt(2.5 / 6) = 0.6454972
    testthat::expect_equal(cellValue(r$ttest, 1, "sed[stud]"), 0.6454972, tolerance = 1e-6)
})

testthat::test_that("ttestPS: confidence interval of the mean difference", {
    # GIVEN six pairs
    # WHEN the 95% confidence interval of the mean difference is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, meanDiff = TRUE, ci = TRUE)

    # THEN it is 2 +/- qt(0.975, 5) * 0.6454972
    #   Reference: t.test(c(5, 4.5, 5, 8.5, 5.5, 9), c(4, 5, 3, 6, 2.5, 5),
    #   paired = TRUE) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, 1, "cil[stud]"), 0.3406966, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciu[stud]"), 3.659303, tolerance = 1e-6)
})

testthat::test_that("ttestPS: confidence interval of the mean difference at another width", {
    # GIVEN six pairs
    # WHEN the 90% confidence interval of the mean difference is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, meanDiff = TRUE, ci = TRUE, ciWidth = 90)

    # THEN it is 2 +/- qt(0.95, 5) * 0.6454972
    #   Reference: t.test(c(5, 4.5, 5, 8.5, 5.5, 9), c(4, 5, 3, 6, 2.5, 5),
    #   paired = TRUE, conf.level = 0.9) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, 1, "cil[stud]"), 0.6992919, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciu[stud]"), 3.300708, tolerance = 1e-6)
})

testthat::test_that("ttestPS: Cohen's d and its confidence interval", {
    # GIVEN six pairs
    # WHEN Cohen's d and its 95% confidence interval are requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, effectSize = TRUE, ciES = TRUE)

    # THEN d is the mean difference over the SD of the differences
    #   d = 2 / sqrt(2.5) = 1.264911
    testthat::expect_equal(cellValue(r$ttest, 1, "es[stud]"), 1.264911, tolerance = 1e-6)

    # AND its confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST PAIRS=pre WITH post (PAIRED) /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.95) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, 1, "ciles[stud]"), 0.1307102, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciues[stud]"), 2.339507, tolerance = 1e-5)
})

testthat::test_that("ttestPS: Cohen's d confidence interval at another width", {
    # GIVEN six pairs
    # WHEN Cohen's d and its 90% confidence interval are requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, effectSize = TRUE, ciES = TRUE, ciWidthES = 90)

    # THEN the confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST PAIRS=pre WITH post (PAIRED) /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.90) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, 1, "ciles[stud]"), 0.2954652, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciues[stud]"), 2.149997, tolerance = 1e-5)
})

testthat::test_that("ttestPS: Hodges-Lehmann estimate and its confidence interval", {
    # GIVEN six pairs
    # WHEN the Wilcoxon test is run with the estimate and its CI
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN the estimate is the median of the 21 Walsh averages of the
    # differences
    testthat::expect_equal(cellValue(r$ttest, 1, "md[wilc]"), 2, tolerance = 1e-6)

    # AND its interval runs from the smallest to the largest Walsh average, as
    # P(W <= 0) = 1/64 is the last tail below .025
    testthat::expect_equal(cellValue(r$ttest, 1, "cil[wilc]"), -0.5, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciu[wilc]"), 4, tolerance = 1e-6)
})

testthat::test_that("ttestPS: Hodges-Lehmann estimate keeps the zero differences", {
    # GIVEN six pairs whose differences include a zero and ties
    # WHEN the Wilcoxon test is run with the estimate and its CI
    r <- jmv::ttestPS(withZero, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN the estimate is the median of the Walsh averages of all six
    # differences, the zero included (SPSS 31; 1.5 without the zero)
    testthat::expect_equal(cellValue(r$ttest, 1, "md[wilc]"), 1)

    # AND its interval runs from the smallest to the largest Walsh average
    #   (SPSS's -0.5 to 2.5 covers only 93.75%)
    testthat::expect_equal(cellValue(r$ttest, 1, "cil[wilc]"), -1)
    testthat::expect_equal(cellValue(r$ttest, 1, "ciu[wilc]"), 3)
})

testthat::test_that("ttestPS: the Hodges-Lehmann estimate has no standard error", {
    # GIVEN six pairs
    # WHEN the Wilcoxon test is run with the estimate
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, meanDiff = TRUE)

    # THEN the estimate is shown
    testthat::expect_equal(cellValue(r$ttest, 1, "md[wilc]"), 2, tolerance = 1e-6)

    # BUT not the paired t-test's standard error, which belongs to the mean
    # difference (as for the Mann-Whitney U in ttestIS)
    testthat::expect_equal(cellValue(r$ttest, 1, "sed[wilc]"), "")
})

testthat::test_that("ttestPS: rank-biserial correlation", {
    # GIVEN six pairs, where pre tends to be greater
    # WHEN the rank-biserial correlation is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, effectSize = TRUE)

    # THEN it is the share of the rank sum that is positive minus the share
    # that is negative, so it has the sign of the mean difference
    #   r = (20 - 1) / 21 = 0.9047619
    testthat::expect_equal(cellValue(r$ttest, 1, "es[wilc]"), 0.9047619, tolerance = 1e-6)
})

testthat::test_that("ttestPS: rank-biserial correlation leaves out zero differences", {
    # GIVEN six pairs whose differences include a zero
    # WHEN the rank-biserial correlation is requested
    r <- jmv::ttestPS(withZero, pairs = prePostPair, students = FALSE, wilcoxon = TRUE, effectSize = TRUE)

    # THEN the rank sum is that of the five non-zero differences
    #   r = (13.5 - 1.5) / 15 = 0.8
    testthat::expect_equal(cellValue(r$ttest, 1, "es[wilc]"), 0.8, tolerance = 1e-6)
})

testthat::test_that("ttestPS: descriptives of each variable", {
    # GIVEN six pairs
    # WHEN the descriptives are requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, desc = TRUE)

    # THEN each variable's N, mean and median are shown
    testthat::expect_equal(cellValue(r$desc, "pre1", "num"), 6)
    testthat::expect_equal(cellValue(r$desc, "pre1", "m"), 6.25)
    testthat::expect_equal(cellValue(r$desc, "pre1", "med"), 5.25)
    testthat::expect_equal(cellValue(r$desc, "post1", "num"), 6)
    testthat::expect_equal(cellValue(r$desc, "post1", "m"), 4.25)
    testthat::expect_equal(cellValue(r$desc, "post1", "med"), 4.5)

    # AND the SD is the root of the variance, and the SE is SD / sqrt(6)
    #   pre:  sqrt(3.875) = 1.968502, 1.968502 / sqrt(6) = 0.8036376
    #   post: sqrt(1.775) = 1.332291, 1.332291 / sqrt(6) = 0.5439056
    testthat::expect_equal(cellValue(r$desc, "pre1", "sd"), 1.968502, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "pre1", "se"), 0.8036376, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "post1", "sd"), 1.332291, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "post1", "se"), 0.5439056, tolerance = 1e-6)
})

testthat::test_that("ttestPS: Shapiro-Wilk test of the differences", {
    # GIVEN six pairs
    # WHEN the normality test is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, norm = TRUE)

    # THEN it tests the differences pre - post
    #   Reference: shapiro.test(c(1, -0.5, 2, 2.5, 3, 4)) in R 4.6.0
    testthat::expect_equal(cellValue(r$norm, 1, "w"), 0.9793963, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$norm, 1, "p"), 0.9485176, tolerance = 1e-6)
})

# Output shape

testthat::test_that("ttestPS: one row per pair, in the order given", {
    # GIVEN three variables
    data <- data.frame(prePost, later = c(3, 4, 2, 5, 2, 4))

    # WHEN two pairs are tested, post with later first
    r <- jmv::ttestPS(data, pairs = list(list(i1 = "post", i2 = "later"), list(i1 = "pre", i2 = "post")))

    # THEN the table has a row for each, in that order
    testthat::expect_equal(r$ttest$asDF[["var1[stud]"]], c("post", "pre"))
    testthat::expect_equal(r$ttest$asDF[["var2[stud]"]], c("later", "post"))
})

# Data handling

testthat::test_that("ttestPS: missing values are excluded per pair by default", {
    # GIVEN a second pair, where later is missing in the last row
    data <- data.frame(prePost, later = c(3, 4, 2, 5, 2, NA))

    # WHEN both pairs are tested
    r <- jmv::ttestPS(data, pairs = list(list(i1 = "pre", i2 = "post"), list(i1 = "pre", i2 = "later")))

    # THEN pre and post still use all six pairs: df = 6 - 1
    testthat::expect_equal(cellValue(r$ttest, 1, "df[stud]"), 5)
})

testthat::test_that("ttestPS: listwise exclusion drops rows missing in any pair", {
    # GIVEN a second pair, where later is missing in the last row
    data <- data.frame(prePost, later = c(3, 4, 2, 5, 2, NA))

    # WHEN both pairs are tested with listwise exclusion
    r <- jmv::ttestPS(data, pairs = list(list(i1 = "pre", i2 = "post"), list(i1 = "pre", i2 = "later")), miss = "listwise")

    # THEN pre and post lose that row too: df = 5 - 1 = 4
    testthat::expect_equal(cellValue(r$ttest, 1, "df[stud]"), 4)

    # AND t uses the differences 1, -0.5, 2, 2.5, 3 (mean 1.6, variance 1.925)
    #   t = 1.6 / sqrt(1.925 / 5) = 2.578633
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[stud]"), 2.578633, tolerance = 1e-6)
})

testthat::test_that("ttestPS: the order of the pair sets the sign of the difference", {
    # GIVEN six pairs
    # WHEN post is given first
    r <- jmv::ttestPS(prePost, pairs = list(list(i1 = "post", i2 = "pre")), meanDiff = TRUE)

    # THEN the difference is post - pre = -2, and t is negative
    testthat::expect_equal(cellValue(r$ttest, 1, "md[stud]"), -2)
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[stud]"), -3.098387, tolerance = 1e-6)
})

testthat::test_that("ttestPS: variable names with spaces", {
    # GIVEN six pairs, in variables with spaces in their names
    data <- data.frame(`my pre` = prePost$pre, `my post` = prePost$post, check.names = FALSE)

    # WHEN the paired t-test is run
    r <- jmv::ttestPS(data, pairs = list(list(i1 = "my pre", i2 = "my post")))

    # THEN the result is the same as with plain names
    testthat::expect_equal(cellValue(r$ttest, 1, "stat[stud]"), 3.098387, tolerance = 1e-6)
})

# Rejections and notices

testthat::test_that("ttestPS: Wilcoxon footnote says the p-value is exact", {
    # GIVEN six pairs
    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(prePost, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN p has a footnote saying it's exact
    cell <- r$ttest$getCell(rowNo = 1, "p[wilc]")
    testthat::expect_equal(unlist(cell$footnotes), "Exact p-value")
})

testthat::test_that("ttestPS: Wilcoxon footnote counts the zero differences", {
    # GIVEN six pairs whose differences include one zero
    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(withZero, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W has a footnote saying one pair was tied
    cell <- r$ttest$getCell(rowNo = 1, "stat[wilc]")
    testthat::expect_equal(unlist(cell$footnotes), "1 pair(s) of values were tied")
})

testthat::test_that("ttestPS: footnote with fewer than two pairs", {
    # GIVEN one pair
    data <- data.frame(pre = 5, post = 4)

    # WHEN the paired t-test is run
    r <- jmv::ttestPS(data, pairs = prePostPair)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both variables do not contain enough observations")
})

testthat::test_that("ttestPS: footnote for infinite values", {
    # GIVEN a pair with an infinite value
    data <- data.frame(pre = c(5, 4.5, Inf, 8.5, 5.5, 9), post = prePost$post)

    # WHEN the paired t-test is run
    r <- jmv::ttestPS(data, pairs = prePostPair)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both variables contain infinite values")
})

testthat::test_that("ttestPS: Wilcoxon footnote for infinite values", {
    # GIVEN a pair with an infinite value
    data <- data.frame(pre = c(5, 4.5, Inf, 8.5, 5.5, 9), post = prePost$post)

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(data, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both variables contain infinite values")
})

testthat::test_that("ttestPS: footnote when every difference is zero", {
    # GIVEN two identical variables
    data <- data.frame(pre = prePost$pre, post = prePost$pre)

    # WHEN the paired t-test is run
    r <- jmv::ttestPS(data, pairs = prePostPair)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestPS: Wilcoxon footnote when every difference is zero", {
    # GIVEN two identical variables
    data <- data.frame(pre = prePost$pre, post = prePost$pre)

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(data, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestPS: Wilcoxon footnote when the only pair is tied", {
    # GIVEN a single pair with the same value twice
    data <- data.frame(pre = 5, post = 5)

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(data, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote, rather than a p from no information
    cell <- r$ttest$getCell(rowNo = 1, "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestPS: Bayes factor footnote when every difference is zero", {
    # GIVEN two identical variables
    data <- data.frame(pre = prePost$pre, post = prePost$pre)

    # WHEN the Bayes factor is requested
    r <- jmv::ttestPS(data, pairs = prePostPair, students = FALSE, bf = TRUE)

    # THEN BF10 is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[bf]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestPS: footnote when every difference is the same", {
    # GIVEN post is always pre - 1
    data <- data.frame(pre = prePost$pre, post = prePost$pre - 1)

    # WHEN the paired t-test is run
    r <- jmv::ttestPS(data, pairs = prePostPair)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestPS: Wilcoxon footnote when a variable has no observations", {
    # GIVEN a variable whose values are all missing
    data <- data.frame(pre = c(NA, NA, NA), post = c(1, 2, 3))

    # WHEN the Wilcoxon signed-rank test is run
    r <- jmv::ttestPS(data, pairs = prePostPair, students = FALSE, wilcoxon = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$ttest$getCell(rowNo = 1, "stat[wilc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both variables contain no observations")
})

testthat::test_that("ttestPS: Shapiro-Wilk footnote with fewer than three pairs", {
    # GIVEN two pairs
    data <- data.frame(pre = c(5, 4.5), post = c(4, 5))

    # WHEN the normality test is requested
    r <- jmv::ttestPS(data, pairs = prePostPair, norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$norm$getCell(rowNo = 1, "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too few observations (N < 3) to compute statistic")
})

testthat::test_that("ttestPS: Shapiro-Wilk footnote with more than 5000 pairs", {
    # GIVEN 5001 pairs, more than shapiro.test() accepts
    data <- data.frame(pre = as.numeric(1:5001), post = as.numeric(5001:1))

    # WHEN the normality test is requested
    r <- jmv::ttestPS(data, pairs = prePostPair, norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$norm$getCell(rowNo = 1, "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too many observations (N > 5000) to compute statistic")
})

# Plots

testthat::test_that("ttestPS: draws the descriptives plot", {
    # GIVEN six pairs
    # WHEN the descriptives plot is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, plots = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]]$desc)
})

testthat::test_that("ttestPS: draws the Q-Q plot", {
    # GIVEN six pairs
    # WHEN the Q-Q plot is requested
    r <- jmv::ttestPS(prePost, pairs = prePostPair, qq = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]]$qq)
})
