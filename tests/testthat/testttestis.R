# Two groups of unequal size, used throughout this file:
#   a: 2.5, 3, 4.5, 6         n 4, mean 4, sum of squares 7.5,  variance 2.5
#   b: 1, 1.5, 2, 3, 4.5, 6   n 6, mean 3, sum of squares 18.5, variance 3.7
#   difference in means 4 - 3 = 1
#   pooled variance (7.5 + 18.5) / 8 = 3.25
twoGroups <- data.frame(
    score = c(2.5, 3, 4.5, 6, 1, 1.5, 2, 3, 4.5, 6),
    group = factor(c(rep("a", 4), rep("b", 6)))
)

# Two groups without ties, for the Mann-Whitney U test:
#   a: 4, 6.5, 9, 10
#   b: 1.5, 2, 3, 5, 7
#   pairs where a is greater: 3 + 4 + 5 + 5 = 17 of 4 * 5 = 20
noTies <- data.frame(
    score = c(4, 6.5, 9, 10, 1.5, 2, 3, 5, 7),
    group = factor(c(rep("a", 4), rep("b", 5)))
)

# Statistics

testthat::test_that("ttestIS: Student's t, df and p", {
    # GIVEN two groups of four and six
    # WHEN Student's t-test is run (the default)
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group")

    # THEN t is the difference in means over its pooled standard error
    #   se = sqrt(3.25 * (1/4 + 1/6)) = 1.163687
    #   t  = 1 / 1.163687 = 0.8593378
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), 0.8593378, tolerance = 1e-6)

    # AND df is n1 + n2 - 2 = 8
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 8)

    # AND p is two-sided
    #   Reference: 2 * pt(-0.8593378, 8) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.4151604, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Welch's t, df and p", {
    # GIVEN two groups of four and six
    # WHEN Welch's t-test is run
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, welchs = TRUE)

    # THEN t is the difference in means over the unpooled standard error
    #   se = sqrt(2.5 / 4 + 3.7 / 6) = 1.114301
    #   t  = 1 / 1.114301 = 0.8974236
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[welc]"), 0.8974236, tolerance = 1e-6)

    # AND df follows Welch-Satterthwaite
    #   df = (2.5/4 + 3.7/6)^2 / ((2.5/4)^2 / 3 + (3.7/6)^2 / 5) = 7.474581
    testthat::expect_equal(cellValue(r$ttest, "score", "df[welc]"), 7.474581, tolerance = 1e-6)

    # AND p is two-sided
    #   Reference: 2 * pt(-0.8974236, 7.474581) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[welc]"), 0.3974766, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Mann-Whitney U and its exact p without ties", {
    # GIVEN two groups of four and five, without ties
    # WHEN the Mann-Whitney U test is run
    r <- jmv::ttestIS(noTies, vars = "score", group = "group", students = FALSE, mann = TRUE)

    # THEN U is the smaller of the two Us
    #   U for a = 17, U for b = 20 - 17 = 3
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[mann]"), 3)

    # AND p is the exact two-sided p
    #   U is 3 or less in 7 of the 126 ways to choose the 4 of a, so
    #   p = 2 * 7 / 126
    testthat::expect_equal(cellValue(r$ttest, "score", "p[mann]"), 14 / 126)
})

testthat::test_that("ttestIS: exact Mann-Whitney p with ties", {
    # GIVEN two groups of four and six, with three values in both
    # WHEN the Mann-Whitney U test is run
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, mann = TRUE)

    # THEN U is the smaller of the two Us, counting each tie as half
    #   U for a = 3 + 3.5 + 4.5 + 5.5 = 16.5, U for b = 24 - 16.5 = 7.5
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[mann]"), 7.5)

    # AND p is exact, ties included: the share of the 210 ways to choose the
    # 4 of a whose rank sum is at least as far from its mean as the observed
    # one
    #   Reference: SPSS 31, exact two-sided .371 (78 of 210)
    testthat::expect_equal(cellValue(r$ttest, "score", "p[mann]"), 78 / 210)
})

testthat::test_that("ttestIS: one-sided Mann-Whitney p", {
    # GIVEN two groups without ties, where a tends to be greater
    # WHEN the hypothesis is that a is greater than b
    r <- jmv::ttestIS(noTies, vars = "score", group = "group", students = FALSE, mann = TRUE, hypothesis = "oneGreater")

    # THEN p is the exact one-sided p, half the two-sided one
    #   U for a is 17 or more in 7 of the 126 ways to choose the 4 of a
    testthat::expect_equal(cellValue(r$ttest, "score", "p[mann]"), 7 / 126)
})

testthat::test_that("ttestIS: Bayes factor and its error", {
    # GIVEN two groups of four and six
    # WHEN the Bayes factor is requested, with the default prior width 0.707
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, bf = TRUE)

    # THEN BF10 and its error match BayesFactor
    #   Reference: ttestBF(x = c(2.5, 3, 4.5, 6), y = c(1, 1.5, 2, 3, 4.5, 6),
    #   rscale = 0.707) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 0.6215783, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 1.226967e-05, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Bayes factor with another prior width", {
    # GIVEN two groups of four and six
    # WHEN the Bayes factor is requested with prior width 1
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, bf = TRUE, bfPrior = 1)

    # THEN BF10 and its error match BayesFactor
    #   Reference: ttestBF(x = c(2.5, 3, 4.5, 6), y = c(1, 1.5, 2, 3, 4.5, 6),
    #   rscale = 1) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 0.5254479, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 2.976838e-05, tolerance = 1e-6)
})

testthat::test_that("ttestIS: one-sided Bayes factor", {
    # GIVEN two groups of four and six
    # WHEN the hypothesis is that a is greater than b
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, bf = TRUE, hypothesis = "oneGreater")

    # THEN BF10 is for a positive effect only
    #   Reference: ttestBF(x = c(2.5, 3, 4.5, 6), y = c(1, 1.5, 2, 3, 4.5, 6),
    #   rscale = 0.707, nullInterval = c(0, Inf)) in BayesFactor 0.9.12.4.8
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[bf]"), 0.9151525, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "err[bf]"), 0.0001920043, tolerance = 1e-6)
})

testthat::test_that("ttestIS: one-sided p when group 1 is expected to be greater", {
    # GIVEN two groups of four and six, where a is greater
    # WHEN the hypothesis is that a is greater than b
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", hypothesis = "oneGreater")

    # THEN p is the upper tail of t = 0.8593378 on 8 df, half the two-sided p
    #   Reference: pt(0.8593378, 8, lower.tail = FALSE) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.2075802, tolerance = 1e-6)
})

testthat::test_that("ttestIS: one-sided p when group 1 is expected to be smaller", {
    # GIVEN two groups of four and six, where a is greater
    # WHEN the hypothesis is that a is smaller than b
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", hypothesis = "twoGreater")

    # THEN p is the lower tail of t = 0.8593378 on 8 df
    #   Reference: pt(0.8593378, 8) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "p[stud]"), 0.7924198, tolerance = 1e-6)
})

testthat::test_that("ttestIS: mean difference and its standard error", {
    # GIVEN two groups of four and six
    # WHEN the mean difference is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", meanDiff = TRUE)

    # THEN it is mean a - mean b = 4 - 3 = 1
    testthat::expect_equal(cellValue(r$ttest, "score", "md[stud]"), 1)

    # AND its standard error is sqrt(3.25 * (1/4 + 1/6)) = 1.163687
    testthat::expect_equal(cellValue(r$ttest, "score", "sed[stud]"), 1.163687, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Welch's standard error of the mean difference", {
    # GIVEN two groups of four and six
    # WHEN the mean difference is requested for Welch's t-test
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, welchs = TRUE, meanDiff = TRUE)

    # THEN its standard error is unpooled: sqrt(2.5 / 4 + 3.7 / 6) = 1.114301
    testthat::expect_equal(cellValue(r$ttest, "score", "sed[welc]"), 1.114301, tolerance = 1e-6)
})

testthat::test_that("ttestIS: confidence interval of the mean difference", {
    # GIVEN two groups of four and six
    # WHEN the 95% confidence interval of the mean difference is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", meanDiff = TRUE, ci = TRUE)

    # THEN it is 1 +/- qt(0.975, 8) * 1.163687
    #   Reference: t.test(c(2.5, 3, 4.5, 6), c(1, 1.5, 2, 3, 4.5, 6),
    #   var.equal = TRUE) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[stud]"), -1.683466, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[stud]"), 3.683466, tolerance = 1e-6)
})

testthat::test_that("ttestIS: confidence interval of the mean difference at another width", {
    # GIVEN two groups of four and six
    # WHEN the 90% confidence interval of the mean difference is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", meanDiff = TRUE, ci = TRUE, ciWidth = 90)

    # THEN it is 1 +/- qt(0.95, 8) * 1.163687
    #   Reference: t.test(c(2.5, 3, 4.5, 6), c(1, 1.5, 2, 3, 4.5, 6),
    #   var.equal = TRUE, conf.level = 0.9) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[stud]"), -1.163931, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[stud]"), 3.163931, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Welch's confidence interval of the mean difference", {
    # GIVEN two groups of four and six
    # WHEN the confidence interval is requested for Welch's t-test
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, welchs = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN it is 1 +/- qt(0.975, 7.474581) * 1.114301
    #   Reference: t.test(c(2.5, 3, 4.5, 6), c(1, 1.5, 2, 3, 4.5, 6)) in R 4.6.0
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[welc]"), -1.601365, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[welc]"), 3.601365, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Cohen's d and its confidence interval", {
    # GIVEN two groups of four and six
    # WHEN Cohen's d and its 95% confidence interval are requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", effectSize = TRUE, ciES = TRUE)

    # THEN d is the difference in means over the pooled standard deviation
    #   d = 1 / sqrt(3.25) = 0.5547002
    testthat::expect_equal(cellValue(r$ttest, "score", "es[stud]"), 0.5547002, tolerance = 1e-6)

    # AND its confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST GROUPS=group('a' 'b') /VARIABLES=score /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.95) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, "score", "ciles[stud]"), -0.7546553, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciues[stud]"), 1.831496, tolerance = 1e-5)
})

testthat::test_that("ttestIS: Cohen's d confidence interval at another width", {
    # GIVEN two groups of four and six
    # WHEN Cohen's d and its 90% confidence interval are requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", effectSize = TRUE, ciES = TRUE, ciWidthES = 90)

    # THEN the confidence interval matches SPSS (to 1e-5: SPSS finds the
    # limits to about 1e-7)
    #   Reference: T-TEST GROUPS=group('a' 'b') /VARIABLES=score /ES DISPLAY(TRUE)
    #   STANDARDIZER(SD) /CRITERIA=CI(.90) in SPSS 31
    testthat::expect_equal(cellValue(r$ttest, "score", "ciles[stud]"), -0.5470591, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciues[stud]"), 1.623306, tolerance = 1e-5)
})

testthat::test_that("ttestIS: Welch's Cohen's d uses the average of the two variances", {
    # GIVEN two groups of four and six
    # WHEN Cohen's d is requested for Welch's t-test
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, welchs = TRUE, effectSize = TRUE)

    # THEN d divides by the root of the average variance, not the pooled one
    #   d = 1 / sqrt((2.5 + 3.7) / 2) = 0.5679618
    testthat::expect_equal(cellValue(r$ttest, "score", "es[welc]"), 0.5679618, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Hodges-Lehmann median difference and its confidence interval", {
    # GIVEN two groups of four and six
    # WHEN the Mann-Whitney U test is run with the median difference and its CI
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", students = FALSE, mann = TRUE, meanDiff = TRUE, ci = TRUE)

    # THEN the difference is the median of the 24 differences a - b
    #   Reference: SPSS 31
    testthat::expect_equal(cellValue(r$ttest, "score", "md[mann]"), 1.25, tolerance = 1e-6)

    # AND its interval runs from the 3rd to the 22nd ordered difference, as
    # SPSS's does
    testthat::expect_equal(cellValue(r$ttest, "score", "cil[mann]"), -2, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$ttest, "score", "ciu[mann]"), 4, tolerance = 1e-6)
})

testthat::test_that("ttestIS: rank-biserial correlation", {
    # GIVEN two groups without ties, where a tends to be greater
    # WHEN the rank-biserial correlation is requested
    r <- jmv::ttestIS(noTies, vars = "score", group = "group", students = FALSE, mann = TRUE, effectSize = TRUE)

    # THEN it is the proportion of pairs where a is greater minus the
    # proportion where b is greater, so it has the sign of Cohen's d (as
    # JASP and Pingouin; Kerby, 2014)
    #   r = (17 - 3) / 20 = 0.7
    testthat::expect_equal(cellValue(r$ttest, "score", "es[mann]"), 0.7)
})

testthat::test_that("ttestIS: group descriptives", {
    # GIVEN two groups of four and six
    # WHEN the descriptives are requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", desc = TRUE)

    # THEN each group's N, mean and median are shown
    testthat::expect_equal(cellValue(r$desc, "score", "group[1]"), "a")
    testthat::expect_equal(cellValue(r$desc, "score", "num[1]"), 4)
    testthat::expect_equal(cellValue(r$desc, "score", "mean[1]"), 4)
    testthat::expect_equal(cellValue(r$desc, "score", "med[1]"), 3.75)
    testthat::expect_equal(cellValue(r$desc, "score", "group[2]"), "b")
    testthat::expect_equal(cellValue(r$desc, "score", "num[2]"), 6)
    testthat::expect_equal(cellValue(r$desc, "score", "mean[2]"), 3)
    testthat::expect_equal(cellValue(r$desc, "score", "med[2]"), 2.5)

    # AND the SD is the root of the variance, and the SE is SD / sqrt(n)
    #   a: sqrt(2.5) = 1.581139, 1.581139 / sqrt(4) = 0.7905694
    #   b: sqrt(3.7) = 1.923538, 1.923538 / sqrt(6) = 0.7852813
    testthat::expect_equal(cellValue(r$desc, "score", "sd[1]"), 1.581139, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "score", "se[1]"), 0.7905694, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "score", "sd[2]"), 1.923538, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$desc, "score", "se[2]"), 0.7852813, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Levene's test", {
    # GIVEN two groups of four and six
    # WHEN Levene's test is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", eqv = TRUE)

    # THEN F is the ANOVA F of the absolute deviations from each group's mean
    #   a: 1.5, 1, 0.5, 2 (mean 1.25); b: 2, 1.5, 1, 0, 1.5, 3 (mean 1.5)
    #   overall mean 14 / 10 = 1.4
    #   between SS = 4 * 0.15^2 + 6 * 0.1^2 = 0.15 on 1 df
    #   within SS = 1.25 + 5 = 6.25 on 8 df
    #   F = 0.15 / (6.25 / 8) = 0.192
    testthat::expect_equal(cellValue(r$assum$eqv, "score", "f"), 0.192, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assum$eqv, "score", "df"), 1)
    testthat::expect_equal(cellValue(r$assum$eqv, "score", "df2"), 8)

    # AND p is the upper tail of F on 1 and 8 df
    #   Reference: pf(0.192, 1, 8, lower.tail = FALSE) in R 4.6.0
    testthat::expect_equal(cellValue(r$assum$eqv, "score", "p"), 0.6728481, tolerance = 1e-6)
})

testthat::test_that("ttestIS: Shapiro-Wilk test of the residuals", {
    # GIVEN two groups of four and six
    # WHEN the normality test is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", norm = TRUE)

    # THEN it tests the residuals from each group's mean
    #   a: -1.5, -1, 0.5, 2; b: -2, -1.5, -1, 0, 1.5, 3
    #   Reference: shapiro.test(c(-1.5, -1, 0.5, 2, -2, -1.5, -1, 0, 1.5, 3))
    #   in R 4.6.0
    testthat::expect_equal(cellValue(r$assum$norm, "score", "w"), 0.9186772, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assum$norm, "score", "p"), 0.3460543, tolerance = 1e-6)
})

# Output shape

testthat::test_that("ttestIS: one row per dependent variable, in the order given", {
    # GIVEN two dependent variables
    data <- data.frame(twoGroups, other = c(6, 4.5, 3, 2.5, 6, 4.5, 3, 2, 1.5, 1))

    # WHEN both are tested, other first
    r <- jmv::ttestIS(data, vars = c("other", "score"), group = "group")

    # THEN the table has a row for each, in that order
    testthat::expect_equal(r$ttest$asDF[["var[stud]"]], c("other", "score"))
})

testthat::test_that("ttestIS: an empty row until a grouping variable is chosen", {
    # GIVEN a dependent variable
    data <- data.frame(score = twoGroups$score)

    # WHEN the t-test is run without a grouping variable
    r <- jmv::ttestIS(data, vars = "score", group = NULL)

    # THEN the row is there, without a value
    testthat::expect_null(cellValue(r$ttest, "score", "stat[stud]"))
})

testthat::test_that("ttestIS: the hypothesis note names the groups in level order", {
    # GIVEN two groups, a and b
    # WHEN the hypothesis is that group 1 is greater
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", hypothesis = "oneGreater")

    # THEN the note says a > b
    testthat::expect_equal(r$ttest$notes$hyp$note, "Hₐ μ <sub>a</sub> > μ <sub>b</sub>")
})

testthat::test_that("ttestIS: syntax lists the dependent variables only in the formula", {
    # GIVEN two dependent variables and a grouping variable
    data <- data.frame(twoGroups, other = c(6, 4.5, 3, 2.5, 6, 4.5, 3, 2, 1.5, 1))
    # (the analysis object, as jamovi creates it: the R function doesn't
    # return it, and only it gives the syntax)
    options <- jmv:::ttestISOptions$new(vars = c("score", "other"), group = "group")
    analysis <- jmv:::ttestISClass$new(options = options, data = data)

    # WHEN generating the R syntax
    syntax <- analysis$asSource()

    # THEN the variables appear in the formula
    testthat::expect_match(syntax, "formula = score + other ~ group", fixed = TRUE)

    # BUT not again as vars
    testthat::expect_false(grepl("vars = ", syntax, fixed = TRUE))
})

# Data handling

testthat::test_that("ttestIS: missing values are excluded per dependent variable by default", {
    # GIVEN two dependent variables, where other is missing for b's 6
    data <- data.frame(twoGroups, other = c(6, 4.5, 3, 2.5, 6, 4.5, 3, 2, 1.5, NA))

    # WHEN both are tested
    r <- jmv::ttestIS(data, vars = c("score", "other"), group = "group")

    # THEN score still uses all 10 rows: df = 10 - 2
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 8)
})

testthat::test_that("ttestIS: listwise exclusion drops rows missing in any dependent variable", {
    # GIVEN two dependent variables, where other is missing for b's 6
    data <- data.frame(twoGroups, other = c(6, 4.5, 3, 2.5, 6, 4.5, 3, 2, 1.5, NA))

    # WHEN both are tested with listwise exclusion
    r <- jmv::ttestIS(data, vars = c("score", "other"), group = "group", miss = "listwise")

    # THEN score loses that row too: df = 9 - 2 = 7
    testthat::expect_equal(cellValue(r$ttest, "score", "df[stud]"), 7)

    # AND t uses b = 1, 1.5, 2, 3, 4.5 (mean 2.4, sum of squares 7.7)
    #   pooled variance (7.5 + 7.7) / 7 = 15.2 / 7
    #   t = (4 - 2.4) / sqrt(15.2 / 7 * (1/4 + 1/5)) = 1.618605
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), 1.618605, tolerance = 1e-6)
})

testthat::test_that("ttestIS: the order of the group's levels sets the sign of the difference", {
    # GIVEN two groups of four and six, with b as the first level
    data <- twoGroups
    data$group <- factor(data$group, levels = c("b", "a"))

    # WHEN the t-test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group", meanDiff = TRUE)

    # THEN the difference is b - a = 3 - 4 = -1, and t is negative
    testthat::expect_equal(cellValue(r$ttest, "score", "md[stud]"), -1)
    testthat::expect_equal(cellValue(r$ttest, "score", "stat[stud]"), -0.8593378, tolerance = 1e-6)
})

testthat::test_that("ttestIS: variable names with spaces", {
    # GIVEN two groups of four and six, in variables with spaces in their names
    data <- data.frame(
        `my score` = twoGroups$score,
        `my group` = twoGroups$group,
        check.names = FALSE
    )

    # WHEN the t-test is run
    r <- jmv::ttestIS(data, vars = "my score", group = "my group")

    # THEN the result is the same as with plain names
    testthat::expect_equal(cellValue(r$ttest, "my score", "stat[stud]"), 0.8593378, tolerance = 1e-6)
})

# Rejections and notices

testthat::test_that("ttestIS: rejects a grouping variable with more than two levels", {
    # GIVEN a grouping variable with three levels
    data <- data.frame(score = c(1, 7, 4), group = factor(c("a", "b", "c")))

    # WHEN the t-test is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ttestIS(data, vars = "score", group = "group"),
        "Grouping variable 'group' must have exactly 2 levels",
        fixed = TRUE
    )
})

testthat::test_that("ttestIS: rejects data with no complete rows under listwise exclusion", {
    # GIVEN two dependent variables that are never both present
    data <- data.frame(
        score = c(1, NA, 3, NA),
        other = c(NA, 2, NA, 4),
        group = factor(c("a", "a", "b", "b"))
    )

    # WHEN both are tested with listwise exclusion
    # THEN it is rejected
    testthat::expect_error(
        jmv::ttestIS(data, vars = c("score", "other"), group = "group", miss = "listwise"),
        "Grouping variable 'group' has fewer than 2 levels after missing values are excluded",
        fixed = TRUE
    )
})

testthat::test_that("ttestIS: footnote when a group has no observations", {
    # GIVEN a group whose values are all missing
    data <- data.frame(score = c(1, 2, 3, NA, NA), group = factor(c("a", "a", "a", "b", "b")))

    # WHEN the t-test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group")

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both groups do not contain enough observations")
})

testthat::test_that("ttestIS: Welch's footnote when a group has no observations", {
    # GIVEN a group whose values are all missing
    data <- data.frame(score = c(1, 2, 3, NA, NA), group = factor(c("a", "a", "a", "b", "b")))

    # WHEN Welch's t-test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group", students = FALSE, welchs = TRUE)

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[welc]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both groups do not contain enough observations")
})

testthat::test_that("ttestIS: Mann-Whitney footnote says the p-value is exact", {
    # GIVEN two groups of four and five
    # WHEN the Mann-Whitney U test is run
    r <- jmv::ttestIS(noTies, vars = "score", group = "group", students = FALSE, mann = TRUE)

    # THEN p has a footnote saying it's exact
    cell <- r$ttest$getCell(rowKey = "score", "p[mann]")
    testthat::expect_equal(unlist(cell$footnotes), "Exact p-value")
})

testthat::test_that("ttestIS: Mann-Whitney footnote names the normal approximation from 50 cases a group", {
    # GIVEN two groups of 60
    data <- data.frame(
        score = c((0:59 * 7) %% 11, (0:59 * 5) %% 9),
        group = factor(rep(c("a", "b"), each = 60))
    )

    # WHEN the Mann-Whitney U test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group", students = FALSE, mann = TRUE)

    # THEN p has a footnote naming the normal approximation
    cell <- r$ttest$getCell(rowKey = "score", "p[mann]")
    testthat::expect_equal(unlist(cell$footnotes), "p-value from the normal approximation, corrected for ties and continuity")
})

testthat::test_that("ttestIS: Mann-Whitney footnote when a group has no observations", {
    # GIVEN a group whose values are all missing
    data <- data.frame(score = c(1, 2, 3, NA, NA), group = factor(c("a", "a", "a", "b", "b")))

    # WHEN the Mann-Whitney U test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group", students = FALSE, mann = TRUE)

    # THEN U is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[mann]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "One or both groups do not contain enough observations")
})

testthat::test_that("ttestIS: footnote for infinite values", {
    # GIVEN a dependent variable with an infinite value
    data <- data.frame(score = c(2.5, 3, 4.5, Inf, 1, 1.5, 2, 3, 4.5, 6), group = twoGroups$group)

    # WHEN the t-test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group")

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Variable contains infinite values")
})

testthat::test_that("ttestIS: footnote when all observations are tied", {
    # GIVEN a dependent variable with the same value in every row
    data <- data.frame(score = rep(3, 10), group = twoGroups$group)

    # WHEN the t-test is run
    r <- jmv::ttestIS(data, vars = "score", group = "group")

    # THEN t is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[stud]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestIS: Bayes factor footnote when all observations are tied", {
    # GIVEN a dependent variable with the same value in every row
    data <- data.frame(score = rep(3, 10), group = twoGroups$group)

    # WHEN the Bayes factor is requested
    r <- suppressWarnings(jmv::ttestIS(data, vars = "score", group = "group", students = FALSE, bf = TRUE))

    # THEN BF10 is NaN, with a footnote
    cell <- r$ttest$getCell(rowKey = "score", "stat[bf]")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "All observations are tied")
})

testthat::test_that("ttestIS: Levene's footnote when a group has no variance", {
    # GIVEN groups that are each constant
    data <- data.frame(score = c(rep(3, 4), rep(5, 6)), group = twoGroups$group)

    # WHEN Levene's test is requested
    r <- jmv::ttestIS(data, vars = "score", group = "group", eqv = TRUE)

    # THEN F is NaN, with a footnote
    cell <- r$assum$eqv$getCell(rowKey = "score", "f")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "F-statistic could not be calculated")
})

testthat::test_that("ttestIS: Shapiro-Wilk footnote with fewer than three observations", {
    # GIVEN one observation per group
    data <- data.frame(score = c(1, 2), group = factor(c("a", "b")))

    # WHEN the normality test is requested
    r <- jmv::ttestIS(data, vars = "score", group = "group", norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$assum$norm$getCell(rowKey = "score", "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too few samples to compute statistic (N < 3)")
})

testthat::test_that("ttestIS: Shapiro-Wilk footnote with more than 5000 observations", {
    # GIVEN 5002 observations, more than shapiro.test() accepts
    data <- data.frame(score = as.numeric(1:5002), group = factor(rep(c("a", "b"), 2501)))

    # WHEN the normality test is requested
    r <- jmv::ttestIS(data, vars = "score", group = "group", norm = TRUE)

    # THEN W is NaN, with a footnote
    cell <- r$assum$norm$getCell(rowKey = "score", "w")
    testthat::expect_true(is.nan(cell$value))
    testthat::expect_equal(unlist(cell$footnotes), "Too many samples to compute statistic (N > 5000)")
})

# Plots

testthat::test_that("ttestIS: draws the descriptives plot", {
    # GIVEN two groups of four and six
    # WHEN the descriptives plot is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", plots = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]]$desc)
})

testthat::test_that("ttestIS: draws the Q-Q plot", {
    # GIVEN two groups of four and six
    # WHEN the Q-Q plot is requested
    r <- jmv::ttestIS(twoGroups, vars = "score", group = "group", qq = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]]$qq)
})
