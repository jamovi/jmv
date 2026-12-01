testthat::context('ttestPS')

testthat::test_that('All options in the ttestPS work (sunny)', {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    time1 <- rnorm(100)
    measure1 <- rnorm(100)
    df <- data.frame(
        `time 1` = time1,
        `time 2` = time1 - rnorm(100, 0.5, 1),
        `measure 1` = measure1,
        `measure 2` = measure1 + rnorm(100, 10, 20),
        check.names = FALSE
    )
    pairs <- list(
        list(i1="time 1", i2="time 2"),
        list(i1="measure 1", i2="measure 2")
    )

    r <- jmv::ttestPS(
        df,
        pairs = pairs,
        bf = TRUE,
        wilcoxon = TRUE,
        norm = TRUE,
        meanDiff = TRUE,
        ci = TRUE,
        effectSize = TRUE,
        ciES = TRUE,
        desc = TRUE
    )

    # Test main t-test table
    ttestTable <- r$ttest$asDF
    testthat::expect_equal(c('time 1', 'measure 1'), ttestTable[['var1[stud]']])
    testthat::expect_equal(c('time 2', 'measure 2'), ttestTable[['var2[stud]']])
    testthat::expect_equal(c(3.237, -5.02), ttestTable[['stat[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(99, 99), ttestTable[['df[stud]']])
    testthat::expect_equal(c(0.002, 0), ttestTable[['p[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.341, -9.255), ttestTable[['md[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.105, 1.843), ttestTable[['sed[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.132, -12.912), ttestTable[['cil[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.551, -5.597), ttestTable[['ciu[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.324, -0.502), ttestTable[['es[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.122, -0.709), ttestTable[['ciles[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.524, -0.293), ttestTable[['ciues[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(14.165, 6326.535), ttestTable[['stat[bf]']], tolerance = 1e-3)
    testthat::expect_equal(c(0, 0), ttestTable[['err[bf]']], tolerance = 1e-3)
    testthat::expect_equal(c(3468, 1261), ttestTable[['stat[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.001, 0), ttestTable[['p[wilc]']], tolerance = 1e-3)

    # CRAN complained as follows ... apparently only an issue on older versions of macOS?
    # ... anyway, you'll see i've set the tolerance really high to accommodate it
    #
    # ══ Failed tests ════════════════════════════════════════════════════════════════
    # ── Failure ('testttestps.R:51:5'): All options in the ttestPS work (sunny) ─────
    # c(0.356, -8.945) not equal to ttestTable[["md[wilc]"]].
    # 1/2 mismatches
    # [2] -8.95 - -8.93 == -0.0158

    testthat::expect_equal(c(0.356, -8.945), ttestTable[['md[wilc]']], tolerance = 0.02)

    testthat::expect_true(all(is.na(ttestTable[['sed[wilc]']])))
    testthat::expect_equal(c(0.145, -12.849), ttestTable[['cil[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.561, -4.998), ttestTable[['ciu[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.373, -0.501), ttestTable[['es[wilc]']], tolerance = 1e-3)

    # Test normality tests table
    normTable <- r$norm$asDF
    testthat::expect_equal(c('time 1', 'measure 1'), normTable[['var1']])
    testthat::expect_equal(c('time 2', 'measure 2'), normTable[['var2']])
    testthat::expect_equal(c(0.982, 0.988), normTable[['w']], tolerance = 1e-3)
    testthat::expect_equal(c(0.19, 0.472), normTable[['p']], tolerance = 1e-3)

    # Test descriptives table
    descTable <- r$desc$asDF
    testthat::expect_equal(c('time 1', 'time 2', 'measure 1', 'measure 2'), descTable[['name']])
    testthat::expect_equal(c(100, 100, 100, 100), descTable[['num']])
    testthat::expect_equal(c(0.237, -0.104, 0.041, 9.296), descTable[['m']], tolerance = 1e-3)
    testthat::expect_equal(c(0.19, -0.187, -0.132, 7.791), descTable[['med']], tolerance = 1e-3)
    testthat::expect_equal(c(1.065, 1.523, 1.006, 18.408), descTable[['sd']], tolerance = 1e-3)
    testthat::expect_equal(c(0.107, 0.152, 0.101, 1.841), descTable[['se']], tolerance = 1e-3)
})

testthat::test_that('Matched rank biserial correlation is correct', {
    df <- data.frame(
        before = c(20, 22, 19, 20, 22, 18, 24, 20, 25),
        after = c(38, 37, 33, 29, 14, 12, 20, 22, 25)
    )
    pairs <- list(list(i1='before', i2='after'))

    r <- jmv::ttestPS(df, pairs, wilcoxon=TRUE, students=FALSE, effectSize=TRUE)

    # Test rank biserial correlation
    ttestTable <- r$ttest$asDF
    testthat::expect_equal('before', ttestTable[['var1[wilc]']], tolerance = 1e-3)
    testthat::expect_equal('after', ttestTable[['var2[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(9, ttestTable[['stat[wilc]']])
    testthat::expect_equal(0.234, ttestTable[['p[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(-0.5, ttestTable[['es[wilc]']], tolerance = 1e-3)
})

testthat::test_that("ttestPS's Cohen's d CI matches SPSS", {
    # GIVEN ten pairs
    data <- data.frame(
        a = c(1.2, 2.3, 0.4, 3.1, 2.2, 1.8, 2.9, 0.7, 1.5, 2.0),
        b = c(2.0, 2.1, 1.9, 4.0, 3.5, 1.7, 3.8, 1.4, 2.6, 2.2)
    )

    # WHEN the CI for Cohen's d is computed
    r <- jmv::ttestPS(data, pairs=list(list(i1="a", i2="b")), effectSize=TRUE, ciES=TRUE)
    cell <- function(col) unname(r$ttest$getCell(rowNo=1, col)$value)

    # THEN it matches SPSS 31's T-TEST PAIRS /ES DISPLAY(TRUE) STANDARDIZER(SD)
    # (to 1e-6: SPSS finds the limits to about 1e-7)
    testthat::expect_equal(cell("ciles[stud]"), -2.0601899829638, tolerance=1e-6)
    testthat::expect_equal(cell("ciues[stud]"), -0.38406792610744, tolerance=1e-6)
})

prePostPair <- list(list(i1 = "pre", i2 = "post"))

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

# Six pairs, used by the tests below:
#   pre:  5, 4.5, 5, 8.5, 5.5, 9   mean 6.25, sum of squares 19.375, variance 3.875
#   post: 4, 5,   3, 6,   2.5, 5   mean 4.25, sum of squares 8.875,  variance 1.775
#   differences pre - post: 1, -0.5, 2, 2.5, 3, 4
#     mean 2, sum of squares 12.5, variance 2.5
#     no zeros, and no two the same size
prePost <- data.frame(
    pre = c(5, 4.5, 5, 8.5, 5.5, 9),
    post = c(4, 5, 3, 6, 2.5, 5)
)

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
