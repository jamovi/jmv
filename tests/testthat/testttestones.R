# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('ttestOneS')

testthat::test_that('All options in the ttestOneS work (sunny)', {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    df <- data.frame(
        `dep 1` = rnorm(100, 0, 1),
        `dep 2` = rnorm(100, 2, 0.1),
        `dep 3` = rnorm(100, 10, 5),
        check.names = FALSE
    )

    r <- jmv::ttestOneS(
        df,
        vars = c("dep 1", "dep 2", "dep 3"),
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
    testthat::expect_equal(c('dep 1', 'dep 2', 'dep 3'), ttestTable[['var[stud]']])
    testthat::expect_equal(c(2.225, 199.13, 17.46), ttestTable[['stat[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(99, 99, 99), ttestTable[['df[stud]']])
    testthat::expect_equal(c(0.028, 0, 0), ttestTable[['p[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.237, 2.004, 9.207), ttestTable[['md[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.026, 1.984, 8.16), ttestTable[['cil[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.448, 2.024, 10.253), ttestTable[['ciu[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.223, 19.913, 1.746), ttestTable[['es[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.024, 17.082, 1.432), ttestTable[['ciles[stud]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.42, 22.643, 2.056), ttestTable[['ciues[stud]']], tolerance = 1e-3)
    testthat::expect_equal(
        c(1.163, 2.203e+126, 5.448e+28), ttestTable[['stat[bf]']], tolerance = 1e-3
    )
    testthat::expect_equal(c(0, 0, 0), ttestTable[['err[bf]']], tolerance = 1e-3)
    testthat::expect_equal(c(3117, 5050, 5016), ttestTable[['stat[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.042, 0, 0), ttestTable[['p[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.233, 1.998, 9.281), ttestTable[['md[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.006, 1.979, 8.226), ttestTable[['cil[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.459, 2.019, 10.307), ttestTable[['ciu[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.234, 1, 0.987), ttestTable[['es[wilc]']], tolerance = 1e-3)

    # Test normality tests table
    normTable <- r$normality$asDF
    testthat::expect_equal(c('dep 1', 'dep 2', 'dep 3'), normTable[['name']])
    testthat::expect_equal(c(0.992, 0.973, 0.982), normTable[['w']], tolerance = 1e-3)
    testthat::expect_equal(c(0.849, 0.039, 0.19), normTable[['p']], tolerance = 1e-3)

    # Test descriptives table
    descTable <- r$descriptives$asDF
    testthat::expect_equal(c('dep 1', 'dep 2', 'dep 3'), descTable[['name']])
    testthat::expect_equal(c(100, 100, 100), descTable[['num']])
    testthat::expect_equal(c(0.237, 2.004, 9.207), descTable[['mean']], tolerance = 1e-3)
    testthat::expect_equal(c(0.19, 1.987, 9.819), descTable[['median']], tolerance = 1e-3)
    testthat::expect_equal(c(1.065, 0.101, 5.273), descTable[['sd']], tolerance = 1e-3)
    testthat::expect_equal(c(0.107, 0.01, 0.527), descTable[['se']], tolerance = 1e-3)
})

testthat::test_that('Matched rank biserial correlation is correct', {
    df <- data.frame(
        before = c(20, 22, 19, 20, 22, 18, 24, 20, 25),
        after = c(38, 37, 33, 29, 14, 12, 20, 22, 25)
    )
    df$dif <- df$after - df$before

    r <- jmv::ttestOneS(df, vars = "dif", wilcoxon=TRUE, students=FALSE, effectSize=TRUE)

    # Test rank biserial correlation
    ttestTable <- r$ttest$asDF
    testthat::expect_equal('dif', ttestTable[['var[wilc]']])
    testthat::expect_equal(27, ttestTable[['stat[wilc]']])
    testthat::expect_equal(0.234, ttestTable[['p[wilc]']], tolerance = 1e-3)
    testthat::expect_equal(0.5, ttestTable[['es[wilc]']], tolerance = 1e-3)
})

testthat::test_that('Matched rank biserial correlation works with non zero test value', {
    df <- data.frame(x = c(1, 5, 3, 4, 4, 2, 3, 2, 1, 4, 5, 4, 3, 1))

    r <- jmv::ttestOneS(
        df, testValue=3, vars="x", hypothesis="gt", wilcoxon=TRUE, students=FALSE, effectSize=TRUE
    )

    # Test rank biserial correlation
    ttestTable <- r$ttest$asDF
    testthat::expect_equal(-0.0303, ttestTable[['es[wilc]']], tolerance = 1e-3)
})

testthat::test_that("ttestOneS's Cohen's d CI matches SPSS", {
    # GIVEN ten values, tested against 1
    data <- data.frame(a = c(1.2, 2.3, 0.4, 3.1, 2.2, 1.8, 2.9, 0.7, 1.5, 2.0))

    # WHEN the CI for Cohen's d is computed
    r <- jmv::ttestOneS(data, vars="a", testValue=1, effectSize=TRUE, ciES=TRUE)
    cell <- function(col) unname(r$ttest$getCell(rowKey="a", col)$value)

    # THEN it matches SPSS 31's T-TEST /TESTVAL=1 /ES DISPLAY(TRUE)
    # (to 1e-6: SPSS finds the limits to about 1e-7)
    testthat::expect_equal(cell("ciles[stud]"), 0.15532213242445, tolerance=1e-6)
    testthat::expect_equal(cell("ciues[stud]"), 1.6514089211793, tolerance=1e-6)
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
