# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('anovaonew')

data('ToothGrowth', package='datasets')

testthat::test_that('All options in the anovaOneW work (sunny)', {
    dat <- ToothGrowth
    dat$dose <- factor(dat$dose)

    r <- jmv::anovaOneW(
        dat,
        deps = "len",
        group = "dose",
        fishers = TRUE,
        desc = TRUE,
        norm = TRUE,
        eqv = TRUE,
        phMethod = "gamesHowell",
        phTest = TRUE
    )

    # Test anova table
    main <-r$anova$asDF
    testthat::expect_equal(67.416, main$`F[fisher]`, tolerance = 1e-5)
    testthat::expect_equal(68.401, main$`F[welch]`, tolerance = 1e-5)
    testthat::expect_equal(2, main$`df1[fisher]`)
    testthat::expect_equal(2, main$`df1[welch]`)
    testthat::expect_equal(57, main$`df2[fisher]`)
    testthat::expect_equal(37.743, main$`df2[welch]`, tolerance = 1e-5)
    testthat::expect_equal(9.5333e-16, main$`p[fisher]`, tolerance = 1e-5)
    testthat::expect_equal(2.8124e-13, main$`p[welch]`, tolerance = 1e-5)

    # Test descriptives table
    desc <- r$desc$asDF
    ns <- as.numeric(tapply(dat$len, dat$dose, length))
    means <- as.numeric(tapply(dat$len, dat$dose, mean))
    sds <- as.numeric(tapply(dat$len, dat$dose, sd))
    ses <- sds / sqrt(ns)

    testthat::expect_equal(ns, desc$num, tolerance = 1e-5)
    testthat::expect_equal(means, desc$mean, tolerance = 1e-5)
    testthat::expect_equal(sds, desc$sd, tolerance = 1e-5)
    testthat::expect_equal(ses, desc$se, tolerance = 1e-5)

    # Test normality table
    norm <- r$assump$norm$asDF
    testthat::expect_equal(0.967, norm$w, tolerance = 1e-3)
    testthat::expect_equal(0.108, norm$p, tolerance = 1e-3)

    # Test levene's table
    levene <- r$assump$eqv$asDF
    testthat::expect_equal(0.73276, levene$F, tolerance = 1e-5)
    testthat::expect_equal(2, levene$df1, tolerance = 1e-5)
    testthat::expect_equal(57, levene$df2, tolerance = 1e-5)
    testthat::expect_equal(0.48505, levene$p, tolerance = 1e-5)

    # Test post-hoc table
    postHoc <- r$postHoc[[1]]
    testthat::expect_equal(-9.13, postHoc$getCell(rowKey="0.5", "1[md]")$value, tolerance = 1e-5)
    testthat::expect_equal(-6.4766, postHoc$getCell(rowKey="0.5", "1[t]")$value, tolerance = 1e-5)
    testthat::expect_equal(37.9864, postHoc$getCell(rowKey="0.5", "1[df]")$value, tolerance = 1e-5)
    testthat::expect_equal(3.76225e-07, postHoc$getCell(rowKey="0.5", "1[p]")$value, tolerance = 1e-10)

    testthat::expect_equal(-15.495, postHoc$getCell(rowKey="0.5", "2[md]")$value, tolerance = 1e-5)
    testthat::expect_equal(-11.799, postHoc$getCell(rowKey="0.5", "2[t]")$value, tolerance = 1e-5)
    testthat::expect_equal(36.8826, postHoc$getCell(rowKey="0.5", "2[df]")$value, tolerance = 1e-5)
    testthat::expect_equal(0, postHoc$getCell(rowKey="0.5", "2[p]")$value, tolerance = 1e-10)

    testthat::expect_equal(-6.365, postHoc$getCell(rowKey="1", "2[md]")$value, tolerance = 1e-5)
    testthat::expect_equal(-4.9005, postHoc$getCell(rowKey="1", "2[t]")$value, tolerance = 1e-5)
    testthat::expect_equal(37.101, postHoc$getCell(rowKey="1", "2[df]")$value, tolerance = 1e-5)
    testthat::expect_equal(5.5686e-05, postHoc$getCell(rowKey="1", "2[p]")$value, tolerance = 1e-9)
})

testthat::test_that("anovaOneW rejects group variables containing levels with no observations", {

    # GIVEN ToothGrowth data with dose 1 filtered out but its level retained
    dat <- ToothGrowth
    dat$dose <- factor(dat$dose)
    dat <- dat[dat$dose != 1, ]

    # WHEN we run a One-Way ANOVA on the filtered data
    # THEN the analysis should be rejected with an informative error message
    testthat::expect_error(
        jmv::anovaOneW(dat, deps = "len", group = "dose"),
        "Factor 'dose' contains levels with no observations: '1'"
    )
})

# Three groups of unequal size, used by the tests below:
#   score  a: 2, 4, 6            b: 5, 6, 8, 9          c: 7, 9, 10, 11, 13
#   y2     a: 1.5, 2.5, missing  b: 3.0, 4.5, 4.0, 6.5  c: 5.0, 9.5, 3.5, 8.0, 12.0
owData <- data.frame(
    score = c(2, 4, 6, 5, 6, 8, 9, 7, 9, 10, 11, 13),
    y2 = c(1.5, 2.5, NA, 3.0, 4.5, 4.0, 6.5, 5.0, 9.5, 3.5, 8.0, 12.0),
    g = factor(rep(c("a", "b", "c"), c(3, 4, 5)))
)

testthat::test_that("anovaOneW: Shapiro-Wilk test of the residuals", {
    # GIVEN score in three groups, with residuals -2, 0, 2, -2, -1, 1, 2,
    # -3, -1, 0, 1, 3 from the group means
    # WHEN the normality test is requested
    r <- jmv::anovaOneW(owData, deps = "score", group = "g", norm = TRUE)

    # THEN it tests those residuals, as the ANOVA does
    #   Reference: shapiro.test() in R 4.5
    testthat::expect_equal(cellValue(r$assump$norm, "score", "w"), 0.96501648, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$norm, "score", "p"), 0.85228701, tolerance = 1e-6)
})
