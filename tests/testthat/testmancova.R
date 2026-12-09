# Two dependent variables, a 3 x 2 design with unequal cells and a
# covariate, used throughout this file
#          x  y
#     a    3  2
#     b    4  3
#     c    4  4
mcData <- data.frame(
    y1 = c(4.1, 5.3, 3.8, 6.0, 5.1, 7.2, 6.4, 5.9, 8.1, 7.0, 6.6, 8.8, 9.1, 7.7, 8.4, 6.9, 9.5, 10.2, 5.2, 7.4),
    y2 = c(2.0, 2.9, 1.7, 3.1, 2.2, 2.8, 3.9, 3.0, 4.4, 2.6, 3.5, 4.1, 5.0, 3.3, 4.6, 2.9, 4.8, 5.6, 2.4, 3.8),
    f = factor(c("a", "a", "a", "a", "b", "b", "b", "b", "b", "b", "c", "c", "c", "c", "c", "c", "c", "c", "a", "b")),
    h = factor(c("x", "y", "x", "y", "x", "y", "x", "y", "x", "y", "x", "y", "x", "y", "x", "y", "x", "y", "x", "x")),
    z = c(1.2, 2.0, 0.8, 2.5, 1.6, 3.1, 2.2, 1.9, 3.4, 2.7, 1.5, 3.0, 3.6, 2.1, 2.9, 1.1, 3.8, 4.2, 1.0, 2.4)
)

runFull <- function(...) {
    jmv::mancova(mcData, deps = c("y1", "y2"), factors = c("f", "h"), covs = "z", ...)
}

# Statistics

testthat::test_that("mancova: the four multivariate statistics", {
    # GIVEN y1 and y2 on f, h, their interaction and z
    # WHEN the MANCOVA is run
    r <- runFull()
    table <- r$multivar

    # THEN each term has Pillai's, Wilks', Hotelling's and Roy's statistics,
    # tested sequentially in the order f, h, z, f:h
    #   Reference: GLM /METHOD=SSTYPE(1) /DESIGN=f h z f*h in SPSS 31
    testthat::expect_equal(r$multivar$asDF$`term[pillai]`, c("f", "h", "f:h", "z"))
    testthat::expect_equal(cellValue(table, "f", "stat[pillai]"), 0.98552600, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "f[pillai]"), 6.3145226, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "df2[pillai]"), 26)
    testthat::expect_equal(cellValue(table, "f", "p[pillai]"), 0.0010897352, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "stat[wilks]"), 0.051257713, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "f[wilks]"), 20.501572, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "df2[wilks]"), 24)
    testthat::expect_equal(cellValue(table, "f", "stat[hotel]"), 17.791636, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "f[hotel]"), 48.926999, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "df2[hotel]"), 22)
    testthat::expect_equal(cellValue(table, "f", "stat[roy]"), 17.751209, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "f[roy]"), 115.38286, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f", "df1[roy]"), 2)
    testthat::expect_equal(cellValue(table, "h", "p[pillai]"), 0.055745990, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "z", "stat[pillai]"), 0.89276871, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "f:h", "p[wilks]"), 0.20627303, tolerance = 1e-6)
})

testthat::test_that("mancova: univariate tests", {
    # GIVEN y1 and y2 on f, h, their interaction and z
    # WHEN the MANCOVA is run
    r <- runFull()
    table <- r$univar

    # THEN each term has its sequential sums of squares for each variable
    #   Reference: GLM /METHOD=SSTYPE(1) in SPSS 31
    testthat::expect_equal(cellValue(table, "fy1", "ss"), 38.583214, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "fy1", "df"), 2)
    testthat::expect_equal(cellValue(table, "fy1", "F"), 115.33409, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "zy2", "ss"), 8.0977311, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "zy2", "p"), 1.2730468e-05, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "hy2", "F"), 1.5841767, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "Residualsy1", "ss"), 2.1744733, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "Residualsy1", "df"), 13)
    testthat::expect_equal(cellValue(table, "Residualsy1", "ms"), 2.1744733 / 13, tolerance = 1e-6)
})

testthat::test_that("mancova: Box's M test", {
    # GIVEN y1 and y2 in the three groups of f, of 5, 7 and 8 cases
    # WHEN Box's M is requested
    r <- jmv::mancova(mcData, deps = c("y1", "y2"), factors = "f", boxM = TRUE)
    table <- r$assump$boxM

    # THEN it is the χ² approximation
    #   Reference: heplots::boxM() in heplots 1.8.7
    testthat::expect_equal(cellValue(table, 1, "chi"), 5.9289155, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df"), 6)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.43120001, tolerance = 1e-6)
})

testthat::test_that("mancova: no Box's M when a cell has too few cases", {
    # GIVEN f and h, whose cell a-y has 2 cases for 2 dependent variables
    # WHEN Box's M is requested
    r <- jmv::mancova(mcData, deps = c("y1", "y2"), factors = c("f", "h"), boxM = TRUE)
    table <- r$assump$boxM

    # THEN it is empty, as that cell's covariance matrix is singular
    testthat::expect_true(is.nan(cellValue(table, 1, "chi")))
    testthat::expect_true(is.nan(cellValue(table, 1, "p")))

    # AND a footnote says why: each cell needs more cases than there are
    # dependent variables, which 2 cases for 2 variables are not
    testthat::expect_match(table$footnotes[1], "more observations than there are dependent variables", fixed = TRUE)
})

testthat::test_that("mancova: Shapiro-Wilk test of multivariate normality", {
    # GIVEN y1 and y2
    # WHEN the multivariate Shapiro-Wilk test is requested
    r <- runFull(shapiro = TRUE)

    # THEN it is R's Shapiro-Wilk test of the scores projected onto the
    # direction of case 18, the case furthest from the means (as
    # mvnormtest::mshapiro.test)
    y <- t(as.matrix(mcData[c("y1", "y2")]))
    centred <- y - rowMeans(y)
    inv <- solve(centred %*% t(centred))
    projected <- as.vector(t(centred[, 18]) %*% inv %*% centred)
    expected <- stats::shapiro.test(projected)
    testthat::expect_equal(which.max(diag(t(centred) %*% inv %*% centred)), 18)
    testthat::expect_equal(cellValue(r$assump$shapiro, 1, "w"), unname(expected$statistic), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$shapiro, 1, "p"), expected$p.value, tolerance = 1e-6)
})

# Data handling

testthat::test_that("mancova: a case missing a value is left out", {
    # GIVEN the data, with y2 missing in the first case
    data <- mcData
    data$y2[1] <- NA

    # WHEN the MANCOVA is run
    r <- jmv::mancova(data, deps = c("y1", "y2"), factors = c("f", "h"), covs = "z")

    # THEN it is the one without that case
    expected <- jmv::mancova(mcData[-1, ], deps = c("y1", "y2"), factors = c("f", "h"), covs = "z")
    testthat::expect_equal(r$multivar$asDF, expected$multivar$asDF)
    testthat::expect_equal(r$univar$asDF, expected$univar$asDF)
})

testthat::test_that("mancova: names with spaces, symbols and other scripts", {
    # GIVEN the data with spaces, symbols and non-Latin letters in the
    # variable and level names
    data <- mcData
    names(data) <- c("my scöre~ツ", "y^2 * ш", "the gröup: a+b", "h (月)", "cov-1 / 月")
    levels(data[[3]]) <- c("a 月", "b (ш)", "c, ツ")

    # WHEN the MANCOVA is run with Box's M
    r <- jmv::mancova(
        data, deps = c("my scöre~ツ", "y^2 * ш"), factors = c("the gröup: a+b", "h (月)"),
        covs = "cov-1 / 月", boxM = TRUE
    )

    # THEN the results are named after them
    testthat::expect_equal(r$multivar$asDF$`term[pillai]`, c("the gröup: a+b", "h (月)", "the gröup: a+b:h (月)", "cov-1 / 月"))
    testthat::expect_equal(r$multivar$asDF$`stat[pillai]`[1], 0.98552600, tolerance = 1e-6)
    testthat::expect_equal(r$univar$asDF$dep[1:2], c("my scöre~ツ", "y^2 * ш"))
    testthat::expect_equal(r$univar$asDF$ss[1], 38.583214, tolerance = 1e-6)
})

# Rejections

testthat::test_that("mancova: rejects dependent variables that are collinear", {
    # GIVEN y2 that is twice y1
    data <- mcData
    data$y2 <- 2 * data$y1

    # WHEN the MANCOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::mancova(data, deps = c("y1", "y2"), factors = "f"),
        "Dependent variables are very highly correlated"
    )
})

testthat::test_that("mancova: rejects a model with no residual df", {
    # GIVEN 6 cases, one in each cell of f and h
    data <- mcData[c(1, 2, 5, 6, 11, 12), ]

    # WHEN the MANCOVA is run with the interaction
    # THEN it is rejected
    testthat::expect_error(
        jmv::mancova(data, deps = c("y1", "y2"), factors = c("f", "h")),
        "Not enough degrees of freedom to estimate all the model effects"
    )
})

# Plots

testthat::test_that("mancova: Q-Q plot", {
    # GIVEN y1 and y2 on f, h and z
    # WHEN the Q-Q plot is requested
    r <- runFull(qqPlot = TRUE)

    # THEN it renders
    expectRenders(r$assump$qqPlot)
})

# Shared code

testthat::test_that("mancova: Box's M keeps cells apart whose level names run together", {
    # GIVEN a 2 x 2 design with levels "1" and "11", where pasting the levels
    # of cells (1, 11) and (11, 1) would give the same "111"
    data <- expand.grid(f1=c("1", "11"), f2=c("1", "11"))[rep(1:4, each=8), ]
    i <- 1:32
    data$y1 <- ((i * 7) %% 11) / 2 + (data$f1 == "11") * (data$f2 == "1") * 3
    data$y2 <- ((i * 5) %% 13) / 3

    # WHEN computing Box's M
    results <- jmv::mancova(data, deps=c("y1", "y2"), factors=c("f1", "f2"), boxM=TRUE)

    # THEN all 4 cells are used: df = (4 - 1) * 2 * 3 / 2 = 9
    #   Reference: boxM() in heplots 1.8.7
    boxM <- results$assump$boxM$asDF
    testthat::expect_equal(boxM$df, 9)
    testthat::expect_equal(boxM$chi, 3.7630592, tolerance = 1e-6)
    testthat::expect_equal(boxM$p, 0.92630392, tolerance = 1e-6)
})
