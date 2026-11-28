testthat::context('corrpart')

testthat::test_that('All options in the corrPart work for partial correlation (sunny)', {
    df <- data.frame(
        `var 1` = c(8, 51, 2, 74, 1, 91, 5, 25, 1, 59, 5, 32, 7),
        `var 2` = c(2, NA, NaN, 3, -1, -2, 1, 1, -2, 2, -2, -3, 3),
        `var 3` = c(0, 4, 19, 5, 9, 15, 1, 4, 19, 10, 13, 7, 5),
        check.names = FALSE
    )

    r <- jmv::corrPart(
        data = df,
        vars = c("var 1", "var 2"),
        controls = "var 3",
        type = "part",
        spearman = TRUE,
        kendall = TRUE,
        n = TRUE
    )

    # Test correlation table
    corTable <- r$matrix

    # Test Pearson's r
    testthat::expect_equal(
        0.254, as.numeric(corTable$getCell(rowKey="var 2", "var 1[r]")$value), tolerance = 1e-3
    )

    # Test Pearson's r p-value
    testthat::expect_equal(
        0.478, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rp]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho
    testthat::expect_equal(
        0.197, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rho]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho p-value
    testthat::expect_equal(
        0.586, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rhop]")$value), tolerance = 1e-3
    )

    # Test Kendall's tau
    testthat::expect_equal(
        0.193, as.numeric(corTable$getCell(rowKey="var 2", "var 1[tau]")$value), tolerance = 1e-3
    )

    # Test Kendall's tau p-value
    testthat::expect_equal(
        0.436, as.numeric(corTable$getCell(rowKey="var 2", "var 1[taup]")$value), tolerance = 1e-3
    )

    # Test N
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 2", "var 1[n]")$value))
})

testthat::test_that('All options in the corrPart work for semipartial correlation (sunny)', {
    df <- data.frame(
        `var 1` = c(8, 51, 2, 74, 1, 91, 5, 25, 1, 59, 5, 32, 7),
        `var 2` = c(2, NA, NaN, 3, -1, -2, 1, 1, -2, 2, -2, -3, 3),
        `var 3` = c(0, 4, 19, 5, 9, 15, 1, 4, 19, 10, 13, 7, 5),
        check.names = FALSE
    )

    r <- jmv::corrPart(
        data = df,
        vars = c("var 1", "var 2"),
        controls = "var 3",
        type = "semi",
        spearman = TRUE,
        kendall = TRUE,
        n = TRUE
    )

    # Test correlation table
    corTable <- r$matrix

    # Test Pearson's r
    testthat::expect_equal(
        0.194, as.numeric(corTable$getCell(rowKey="var 2", "var 1[r]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.251, as.numeric(corTable$getCell(rowKey="var 1", "var 2[r]")$value), tolerance = 1e-3
    )

    # Test Pearson's r p-value
    testthat::expect_equal(
        0.591, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rp]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.484, as.numeric(corTable$getCell(rowKey="var 1", "var 2[rp]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho
    testthat::expect_equal(
        0.162, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rho]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.196, as.numeric(corTable$getCell(rowKey="var 1", "var 2[rho]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho p-value
    testthat::expect_equal(
        0.656, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rhop]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.587, as.numeric(corTable$getCell(rowKey="var 1", "var 2[rhop]")$value), tolerance = 1e-3
    )

    # Test Kendall's tau
    testthat::expect_equal(
        0.177, as.numeric(corTable$getCell(rowKey="var 2", "var 1[tau]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.193, as.numeric(corTable$getCell(rowKey="var 1", "var 2[tau]")$value), tolerance = 1e-3
    )

    # Test Kendall's tau p-value
    testthat::expect_equal(
        0.477, as.numeric(corTable$getCell(rowKey="var 2", "var 1[taup]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.436, as.numeric(corTable$getCell(rowKey="var 1", "var 2[taup]")$value), tolerance = 1e-3
    )

    # Test N
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 2", "var 1[n]")$value))
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 1", "var 2[n]")$value))
})

testthat::test_that("partial correlation handles collinear control variables", {
    # GIVEN two control variables where c2 = 2 * c1, so their covariance matrix is singular
    data <- data.frame(
        a = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 10),
        b = c(2, 1, 4, 3, 6, 5, 7, 9, 8, 10),
        c1 = c(1, 1, 2, 2, 3, 3, 4, 4, 5, 6)
    )
    data$c2 <- 2 * data$c1

    # WHEN computing the partial correlation controlling for both
    results <- jmv::corrPart(data, vars=c("a", "b"), controls=c("c1", "c2"))

    # THEN r equals the correlation of the residuals of a and b after regressing on c1
    matrix <- results$matrix
    testthat::expect_equal(matrix$getCell(rowKey="b", "a[r]")$value, -0.4655, tolerance = 1e-4)

    # AND a note warns that some variables are perfectly related
    testthat::expect_match(matrix$notes$singular$note, "perfectly related")
})

testthat::test_that("one-sided p-values use the opposite tail when r goes the other way", {
    # GIVEN two strongly negatively correlated variables
    data <- data.frame(
        x = c(1, 2, 3, 4, 5, 6, 7, 8),
        y = c(8, 6, 7, 5, 3, 4, 2, 1)
    )

    # WHEN testing both one-sided hypotheses
    args <- list(data=data, vars=c("x", "y"), controls=NULL, spearman=TRUE, kendall=TRUE)
    pos <- do.call(jmv::corrPart, c(args, hypothesis="pos"))$matrix
    neg <- do.call(jmv::corrPart, c(args, hypothesis="neg"))$matrix

    # THEN the two p-values of each statistic add up to 1 instead of p = 1 for the wrong direction
    for (stat in c("x[rp]", "x[rhop]", "x[taup]")) {
        pPos <- pos$getCell(rowKey="y", stat)$value
        pNeg <- neg$getCell(rowKey="y", stat)$value
        testthat::expect_equal(pPos + pNeg, 1, info=stat)
        testthat::expect_lt(pPos, 1, label=stat)
    }

    # AND Pearson's p matches the correlation matrix, which uses cor.test()
    matrix <- jmv::corrMatrix(data, vars=c("x", "y"), hypothesis="pos")$matrix
    testthat::expect_equal(
        pos$getCell(rowKey="y", "x[rp]")$value, matrix$getCell(rowKey="y", "x[rp]")$value
    )
})
