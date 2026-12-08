# Twelve cases, y missing in the last, used throughout this file; x, y and
# z rise together, w falls, and y and z have ties
corrData <- data.frame(
    x = c(2.1, 3.4, 1.9, 5.6, 4.2, 6.8, 3.3, 7.1, 5.0, 8.2, 4.4, 6.0),
    y = c(10, 12, 9, 15, 12, 18, 11, 17, 16, 20, 13, NA),
    z = c(1, 3, 2, 4, 3, 5, 2, 6, 5, 7, 3, 4),
    w = c(5, 3, 6, 2, 4, 1, 5, 2, 3, 1, 4, 2)
)

runPart <- function(controls, ...) {
    do.call(jmv::corrPart, list(data = corrData, vars = c("x", "y"), controls = controls, ...))
}

# Statistics

testthat::test_that("corrPart: partial correlations controlling for one variable", {
    # GIVEN x and y, with z as the control
    # WHEN the partial correlations are requested
    r <- runPart("z", spearman = TRUE, kendall = TRUE)
    table <- r$matrix

    # THEN z is removed from both, using the 11 complete cases
    #   Reference: PARTIAL CORR in SPSS 31 (r); ppcor::pcor.test() in
    #   ppcor 1.1 (rho, tau)
    testthat::expect_equal(cellValue(table, "y", "x[r]"), 0.72191307, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rp]"), 0.018404273, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rho]"), 0.74066956, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rhop]"), 0.014270463, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[tau]"), 0.63107383, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[taup]"), 0.011084512, tolerance = 1e-6)
})

testthat::test_that("corrPart: partial correlations controlling for two variables", {
    # GIVEN x and y, with z and w as controls
    # WHEN the partial correlations are requested
    r <- runPart(c("z", "w"), spearman = TRUE, kendall = TRUE)
    table <- r$matrix

    # THEN both are removed, and the df lose one more
    #   Reference: PARTIAL CORR in SPSS 31 (r); ppcor::pcor.test() in
    #   ppcor 1.1 (rho, tau)
    testthat::expect_equal(cellValue(table, "y", "x[r]"), 0.50502513, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rp]"), 0.16552553, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rho]"), 0.61562108, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rhop]"), 0.077574483, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[tau]"), 0.49866383, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[taup]"), 0.061259921, tolerance = 1e-6)
})

testthat::test_that("corrPart: semipartial correlations remove the controls from the columns", {
    # GIVEN x and y, with z as the control
    # WHEN the semipartial correlations are requested
    r <- runPart("z", type = "semi", spearman = TRUE, kendall = TRUE)
    table <- r$matrix

    # THEN the cell in column y has z removed from y only, and the cell in
    # column x has z removed from x only
    #   Reference: ppcor::spcor.test() in ppcor 1.1
    testthat::expect_equal(cellValue(table, "x", "y[r]"), 0.21781156, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "x", "y[rp]"), 0.54550534, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[r]"), 0.20218725, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rp]"), 0.57535669, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "x", "y[rho]"), 0.21086789, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "x[rho]"), 0.20533709, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "x", "y[tau]"), 0.30301104, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "x", "y[taup]"), 0.22261810, tolerance = 1e-6)

    # AND a note says so
    testthat::expect_equal(
        table$notes$part$note,
        "variation from the control variables is only removed from the variables in the columns"
    )
})

testthat::test_that("corrPart: N counts the complete cases", {
    # GIVEN 12 cases, y missing in one
    # WHEN N is requested
    r <- runPart("z", n = TRUE)

    # THEN it is 11
    testthat::expect_equal(cellValue(r$matrix, "y", "x[n]"), 11)
})

# Notes and flags

testthat::test_that("corrPart: a note names the controls", {
    # GIVEN z and w as controls
    # WHEN the partial correlations are requested
    r <- runPart(c("z", "w"))

    # THEN a note names them
    testthat::expect_match(r$matrix$notes$controls$note, "controlling for .*z.*w")
})

testthat::test_that("corrPart: significant correlations are flagged", {
    # GIVEN x and y controlling for z, with p = .018
    # WHEN flags are requested
    r <- runPart("z", flag = TRUE)

    # THEN r has one star
    testthat::expect_equal(r$matrix$getCell(rowKey = "y", "x[r]")$symbols, "*")
})

# Data handling

testthat::test_that("corrPart: names with spaces, symbols and other scripts", {
    # GIVEN x, y and z, with spaces, symbols and non-Latin letters in their
    # names
    data <- corrData[c("x", "y", "z")]
    names(data) <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月")

    # WHEN the partial correlation is requested
    r <- jmv::corrPart(data, vars = c("my scöre~ツ", "y^2 * ш"), controls = "cov-1 / 月")

    # THEN the cell is named after the variables, with the correlation
    testthat::expect_equal(cellValue(r$matrix, "y^2 * ш", "my scöre~ツ[r]"), 0.72191307, tolerance = 1e-6)
})

testthat::test_that("corrPart: collinear controls count once in the df", {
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

    # AND p only counts c1 in the df, so it equals that of controlling for c1 alone
    alone <- jmv::corrPart(data, vars=c("a", "b"), controls="c1")$matrix
    testthat::expect_equal(
        matrix$getCell(rowKey="b", "a[rp]")$value,
        alone$getCell(rowKey="b", "a[rp]")$value
    )

    # AND a note warns that some variables are perfectly related
    testthat::expect_match(matrix$notes$singular$note, "perfectly related")
})

testthat::test_that("corrPart: redundant controls are found whatever the units", {
    # GIVEN a control c3 = c1 + c2, with all variables in small units
    data <- data.frame(
        x = c(2, 4, 3, 6, 5, 8, 7, 9, 6, 10),
        y = c(1, 3, 4, 4, 6, 5, 8, 7, 9, 9),
        c1 = c(5, 3, 6, 2, 7, 4, 8, 3, 9, 5),
        c2 = c(1, 2, 2, 3, 3, 4, 4, 5, 5, 6)
    )
    data$c3 <- data$c1 + data$c2
    small <- data / 100

    # WHEN controlling for all three
    matrix <- jmv::corrPart(small, vars=c("x", "y"), controls=c("c1", "c2", "c3"))$matrix

    # THEN the results equal SPSS's partial correlation controlling for
    # c1 and c2 (r = .052, p = .902, df = 6), with the note
    testthat::expect_equal(matrix$getCell(rowKey="y", "x[r]")$value, 0.0521, tolerance=1e-3)
    testthat::expect_equal(matrix$getCell(rowKey="y", "x[rp]")$value, 0.902, tolerance=1e-3)
    testthat::expect_match(matrix$notes$singular$note, "perfectly related")
})

testthat::test_that("corrPart: a variable fully explained by the controls has no partial correlation", {
    # GIVEN x = 2 * c1 - c2
    data <- data.frame(
        y = c(1, 3, 4, 4, 6, 5, 8, 7, 9, 9),
        c1 = c(5, 3, 6, 2, 7, 4, 8, 3, 9, 5),
        c2 = c(1, 2, 2, 3, 3, 4, 4, 5, 5, 6)
    )
    data$x <- 2 * data$c1 - data$c2

    # WHEN controlling for c1 and c2
    matrix <- jmv::corrPart(data, vars=c("x", "y"), controls=c("c1", "c2"))$matrix

    # THEN r and p are not available (rather than an arbitrary value or p = 1)
    testthat::expect_true(is.nan(matrix$getCell(rowKey="y", "x[r]")$value))
    testthat::expect_true(is.nan(matrix$getCell(rowKey="y", "x[rp]")$value))
    testthat::expect_match(matrix$notes$singular$note, "perfectly related")
})

testthat::test_that("corrPart: one-sided p uses the opposite tail when r goes the other way", {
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

testthat::test_that("corrPart: the right sign for perfectly related variables", {
    # GIVEN b, a perfect linear function of a, and a control c
    a <- c(1, 2, 3, 4, 5, 6, 7, 8)
    c <- c(2, 1, 4, 3, 6, 5, 8, 7)

    for (slope in c(2, -2)) {
        data <- data.frame(a = a, b = slope * a + 1, c = c)

        # WHEN the partial and semi-partial correlations are computed
        part <- jmv::corrPart(data, vars = c("a", "b"), controls = "c")
        semi <- jmv::corrPart(data, vars = c("a", "b"), controls = "c", type = "semi")

        # THEN the partial correlation is 1 or -1, with the sign of the
        # slope (the controls don't change a perfect relation)
        testthat::expect_equal(part$matrix$getCell(rowKey = "b", "a[r]")$value, sign(slope))

        # AND the semi-partial correlations are a's correlation with its own
        # residual given c: sqrt(1 - r(a, c)^2) = sqrt(1 - 0.9047619^2),
        # with the sign of the slope
        expected <- sign(slope) * sqrt(1 - (19 / 21)^2)
        testthat::expect_equal(semi$matrix$getCell(rowKey = "b", "a[r]")$value, expected)
        testthat::expect_equal(semi$matrix$getCell(rowKey = "a", "b[r]")$value, expected)
    }
})
