# 31 cases of x: 12 a, 5 b, 4 c, 9 d and a missing value; used throughout
# this file
ntData <- data.frame(x = factor(c(rep("a", 12), rep("b", 5), rep("c", 4), rep("d", 9), NA)))

# Statistics

testthat::test_that("propTestN: observed counts and proportions", {
    # GIVEN x, missing in one case
    # WHEN the test is run
    r <- jmv::propTestN(ntData, var = "x")
    table <- r$props$asDF

    # THEN each level has its count out of the 30 cases with a value
    testthat::expect_equal(table$level, c("a", "b", "c", "d"))
    testthat::expect_equal(table$`count[obs]`, c(12, 5, 4, 9))
    testthat::expect_equal(table$`prop[obs]`, c(12, 5, 4, 9) / 30)
})

testthat::test_that("propTestN: goodness of fit to equal proportions", {
    # GIVEN 12, 5, 4 and 9 cases, where equal proportions expect 7.5 each
    # WHEN the test is run
    r <- jmv::propTestN(ntData, var = "x", expected = TRUE)

    # THEN χ² sums (observed - expected)² / expected: (4.5² + 2.5² + 3.5² +
    # 1.5²) / 7.5 = 41 / 7.5, on 3 df
    testthat::expect_equal(cellValue(r$tests, 1, "chi"), 41 / 7.5)
    testthat::expect_equal(cellValue(r$tests, 1, "df"), 3)
    testthat::expect_equal(cellValue(r$tests, 1, "p"), pchisq(41 / 7.5, 3, lower.tail = FALSE))

    # AND the expected counts and proportions are shown
    testthat::expect_equal(r$props$asDF$`count[exp]`, rep(7.5, 4))
    testthat::expect_equal(r$props$asDF$`prop[exp]`, rep(0.25, 4))
})

testthat::test_that("propTestN: goodness of fit to given proportions", {
    # GIVEN 12, 5, 4 and 9 cases
    # WHEN they are expected in the ratio 3:1:1:1, so 15, 5, 5 and 5
    r <- jmv::propTestN(ntData, var = "x", expected = TRUE, ratio = c(3, 1, 1, 1))

    # THEN χ² is 3² / 15 + 0² / 5 + 1² / 5 + 4² / 5 = 4, on 3 df
    testthat::expect_equal(cellValue(r$tests, 1, "chi"), 4)
    testthat::expect_equal(cellValue(r$tests, 1, "df"), 3)
    testthat::expect_equal(cellValue(r$tests, 1, "p"), pchisq(4, 3, lower.tail = FALSE))
    testthat::expect_equal(r$props$asDF$`count[exp]`, c(15, 5, 5, 5))
    testthat::expect_equal(r$props$asDF$`prop[exp]`, c(0.5, 1 / 6, 1 / 6, 1 / 6))
})

# Data handling

testthat::test_that("propTestN: a level with no cases counts as 0", {
    # GIVEN x with a fifth level, e, that no case has
    data <- ntData
    levels(data$x) <- c("a", "b", "c", "d", "e")

    # WHEN the test is run
    r <- jmv::propTestN(data, var = "x")

    # THEN e has a count of 0 and is expected 6 times, adding 6 to χ²:
    # (6² + 1² + 2² + 3² + 6²) / 6 = 86 / 6, on 4 df
    testthat::expect_equal(cellValue(r$props, "e", "count[obs]"), 0)
    testthat::expect_equal(cellValue(r$tests, 1, "chi"), 86 / 6)
    testthat::expect_equal(cellValue(r$tests, 1, "df"), 4)
})

testthat::test_that("propTestN: counts as the data", {
    # GIVEN x's levels with their counts in a second variable
    data <- data.frame(x = factor(c("a", "b", "c", "d")), n = c(12, 5, 4, 9))

    # WHEN the counts are tested
    r <- jmv::propTestN(data, var = "x", counts = "n", expected = TRUE, ratio = c(3, 1, 1, 1))

    # THEN the results are those of the raw data
    expected <- jmv::propTestN(ntData, var = "x", expected = TRUE, ratio = c(3, 1, 1, 1))
    testthat::expect_equal(r$props$asDF, expected$props$asDF)
    testthat::expect_equal(r$tests$asDF, expected$tests$asDF)
})

testthat::test_that("propTestN: names with spaces, symbols and other scripts", {
    # GIVEN x and its counts, with spaces, symbols and non-Latin letters in
    # their names and levels
    levels <- c("ä 1", "月 (2)", "x'3", "y^4")
    data <- data.frame(x = factor(levels, levels = levels), n = c(12, 5, 4, 9))
    names(data) <- c("my scöre~ツ", "y^2 * ш")

    # WHEN the counts are tested
    r <- jmv::propTestN(data, var = "my scöre~ツ", counts = "y^2 * ш")

    # THEN the levels are named, with the values of plain names
    testthat::expect_equal(r$props$asDF$level, c("ä 1", "月 (2)", "x'3", "y^4"))
    testthat::expect_equal(r$props$asDF$`count[obs]`, c(12, 5, 4, 9))
    testthat::expect_equal(cellValue(r$tests, 1, "chi"), 41 / 7.5)
})

# Rejections

testthat::test_that("propTestN: rejects negative, infinite and missing counts", {
    # GIVEN a variable with one count per level
    var <- factor(c('a', 'b', 'c'))

    # WHEN running propTestN with a counts variable containing an invalid value
    # THEN the analysis is rejected with a clear error message
    testthat::expect_error(
        jmv::propTestN(data.frame(var=var, counts=c(5, -2, 3)), 'var', 'counts'),
        regexp='negative',
        ignore.case=TRUE
    )
    testthat::expect_error(
        jmv::propTestN(data.frame(var=var, counts=c(5, Inf, 3)), 'var', 'counts'),
        regexp='infinite',
        ignore.case=TRUE
    )
    testthat::expect_error(
        jmv::propTestN(data.frame(var=var, counts=c(5, NA, 3)), 'var', 'counts'),
        regexp='missing values',
        ignore.case=TRUE
    )
})
