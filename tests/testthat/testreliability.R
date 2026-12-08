# Five items for 12 cases, i4 keyed the other way and i5 missing in the
# 11th case, used throughout this file
relData <- data.frame(
    i1 = c(4, 3, 5, 2, 4, 3, 5, 1, 2, 4, 3, 5),
    i2 = c(3, 3, 4, 2, 5, 2, 4, 2, 1, 4, 3, 4),
    i3 = c(5, 2, 4, 3, 4, 3, 5, 2, 2, 5, 2, 4),
    i4 = c(2, 3, 1, 4, 2, 4, 1, 5, 4, 2, 3, 1),
    i5 = c(4, 4, 5, 2, 3, 3, 4, 1, 2, 5, NA, 4)
)

# The items with i4 reversed
runReversed <- function(...) {
    jmv::reliability(relData, vars = c("i1", "i2", "i3", "i4", "i5"), revItems = "i4", ...)
}

# Statistics

testthat::test_that("reliability: Cronbach's alpha", {
    # GIVEN the 5 items, i4 reversed
    # WHEN the scale's reliability is requested
    r <- runReversed()

    # THEN alpha is that of the 11 complete cases
    #   Reference: RELIABILITY /MODEL=ALPHA in SPSS 31, with 6 - i4
    testthat::expect_equal(cellValue(r$scale, 1, "alpha"), 0.95298281, tolerance = 1e-6)
})

testthat::test_that("reliability: scale mean and SD", {
    # GIVEN the 5 items, i4 reversed
    # WHEN the scale mean and SD are requested
    r <- runReversed(meanScale = TRUE, sdScale = TRUE)

    # THEN they are those of each case's mean score: SPSS's sum score, 16.818182
    # with SD 5.9969689, over the 5 items
    #   Reference: RELIABILITY /STATISTICS=SCALE in SPSS 31
    testthat::expect_equal(cellValue(r$scale, 1, "mean"), 16.818182 / 5, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$scale, 1, "sd"), 5.9969689 / 5, tolerance = 1e-6)
})

testthat::test_that("reliability: item statistics", {
    # GIVEN the 5 items, i4 reversed
    # WHEN the item statistics are requested
    r <- runReversed(meanItems = TRUE, sdItems = TRUE, itemRestCor = TRUE, alphaItems = TRUE)
    table <- r$items$asDF

    # THEN each item has its mean and SD, its correlation with the rest of
    # the scale and alpha without it
    #   Reference: RELIABILITY /STATISTICS=DESCRIPTIVE /SUMMARY=TOTAL in SPSS 31
    testthat::expect_equal(table$name, c("i1", "i2", "i3", "i4", "i5"))
    testthat::expect_equal(table$mean, c(3.4545455, 3.0909091, 3.5454545, 3.3636364, 3.3636364), tolerance = 1e-6)
    testthat::expect_equal(table$sd, c(1.3684763, 1.2210279, 1.2135598, 1.4333686, 1.2862914), tolerance = 1e-6)
    testthat::expect_equal(table$itemRestCor, c(0.95634419, 0.81330423, 0.79996834, 0.95570236, 0.83028815), tolerance = 1e-6)
    testthat::expect_equal(table$alpha, c(0.92623405, 0.95125554, 0.95335775, 0.92649573, 0.94846408), tolerance = 1e-6)
})

testthat::test_that("reliability: McDonald's omega", {
    # GIVEN the 5 items, i4 reversed
    # WHEN omega and omega if item dropped are requested
    r <- runReversed(omegaScale = TRUE, omegaItems = TRUE)

    # THEN they are omega total from one factor on the correlations
    #   Reference: psych 2.6.3, omega(nfactors = 1); SPSS 31's
    #   /MODEL=OMEGA, from unstandardised loadings, gives 0.958
    complete <- na.omit(transform(relData, i4 = 6 - i4))
    omega <- function(data) suppressWarnings(psych::omega(data, 1, flip = FALSE, plot = FALSE))$omega.tot
    testthat::expect_equal(cellValue(r$scale, 1, "omega"), omega(complete), tolerance = 1e-6)
    testthat::expect_equal(r$items$asDF$omega, sapply(1:5, function(i) omega(complete[-i])), tolerance = 1e-6)
})

testthat::test_that("reliability: reversed items", {
    # GIVEN the 5 items
    # WHEN i4 is reversed
    r <- runReversed(meanItems = TRUE)

    # THEN its values are turned around its smallest and largest, 1 + 5 - i4
    testthat::expect_equal(cellValue(r$items, "i4", "mean"), 6 - mean(relData$i4[-11]))

    # AND it is footnoted
    testthat::expect_equal(r$items$getCell(rowKey = "i4", "name")$footnotes, "reverse scaled item")
})

testthat::test_that("reliability: an item correlating negatively with the scale", {
    # GIVEN the 5 items, i4 not reversed
    # WHEN the reliability is requested
    r <- jmv::reliability(relData, vars = c("i1", "i2", "i3", "i4", "i5"), itemRestCor = TRUE)

    # THEN alpha is low and i4 correlates negatively with the rest
    #   Reference: RELIABILITY /MODEL=ALPHA in SPSS 31
    testthat::expect_equal(cellValue(r$scale, 1, "alpha"), 0.25085034, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$items, "i4", "itemRestCor"), -0.95570236, tolerance = 1e-6)

    # AND a note suggests reversing it
    testthat::expect_match(r$scale$notes$negCor$note, "item 'i4' correlates negatively with the total scale")
})

# Data handling

testthat::test_that("reliability: a case missing a value is left out", {
    # GIVEN the 5 items, with i5 missing in the 11th case
    # WHEN the reliability is requested
    r <- runReversed(omegaScale = TRUE, meanItems = TRUE)

    # THEN it is that without the case
    expected <- jmv::reliability(relData[-11, ], vars = c("i1", "i2", "i3", "i4", "i5"), revItems = "i4", omegaScale = TRUE, meanItems = TRUE)
    testthat::expect_equal(r$scale$asDF, expected$scale$asDF)
    testthat::expect_equal(r$items$asDF, expected$items$asDF)
})

testthat::test_that("reliability: names with spaces, symbols and other scripts", {
    # GIVEN the items with spaces, symbols and non-Latin letters in their names
    data <- relData
    names(data) <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月", "x (4)", "x'5")

    # WHEN the reliability is requested, reversing the fourth
    r <- jmv::reliability(data, vars = names(data), revItems = "x (4)", omegaScale = TRUE, alphaItems = TRUE, omegaItems = TRUE)

    # THEN the items are named after them, with the values of plain names
    testthat::expect_equal(r$items$asDF$name, names(data))
    testthat::expect_equal(cellValue(r$scale, 1, "alpha"), 0.95298281, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$items, "x (4)", "alpha"), 0.92649573, tolerance = 1e-6)
    testthat::expect_equal(r$items$getCell(rowKey = "x (4)", "name")$footnotes, "reverse scaled item")
})

testthat::test_that("reliability: no alpha or omega if item dropped with two items", {
    # GIVEN a scale of only two items
    data <- data.frame(
        a = c(1, 2, 3, 4, 5, 2, 3, 4),
        b = c(2, 2, 3, 5, 4, 1, 3, 5)
    )

    # WHEN requesting alpha and omega if item dropped
    results <- jmv::reliability(data, vars=c("a", "b"), alphaItems=TRUE, omegaItems=TRUE)

    # THEN they are not computed, since a single remaining item has no
    # alpha or omega
    testthat::expect_equal(results$items$asDF$alpha, c(NaN, NaN))
    testthat::expect_equal(results$items$asDF$omega, c(NaN, NaN))
})

# Rejections

testthat::test_that("reliability: no results with fewer than two items", {
    df <- data.frame(y1 = c(4,4,3,4,8,0,9,8,8,6,0,3))
    r <- jmv::reliability(df, c("y1"))

    testthat::expect_true(is.na(r$scale$asDF$alpha))
})

testthat::test_that("reliability: rejects infinite values", {
    df <- data.frame(
        y1 = c(4,4,3,4,8,0,9,8,8,6,0,3),
        inf = c(Inf, Inf, -Inf, 2, 4, 2, 1.2, 3, 4, 2.3, 5.3, 2.23)
    )

    testthat::expect_error(
        jmv::reliability(df, c("y1", "inf")),
        "Item 'inf' contains infinite values",
        fixed=TRUE
    )
})

testthat::test_that("reliability: rejects an item with only missing values, naming it", {
    # GIVEN an item whose values are all missing
    df <- data.frame(
        y1 = c(4,4,3,4,8,0,9,8,8,6,0,3),
        y2 = c(3,2,5,4,6,1,7,7,6,5,1,2),
        allNA = rep(NA_real_, 12)
    )

    # WHEN running reliability
    # THEN the analysis is rejected naming the all missing item, and only it
    error <- testthat::expect_error(
        jmv::reliability(df, c("y1", "y2", "allNA")),
        "Item 'allNA' contains only missing values",
        fixed=TRUE
    )
    testthat::expect_length(conditionMessage(error), 1)
})

testthat::test_that("reliability: rejects data with no complete rows", {
    # GIVEN two items that never have a value on the same row
    df <- data.frame(
        y1 = c(4,4,3,4,8,0,NA,NA,NA,NA,NA,NA),
        y2 = c(NA,NA,NA,NA,NA,NA,7,7,6,5,1,2)
    )

    # WHEN running reliability
    # THEN the analysis is rejected saying the dataset has no rows left
    testthat::expect_error(
        jmv::reliability(df, c("y1", "y2")),
        regexp="contains 0 rows",
        ignore.case=TRUE
    )
})

testthat::test_that("reliability: rejects data with a single complete row", {
    # GIVEN items that share a value on one row only
    df <- data.frame(
        y1 = c(4,4,3,4,8,0,9,NA,NA,NA,NA,NA),
        y2 = c(NA,NA,NA,NA,NA,NA,7,7,6,5,1,2)
    )

    # WHEN running reliability
    # THEN the analysis is rejected saying the items have no variance
    testthat::expect_error(
        jmv::reliability(df, c("y1", "y2")),
        "Item 'y1' has no variance",
        fixed=TRUE
    )
})

# Plots

testthat::test_that("reliability: correlation heatmap", {
    # GIVEN the 5 items
    # WHEN the correlation plot is requested
    r <- runReversed(corPlot = TRUE)

    # THEN it renders
    expectRenders(r$corPlot)
})
