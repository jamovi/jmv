# 40 people answering yes or no before and after: 20 yes both times, 9 yes
# then no, 3 no then yes and 8 no both times; used throughout this file
pairData <- data.frame(
    before = factor(c("yes", "yes", "no", "no")),
    after = factor(c("yes", "no", "yes", "no")),
    n = c(20, 9, 3, 8)
)

# The same, one row per person
pairRaw <- pairData[rep(1:4, pairData$n), c("before", "after")]

runPaired <- function(...) {
    jmv::contTablesPaired(pairData, rows = "before", cols = "after", counts = "n", ...)
}

# Statistics

testthat::test_that("contTablesPaired: counts and percentages", {
    # GIVEN the 40 pairs
    # WHEN the table is requested with row and column percentages
    r <- runPaired(pcRow = TRUE, pcCol = TRUE)
    table <- r$freqs$asDF

    # THEN each cell has its count and its share of its row and of its column
    testthat::expect_equal(table$before, c("no", "yes", "Total"))
    testthat::expect_equal(table$`1[count]`, c(8, 9, 17))
    testthat::expect_equal(table$`2[count]`, c(3, 20, 23))
    testthat::expect_equal(table$`.total[count]`, c(11, 29, 40))
    testthat::expect_equal(table$`1[pcRow]`, c(8 / 11, 9 / 29, 17 / 40))
    testthat::expect_equal(table$`1[pcCol]`, c(8 / 17, 9 / 17, 1))
})

testthat::test_that("contTablesPaired: McNemar's test", {
    # GIVEN 9 changing from yes to no and 3 from no to yes
    # WHEN McNemar's test is requested, with and without the correction
    r <- runPaired(chiSqCorr = TRUE)

    # THEN χ² is (9 - 3)² / (9 + 3) = 3, and (|9 - 3| - 1)² / 12 corrected,
    # on 1 df, over the 40 pairs
    testthat::expect_equal(cellValue(r$test, 1, "value[mcn]"), 3)
    testthat::expect_equal(cellValue(r$test, 1, "df[mcn]"), 1)
    testthat::expect_equal(cellValue(r$test, 1, "p[mcn]"), pchisq(3, 1, lower.tail = FALSE))
    testthat::expect_equal(cellValue(r$test, 1, "value[cor]"), 25 / 12)
    testthat::expect_equal(cellValue(r$test, 1, "p[cor]"), pchisq(25 / 12, 1, lower.tail = FALSE))
    testthat::expect_equal(cellValue(r$test, 1, "value[n]"), 40)
})

testthat::test_that("contTablesPaired: exact log odds ratio", {
    # GIVEN 9 changing from yes to no and 3 from no to yes
    # WHEN the exact test is requested
    r <- runPaired(exact = TRUE)

    # THEN the log odds ratio is that of the first row's second cell to the
    # second row's first, log(3 / 9) as no sorts before yes, and p is twice the
    # chance of 3 or fewer of the 12 changes going one way:
    # 2 (1 + 12 + 66 + 220) / 2^12
    testthat::expect_equal(cellValue(r$test, 1, "value[exa]"), log(3 / 9))
    testthat::expect_equal(cellValue(r$test, 1, "p[exa]"), 2 * 299 / 4096)
})

testthat::test_that("contTablesPaired: McNemar-Bowker test of a 3 x 3 table", {
    # GIVEN a 3 x 3 table, whose cells off the diagonal pair up as 4 and 1,
    # 2 and 2, and 5 and 1
    levels <- c("p", "q", "r")
    data <- data.frame(
        a = factor(rep(levels, each = 3), levels = levels),
        b = factor(rep(levels, 3), levels = levels),
        n = c(10, 4, 2, 1, 8, 5, 2, 1, 6)
    )

    # WHEN McNemar's test is requested
    r <- jmv::contTablesPaired(data, rows = "a", cols = "b", counts = "n")

    # THEN χ² sums each pair's (difference)² / sum: 9/5 + 0/4 + 16/6, on 3 df
    testthat::expect_equal(cellValue(r$test, 1, "value[mcn]"), 9 / 5 + 16 / 6)
    testthat::expect_equal(cellValue(r$test, 1, "df[mcn]"), 3)
})

testthat::test_that("contTablesPaired: no continuity correction beyond 2 x 2", {
    # GIVEN a 3 x 3 table, which the correction doesn't apply to
    levels <- c("p", "q", "r")
    data <- data.frame(
        a = factor(rep(levels, each = 3), levels = levels),
        b = factor(rep(levels, 3), levels = levels),
        n = c(10, 4, 2, 1, 8, 5, 2, 1, 6)
    )

    # WHEN the corrected χ² is requested
    r <- jmv::contTablesPaired(data, rows = "a", cols = "b", counts = "n", chiSqCorr = TRUE)

    # THEN it is empty, with a footnote saying why
    testthat::expect_true(is.nan(cellValue(r$test, 1, "value[cor]")))
    testthat::expect_match(gsub("\\s+", " ", r$test$asString()), "The continuity correction requires a 2x2 table")
})

# Data handling

testthat::test_that("contTablesPaired: raw data match counts", {
    # GIVEN the 40 pairs, one row per person
    # WHEN the tests are run
    r <- jmv::contTablesPaired(pairRaw, rows = "before", cols = "after", chiSqCorr = TRUE, exact = TRUE)

    # THEN the results are those of the counts
    expected <- runPaired(chiSqCorr = TRUE, exact = TRUE)
    testthat::expect_equal(r$freqs$asDF, expected$freqs$asDF)
    testthat::expect_equal(r$test$asDF, expected$test$asDF)
})

testthat::test_that("contTablesPaired: a person missing an answer is left out", {
    # GIVEN the pairs, with an extra person who answered only before
    data <- rbind(pairRaw, data.frame(before = "yes", after = NA))

    # WHEN the tests are run
    r <- jmv::contTablesPaired(data, rows = "before", cols = "after")

    # THEN there are still 40 pairs
    testthat::expect_equal(cellValue(r$test, 1, "value[n]"), 40)
    testthat::expect_equal(cellValue(r$test, 1, "value[mcn]"), 3)
})

testthat::test_that("contTablesPaired: names with spaces, symbols and other scripts", {
    # GIVEN the pairs, with spaces, symbols and non-Latin letters in the names
    # of the variables and levels
    data <- pairData
    names(data) <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月")
    levels(data[[1]]) <- levels(data[[2]]) <- c("ä (no)", "月 'yes'")

    # WHEN the tests are run
    r <- jmv::contTablesPaired(data, rows = names(data)[1], cols = names(data)[2], counts = names(data)[3], exact = TRUE)

    # THEN the rows are named after them, with the values of plain names
    testthat::expect_equal(r$freqs$asDF[[names(data)[1]]], c("ä (no)", "月 'yes'", "Total"))
    testthat::expect_equal(cellValue(r$test, 1, "value[mcn]"), 3)
    testthat::expect_equal(cellValue(r$test, 1, "value[exa]"), log(3 / 9))
})

# Footnotes and rejections

testthat::test_that("contTablesPaired: McNemar needs a square table", {
    # GIVEN a 2 x 3 table, which is not square
    data <- data.frame(
        a = factor(c("x", "y", "x", "y", "x", "y")),
        b = factor(c("p", "q", "r", "p", "q", "r"))
    )

    # WHEN running the McNemar test
    results <- jmv::contTablesPaired(data, rows="a", cols="b")

    # THEN the footnote says the table must be square
    testthat::expect_match(
        gsub("\\s+", " ", results$test$asString()),
        "McNemar requires a square table"
    )
})

testthat::test_that("contTablesPaired: the exact log odds ratio needs a 2 x 2 table", {
    # GIVEN a 3 x 3 table, for which McNemar works but the exact log odds ratio doesn't
    data <- data.frame(
        a = factor(c("x", "y", "z", "x", "y", "z", "x", "y", "x")),
        b = factor(c("y", "z", "x", "x", "y", "z", "z", "x", "y"))
    )

    # WHEN requesting the exact log odds ratio
    results <- jmv::contTablesPaired(data, rows="a", cols="b", exact=TRUE)

    # THEN the footnote says the exact log odds ratio requires a 2 x 2 table
    output <- gsub("\\s+", " ", results$test$asString())
    testthat::expect_match(output, "The exact log odds ratio requires a 2x2 table")
    testthat::expect_false(grepl("McNemar requires", output))
})

testthat::test_that("contTablesPaired: rejects a variable with one level", {
    # GIVEN an after variable where everyone answered yes
    data <- pairRaw
    data$after <- factor("yes")

    # WHEN the tests are run
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTablesPaired(data, rows = "before", cols = "after"),
        "Column variable 'after' contains fewer than 2 levels",
        fixed = TRUE
    )
})

testthat::test_that("contTablesPaired: rejects negative counts", {
    # GIVEN counts with a negative value
    data <- pairData
    data$n[2] <- -9

    # WHEN the tests are run
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTablesPaired(data, rows = "before", cols = "after", counts = "n"),
        "Counts may not be negative",
        fixed = TRUE
    )
})
