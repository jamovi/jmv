# Three groups of unequal size, with ties within and across groups, and b
# missing one value, used throughout this file:
#   a: 2.1, 3.5, 3.5, 5.0, 1.2
#   b: 4.4, 6.0, 7.2, 5.0, missing, 6.6
#   c: 8.1, 9.0, 7.2, 10.5, 6.0, 11.3, 8.8
npData <- data.frame(
    y = c(2.1, 3.5, 3.5, 5.0, 1.2, 4.4, 6.0, 7.2, 5.0, NA, 6.6, 8.1, 9.0, 7.2, 10.5, 6.0, 11.3, 8.8),
    g = factor(rep(c("a", "b", "c"), c(5, 6, 7)))
)

# Statistics

testthat::test_that("anovaNP: Kruskal-Wallis test", {
    # GIVEN y in three groups, with ties and one missing value
    # WHEN the test is run
    r <- jmv::anovaNP(npData, deps = "y", group = "g")
    table <- r$table

    # THEN H is corrected for ties, using the 17 complete cases
    #   Reference: NPAR TESTS /K-W in SPSS 31
    testthat::expect_equal(cellValue(table, "y", "chiSq"), 12.263476, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, "y", "df"), 2)
    testthat::expect_equal(cellValue(table, "y", "p"), 0.0021728009, tolerance = 1e-6)
})

testthat::test_that("anovaNP: epsilon squared", {
    # GIVEN y in three groups, with H 12.263476 over 17 cases
    # WHEN the effect size is requested
    r <- jmv::anovaNP(npData, deps = "y", group = "g", es = TRUE)

    # THEN it is H (n + 1) / (n² - 1), which is H / (n - 1)
    testthat::expect_equal(cellValue(r$table, "y", "es"), 12.263476 / 16, tolerance = 1e-6)
})

testthat::test_that("anovaNP: Dunn's pairwise comparisons", {
    # GIVEN y in three groups, with mean ranks 3.3, 8.3 and 13.571429
    # WHEN Dunn's comparisons are requested
    r <- jmv::anovaNP(npData, deps = "y", group = "g", pairsDunn = TRUE)
    table <- r$comparisonsDunn[[1]]$asDF

    # THEN z is the difference in mean ranks over its tie-corrected SE, and
    # the adjusted p is Bonferroni's
    #   Reference: NPTESTS KRUSKAL_WALLIS(COMPARE=PAIRWISE) in SPSS 31
    testthat::expect_equal(table$p1, c("a", "a", "b"))
    testthat::expect_equal(table$p2, c("b", "c", "c"))
    testthat::expect_equal(table$z, c(-1.5694121, -3.4823404, -1.7871817), tolerance = 1e-6)
    testthat::expect_equal(table$p, c(0.11655196, 0.00049705137, 0.073908132), tolerance = 1e-6)
    testthat::expect_equal(table$padj, c(0.34965587, 0.0014911541, 0.22172440), tolerance = 1e-6)
})

testthat::test_that("anovaNP: DSCF pairwise comparisons", {
    # GIVEN y in three groups
    # WHEN the DSCF comparisons are requested
    r <- jmv::anovaNP(npData, deps = "y", group = "g", pairs = TRUE)
    table <- r$comparisons[[1]]$asDF

    # THEN W is each pair's tie-corrected Wilcoxon rank sum, standardised and
    # multiplied by sqrt(2)
    #   a vs b: b's ranks are 5, 8, 10, 6.5 and 9, rank sum 38.5 against
    #   27.5 expected, variance 25 / 12 * (11 - 12 / 90) with two pairs tied
    wab <- sqrt(2) * (38.5 - 27.5) / sqrt(25 / 12 * (11 - 12 / 90))
    testthat::expect_equal(table$p1, c("a", "a", "b"))
    testthat::expect_equal(table$p2, c("b", "c", "c"))
    testthat::expect_equal(table$W[1], wab, tolerance = 1e-6)
    testthat::expect_equal(table$W[2:3], c(4.0262297, 3.3418866), tolerance = 1e-6)
})

testthat::test_that("anovaNP: DSCF p is from the studentized range", {
    # GIVEN y in three groups, with W 3.2694906, 4.0262297 and 3.3418866
    # WHEN the DSCF comparisons are requested
    r <- jmv::anovaNP(npData, deps = "y", group = "g", pairs = TRUE)
    table <- r$comparisons[[1]]$asDF

    # THEN p is the upper tail of the range of 3 standard normals
    #   Reference: ptukey(W, 3, Inf, lower.tail = FALSE) in R 4.5
    testthat::expect_equal(table$p, c(0.054164555, 0.012275824, 0.047598848), tolerance = 1e-6)
})

# Data handling

testthat::test_that("anovaNP: a missing group excludes the case", {
    # GIVEN y with the group of its first case missing
    data <- npData
    data$g[1] <- NA

    # WHEN the test and comparisons are run
    r <- jmv::anovaNP(data, deps = "y", group = "g", pairs = TRUE, pairsDunn = TRUE)

    # THEN they are those without that case
    expected <- jmv::anovaNP(data[-1, ], deps = "y", group = "g", pairs = TRUE, pairsDunn = TRUE)
    testthat::expect_equal(r$table$asDF, expected$table$asDF)
    testthat::expect_equal(r$comparisonsDunn[[1]]$asDF, expected$comparisonsDunn[[1]]$asDF)
    testthat::expect_equal(r$comparisons[[1]]$asDF, expected$comparisons[[1]]$asDF)
})

testthat::test_that("anovaNP: names with spaces, symbols and other scripts", {
    # GIVEN y in three groups, with spaces, symbols and non-Latin letters in
    # the variable and level names
    data <- npData
    names(data) <- c("my scöre~ツ", "the gröup: a+b")
    levels(data[[2]]) <- c("a 月", "b (ш)", "c, ツ")

    # WHEN the test and comparisons are run
    r <- jmv::anovaNP(data, deps = "my scöre~ツ", group = "the gröup: a+b", pairs = TRUE, pairsDunn = TRUE)

    # THEN the results are named after them
    testthat::expect_equal(cellValue(r$table, "my scöre~ツ", "chiSq"), 12.263476, tolerance = 1e-6)
    testthat::expect_equal(r$comparisonsDunn[[1]]$asDF$p2, c("b (ш)", "c, ツ", "c, ツ"))
    testthat::expect_equal(r$comparisonsDunn[[1]]$asDF$z[2], -3.4823404, tolerance = 1e-6)
    testthat::expect_equal(r$comparisons[[1]]$asDF$W[2], 4.0262297, tolerance = 1e-6)
})
