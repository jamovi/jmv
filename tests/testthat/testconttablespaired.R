testthat::context('conttablespaired')

testthat::test_that('All options in the contTablesPaired work (sunny)', {
    dat <- data.frame(
        `1st survey` = c('Approve', 'Approve', 'Disapprove', 'Disapprove'),
        `2nd survey` = c('Approve', 'Disapprove', 'Approve', 'Disapprove'),
        `Counts` = c(794, 150, 86, 570),
        check.names=FALSE
    )

    r <- jmv::contTablesPaired(
        dat,
        rows = '1st survey',
        cols = '2nd survey',
        counts = 'Counts',
        chiSqCorr = TRUE,
        exact = TRUE,
        pcRow = TRUE,
        pcCol = TRUE
    )

    # Test the contingency tables table
    contTable <- r$freqs$asDF
    testthat::expect_equal(c('Approve', 'Disapprove', 'Total'), contTable[['1st survey']])
    testthat::expect_equal(c('Count', 'Count', 'Count'), contTable[['type[count]']])
    testthat::expect_equal(
        c('% within row', '% within row', '% within row'), contTable[['type[pcRow]']]
    )
    testthat::expect_equal(
        c('% within column', '% within column', '% within column'), contTable[['type[pcCol]']]
    )
    testthat::expect_equal(c(794, 86, 880), contTable[['1[count]']])
    testthat::expect_equal(c(0.841, 0.131, 0.55), contTable[['1[pcRow]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.902, 0.098, 1), contTable[['1[pcCol]']], tolerance = 1e-3)
    testthat::expect_equal(c(150, 570, 720), contTable[['2[count]']])
    testthat::expect_equal(c(0.159, 0.869, 0.45), contTable[['2[pcRow]']], tolerance = 1e-3)
    testthat::expect_equal(c(0.208, 0.792, 1), contTable[['2[pcCol]']], tolerance = 1e-3)
    testthat::expect_equal(c(944, 656, 1600), contTable[['.total[count]']])


    # Test the McNemar test table
    testTable <- r$test$asDF
    testthat::expect_equal(17.356, testTable[['value[mcn]']], tolerance = 1e-3)
    testthat::expect_equal(1, testTable[['df[mcn]']])
    testthat::expect_equal(0, testTable[['p[mcn]']], tolerance = 1e-3)
    testthat::expect_equal(16.818, testTable[['value[cor]']], tolerance = 1e-3)
    testthat::expect_equal(1, testTable[['df[cor]']])
    testthat::expect_equal(0, testTable[['p[cor]']], tolerance = 1e-3)
    testthat::expect_equal(0.556, testTable[['value[exa]']], tolerance = 1e-3)
    testthat::expect_equal(0, testTable[['p[exa]']], tolerance = 1e-3)
    testthat::expect_equal(1600, testTable[['value[n]']])
})

testthat::test_that("McNemar footnote asks for a square table", {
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

testthat::test_that("exact log odds ratio footnote names the exact test", {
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
