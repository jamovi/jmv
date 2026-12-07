# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('anovanp')

testthat::test_that('All options in the anovaNP work (sunny)', {
    factor <- as.factor(c(rep(c("a", "b", "c"), each=6)))
    dep <-  c(0,4,19,5,9,15,1,4,19,10,13,7,5,12,2,23,6,13)

    data <- data.frame(f = factor, dep = dep)

    r <- jmv::anovaNP(data, deps='dep', group='f', es=TRUE, pairs=TRUE)

    # Test anova table
    main <- r$table$asDF
    testthat::expect_equal(0.167, main$chiSq, tolerance = 1e-3)
    testthat::expect_equal(2, main$df, tolerance = 1e-3)
    testthat::expect_equal(0.920, main$p, tolerance = 1e-3)
    testthat::expect_equal(0.0098, main$es, tolerance = 1e-4)

    # Test comparisons table
    comp <- r$comparisons[[1]]$asDF
    testthat::expect_equal(c(0.227, 0.567, 0.340), comp$W, tolerance = 1e-3)
    testthat::expect_equal(c(0.986, 0.915, 0.969), comp$p, tolerance = 1e-3)
})

testthat::test_that('Dunn test in the anovaNP works (sunny)', {
    factor <- as.factor(c(rep(c("a", "b", "c"), each=6)))
    dep <-  c(0,4,19,5,9,15,1,4,19,10,13,7,5,12,2,23,6,13)

    data <- data.frame(f = factor, dep = dep)

    r <- jmv::anovaNP(data, deps='dep', group='f', pairsDunn=TRUE)

    # Dunn's Test comparisonsDunn table
    comp <- r$comparisonsDunn[[1]]$asDF
    testthat::expect_equal(c(-0.163, -0.406, -0.244), comp$z, tolerance = 1e-3)
    testthat::expect_equal(c(0.871, 0.684, 0.807), comp$p, tolerance = 1e-3)
    testthat::expect_equal(c(1.000, 1.000, 1.000), comp$padj, tolerance = 1e-3)
})

testthat::test_that('Dunn test in the anovaNP works (rainy)', {
    factor_rainy <- as.factor(c(rep(c("x", "y", "z"), each=6)))
    dep_rainy <- c(7, 12, NA, 8, 3, 15, 20, 18, 16, NA, 22, 19, 5, 9, 14, 11, 8, NA)

    data_rainy <- data.frame(f = factor_rainy, dep = dep_rainy)
    r <- jmv::anovaNP(data_rainy, deps='dep', group='f', es=TRUE, pairsDunn=TRUE)

    # Test anova table
    main <- r$table$asDF
    testthat::expect_equal(9.41, main$chiSq, tolerance = 1e-3)
    testthat::expect_equal(2, main$df, tolerance = 1e-3)
    testthat::expect_equal(0.009, main$p, tolerance = 1e-3)
    testthat::expect_equal(0.672, main$es, tolerance = 3e-4)
    
    # Dunn's Test comparisonsDunn table
    comp <- r$comparisonsDunn[[1]]$asDF
    testthat::expect_equal(c(-2.725, -0.142, 2.583), comp$z, tolerance = 1e-3)
    testthat::expect_equal(c(0.006, 0.887, 0.010), comp$p, tolerance = 1e-3)
    testthat::expect_equal(c(0.019, 1.000, 0.029), comp$padj, tolerance = 1e-3)
})

testthat::test_that('Dunn test excludes rows with a missing group value', {
    # GIVEN data in which one row has a missing group value
    factor <- as.factor(c(rep(c("a", "b", "c"), each=6)))
    dep <-  c(0,4,19,5,9,15,1,4,19,10,13,7,5,12,2,23,6,13)

    data <- data.frame(f = factor, dep = dep)
    data$f[1] <- NA

    # WHEN the Dunn test is run
    r <- jmv::anovaNP(data, deps='dep', group='f', pairsDunn=TRUE)
    comp <- r$comparisonsDunn[[1]]$asDF

    # THEN it gives the same results as removing that row beforehand
    expected <- jmv::anovaNP(na.omit(data), deps='dep', group='f', pairsDunn=TRUE)
    expComp <- expected$comparisonsDunn[[1]]$asDF

    testthat::expect_equal(expComp$z, comp$z, tolerance = 1e-3)
    testthat::expect_equal(expComp$p, comp$p, tolerance = 1e-3)
    testthat::expect_equal(expComp$padj, comp$padj, tolerance = 1e-3)
})

# Three groups of unequal size, with ties within and across groups, and b
# missing one value, used by the tests below:
#   a: 2.1, 3.5, 3.5, 5.0, 1.2
#   b: 4.4, 6.0, 7.2, 5.0, missing, 6.6
#   c: 8.1, 9.0, 7.2, 10.5, 6.0, 11.3, 8.8
npData <- data.frame(
    y = c(2.1, 3.5, 3.5, 5.0, 1.2, 4.4, 6.0, 7.2, 5.0, NA, 6.6, 8.1, 9.0, 7.2, 10.5, 6.0, 11.3, 8.8),
    g = factor(rep(c("a", "b", "c"), c(5, 6, 7)))
)

testthat::test_that("anovaNP: DSCF p is from the studentized range", {
    # GIVEN y in three groups, with W 3.2694906, 4.0262297 and 3.3418866
    # WHEN the DSCF comparisons are requested
    r <- jmv::anovaNP(npData, deps = "y", group = "g", pairs = TRUE)
    table <- r$comparisons[[1]]$asDF

    # THEN p is the upper tail of the range of 3 standard normals
    #   Reference: ptukey(W, 3, Inf, lower.tail = FALSE) in R 4.5
    testthat::expect_equal(table$p, c(0.054164555, 0.012275824, 0.047598848), tolerance = 1e-6)
})
