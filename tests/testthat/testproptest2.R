testthat::context('proptest2')

testthat::test_that('All options in the propTest2 work (sunny)', {
    df <- data.frame(
        `x 1` = c(rep("A", 8), rep("B", 14)),
        `x 2` = c(rep(0, 12), rep(1, 10)),
        check.names = FALSE
    )

    r <- jmv::propTest2(
        df,
        vars = c("x 1", "x 2"),
        testValue = 0.6,
        ci = TRUE,
        bf = TRUE,
        ciBayes = TRUE
    )

    # Test main table
    mainTable <- r$table$asDF
    testthat::expect_equal(c('x 1', 'x 1', 'x 2', 'x 2'), mainTable[['var']])
    testthat::expect_equal(c('A', 'B', '0', '1'), mainTable[['level']])
    testthat::expect_equal(c(8, 14, 12, 10), mainTable[['count']])
    testthat::expect_equal(c(22, 22, 22, 22), mainTable[['total']])
    testthat::expect_equal(c(0.364, 0.636, 0.545, 0.455), mainTable[['prop']], tolerance = 1e-3)
    testthat::expect_equal(c(0.029, 0.83, 0.665, 0.193), mainTable[['p']], tolerance = 1e-3)
    testthat::expect_equal(c(0.172, 0.407, 0.322, 0.244), mainTable[['cil']], tolerance = 1e-3)
    testthat::expect_equal(c(0.593, 0.828, 0.756, 0.678), mainTable[['ciu']], tolerance = 1e-3)
    testthat::expect_equal(c(3.016, 0.265, 0.295, 0.663), mainTable[['bf']], tolerance = 1e-3)
    testthat::expect_equal(c(0.197, 0.427, 0.345, 0.268), mainTable[['cilBayes']], tolerance = 1e-3)
    testthat::expect_equal(c(0.573, 0.803, 0.732, 0.655), mainTable[['ciuBayes']], tolerance = 1e-3)
})

testthat::test_that('All options in the propTest2 work with counts', {
    df <- data.frame(
        `x 1` = c(8, 14),
        `x 2` = c(12, 10),
        check.names = FALSE
    )

    r <- jmv::propTest2(
        df,
        vars = c("x 1", "x 2"),
        areCounts = TRUE,
        testValue = 0.6,
        ci = TRUE,
        bf = TRUE,
        ciBayes = TRUE
    )

    # Test main table
    mainTable <- r$table$asDF
    testthat::expect_equal(c('x 1', 'x 1', 'x 2', 'x 2'), mainTable[['var']])
    testthat::expect_equal(c('1', '2', '1', '2'), mainTable[['level']])
    testthat::expect_equal(c(8, 14, 12, 10), mainTable[['count']])
    testthat::expect_equal(c(22, 22, 22, 22), mainTable[['total']])
    testthat::expect_equal(c(0.364, 0.636, 0.545, 0.455), mainTable[['prop']], tolerance = 1e-3)
    testthat::expect_equal(c(0.029, 0.83, 0.665, 0.193), mainTable[['p']], tolerance = 1e-3)
    testthat::expect_equal(c(0.172, 0.407, 0.322, 0.244), mainTable[['cil']], tolerance = 1e-3)
    testthat::expect_equal(c(0.593, 0.828, 0.756, 0.678), mainTable[['ciu']], tolerance = 1e-3)
    testthat::expect_equal(c(3.016, 0.265, 0.295, 0.663), mainTable[['bf']], tolerance = 1e-3)
    testthat::expect_equal(c(0.197, 0.427, 0.345, 0.268), mainTable[['cilBayes']], tolerance = 1e-3)
    testthat::expect_equal(c(0.573, 0.803, 0.732, 0.655), mainTable[['ciuBayes']], tolerance = 1e-3)
})

testthat::test_that("credible interval uses the Bayesian CI width", {
    # GIVEN 7 successes out of 10, so with a uniform prior the posterior is Beta(8, 4)
    data <- data.frame(x = factor(c(rep("a", 7), rep("b", 3))))

    # WHEN requesting an 80% credible interval alongside a 95% confidence interval
    results <- jmv::propTest2(
        data, vars="x", ciBayes=TRUE, ciBayesWidth=80, ci=TRUE, ciWidth=95
    )

    # THEN the credible limits are the 10% and 90% quantiles of Beta(8, 4)
    table <- results$table$asDF
    testthat::expect_equal(table[['cilBayes']][1], qbeta(0.1, 8, 4), tolerance = 1e-6)
    testthat::expect_equal(table[['ciuBayes']][1], qbeta(0.9, 8, 4), tolerance = 1e-6)
})

testthat::test_that("test value outside 0-1 is rejected with a clear message", {
    # GIVEN a binary variable
    data <- data.frame(x = factor(c(rep("a", 7), rep("b", 3))))

    # WHEN using a test value that is not a proportion
    # THEN the option is rejected instead of failing inside binom.test()
    testthat::expect_error(
        jmv::propTest2(data, vars="x", testValue=2),
        "testValue must be between 0 and 1"
    )
})
