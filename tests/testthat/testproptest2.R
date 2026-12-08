# 22 cases: x has 8 As and 14 Bs, y has 12 zeros, 9 ones and a missing
# value; used throughout this file
propData <- data.frame(
    x = factor(c(rep("A", 8), rep("B", 14))),
    y = c(rep(0, 12), rep(1, 9), NA)
)

# The probabilities of 0 to 22 successes in 22 trials when the proportion is 0.6
probs <- dbinom(0:22, 22, 0.6)

# Statistics

testthat::test_that("propTest2: counts and proportions of each level", {
    # GIVEN x and y, y missing in one case
    # WHEN the test is run
    r <- jmv::propTest2(propData, vars = c("x", "y"))
    table <- r$table$asDF

    # THEN each level has its count, out of the cases with a value
    testthat::expect_equal(table$var, c("x", "x", "y", "y"))
    testthat::expect_equal(table$level, c("A", "B", "0", "1"))
    testthat::expect_equal(table$count, c(8, 14, 12, 9))
    testthat::expect_equal(table$total, c(22, 22, 21, 21))
    testthat::expect_equal(table$prop, c(8 / 22, 14 / 22, 12 / 21, 9 / 21))
})

testthat::test_that("propTest2: exact p against a test value", {
    # GIVEN 8 As in 22
    # WHEN the proportion is tested against 0.6
    r <- jmv::propTest2(propData, vars = "x", testValue = 0.6)

    # THEN p sums the probabilities of the outcomes no likelier than the one
    # observed
    testthat::expect_equal(cellValue(r$table, "x`A", "p"), sum(probs[probs <= probs[8 + 1]]), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$table, "x`B", "p"), sum(probs[probs <= probs[14 + 1]]), tolerance = 1e-6)
})

testthat::test_that("propTest2: Clopper-Pearson confidence interval", {
    # GIVEN 8 As in 22
    # WHEN the 95% and 90% intervals are requested
    r95 <- jmv::propTest2(propData, vars = "x", ci = TRUE)
    r90 <- jmv::propTest2(propData, vars = "x", ci = TRUE, ciWidth = 90)

    # THEN the lower limit is the proportion under which 8 or more is as
    # unlikely as half the remaining width, and the upper that under which
    # 8 or fewer is
    for (r in list(list(r95, 0.025), list(r90, 0.05))) {
        cil <- cellValue(r[[1]]$table, "x`A", "cil")
        ciu <- cellValue(r[[1]]$table, "x`A", "ciu")
        testthat::expect_equal(pbinom(7, 22, cil, lower.tail = FALSE), r[[2]], tolerance = 1e-6)
        testthat::expect_equal(pbinom(8, 22, ciu), r[[2]], tolerance = 1e-6)
    }
})

testthat::test_that("propTest2: one-sided p and interval", {
    # GIVEN 8 As in 22
    # WHEN a proportion above 0.6 is the alternative
    greater <- jmv::propTest2(propData, vars = "x", testValue = 0.6, hypothesis = "greater", ci = TRUE)

    # THEN p is the chance of 8 or more, the interval runs from the limit
    # under which that chance is 5% up to 1, and a note states it
    testthat::expect_equal(cellValue(greater$table, "x`A", "p"), sum(probs[(8:22) + 1]), tolerance = 1e-6)
    testthat::expect_equal(pbinom(7, 22, cellValue(greater$table, "x`A", "cil"), lower.tail = FALSE), 0.05, tolerance = 1e-6)
    testthat::expect_equal(cellValue(greater$table, "x`A", "ciu"), 1)
    testthat::expect_equal(greater$table$notes$hyp$note, "Hₐ is proportion > 0.6")

    # AND WHEN a proportion below 0.6 is the alternative
    less <- jmv::propTest2(propData, vars = "x", testValue = 0.6, hypothesis = "less", ci = TRUE)

    # THEN p is the chance of 8 or fewer, and the interval runs from 0
    testthat::expect_equal(cellValue(less$table, "x`A", "p"), sum(probs[(0:8) + 1]), tolerance = 1e-6)
    testthat::expect_equal(cellValue(less$table, "x`A", "cil"), 0)
    testthat::expect_equal(pbinom(8, 22, cellValue(less$table, "x`A", "ciu")), 0.05, tolerance = 1e-6)
    testthat::expect_equal(less$table$notes$hyp$note, "Hₐ is proportion < 0.6")
})

# The marginal likelihood of k in n under a beta(a, b) prior on the
# proportion, restricted to between lower and upper
marginal <- function(k, n, a, b, lower = 0, upper = 1) {
    mass <- pbeta(upper, a, b) - pbeta(lower, a, b)
    integrate(function(p) dbinom(k, n, p) * dbeta(p, a, b), lower, upper, rel.tol = 1e-10)$value / mass
}

testthat::test_that("propTest2: Bayes factor", {
    # GIVEN 8 As in 22
    # WHEN the Bayes factor against 0.6 is requested, with a uniform and a
    # beta(2, 3) prior
    uniform <- jmv::propTest2(propData, vars = "x", testValue = 0.6, bf = TRUE)
    beta23 <- jmv::propTest2(propData, vars = "x", testValue = 0.6, bf = TRUE, priorA = 2, priorB = 3)

    # THEN it is the marginal likelihood of the data over that at 0.6
    testthat::expect_equal(cellValue(uniform$table, "x`A", "bf"), marginal(8, 22, 1, 1) / dbinom(8, 22, 0.6), tolerance = 1e-6)
    testthat::expect_equal(cellValue(beta23$table, "x`A", "bf"), marginal(8, 22, 2, 3) / dbinom(8, 22, 0.6), tolerance = 1e-6)
})

testthat::test_that("propTest2: one-sided Bayes factor and credible interval", {
    # GIVEN 8 As in 22
    # WHEN a proportion below 0.6 is the alternative
    r <- jmv::propTest2(propData, vars = "x", testValue = 0.6, hypothesis = "less", bf = TRUE, ciBayes = TRUE)

    # THEN the prior is restricted to below 0.6
    bf <- marginal(8, 22, 1, 1, upper = 0.6) / dbinom(8, 22, 0.6)
    testthat::expect_equal(cellValue(r$table, "x`A", "bf"), bf, tolerance = 1e-6)

    # AND so is the beta(9, 15) posterior, the interval holding its middle 95%
    below <- pbeta(0.6, 9, 15)
    testthat::expect_equal(pbeta(cellValue(r$table, "x`A", "cilBayes"), 9, 15) / below, 0.025, tolerance = 1e-6)
    testthat::expect_equal(pbeta(cellValue(r$table, "x`A", "ciuBayes"), 9, 15) / below, 0.975, tolerance = 1e-6)

    # AND WHEN a proportion above 0.6 is the alternative
    r <- jmv::propTest2(propData, vars = "x", testValue = 0.6, hypothesis = "greater", bf = TRUE, ciBayes = TRUE)

    # THEN both are restricted to above it
    bf <- marginal(8, 22, 1, 1, lower = 0.6) / dbinom(8, 22, 0.6)
    testthat::expect_equal(cellValue(r$table, "x`A", "bf"), bf, tolerance = 1e-6)
    above <- pbeta(0.6, 9, 15, lower.tail = FALSE)
    testthat::expect_equal(pbeta(cellValue(r$table, "x`A", "cilBayes"), 9, 15, lower.tail = FALSE) / above, 0.975, tolerance = 1e-6)
    testthat::expect_equal(pbeta(cellValue(r$table, "x`A", "ciuBayes"), 9, 15, lower.tail = FALSE) / above, 0.025, tolerance = 1e-6)
})

testthat::test_that("propTest2: the credible interval has its own width", {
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


# Data handling

testthat::test_that("propTest2: counts as the data", {
    # GIVEN the counts of x's two levels, 8 and 14
    data <- data.frame(x = c(8, 14))

    # WHEN the counts are tested
    r <- jmv::propTest2(data, vars = "x", areCounts = TRUE, testValue = 0.6, ci = TRUE, bf = TRUE)

    # THEN the levels are numbered, with the results of the raw data
    expected <- jmv::propTest2(propData, vars = "x", testValue = 0.6, ci = TRUE, bf = TRUE)$table$asDF
    expected$level <- c("1", "2")
    testthat::expect_equal(r$table$asDF, expected, ignore_attr = TRUE)
})

testthat::test_that("propTest2: names with spaces, symbols and other scripts", {
    # GIVEN x and y, with spaces, symbols and non-Latin letters in their names
    data <- propData
    names(data) <- c("my scöre~ツ", "y^2 * ш")
    levels(data[[1]]) <- c("ä 1", "月 (2)")

    # WHEN the test is run
    r <- jmv::propTest2(data, vars = names(data), testValue = 0.6, ci = TRUE)

    # THEN the rows are named after them, with the values of plain names
    table <- r$table$asDF
    testthat::expect_equal(table$var, rep(names(data), each = 2))
    testthat::expect_equal(table$level, c("ä 1", "月 (2)", "0", "1"))
    expected <- jmv::propTest2(propData, vars = c("x", "y"), testValue = 0.6, ci = TRUE)$table$asDF
    testthat::expect_equal(table[c("count", "total", "p", "cil", "ciu")], expected[c("count", "total", "p", "cil", "ciu")], ignore_attr = TRUE)
})

# Rejections

testthat::test_that("propTest2: rejects a test value outside 0 to 1", {
    # GIVEN a binary variable
    data <- data.frame(x = factor(c(rep("a", 7), rep("b", 3))))

    # WHEN using a test value that is not a proportion
    # THEN the option is rejected instead of failing inside binom.test()
    testthat::expect_error(
        jmv::propTest2(data, vars="x", testValue=2),
        "testValue must be between 0 and 1"
    )
})

testthat::test_that("propTest2: rejects a variable with no data", {
    # GIVEN a variable whose values are all missing
    data <- data.frame(x = factor(c(NA, NA, NA), levels = c("a", "b")))

    # WHEN the test is run
    # THEN it is rejected
    testthat::expect_error(jmv::propTest2(data, vars = "x"), "Variable 'x' contains no data", fixed = TRUE)
})

# Plots

testthat::test_that("propTest2: posterior plots", {
    # GIVEN x
    # WHEN the posterior plots are requested
    r <- jmv::propTest2(propData, vars = "x", testValue = 0.6, postPlots = TRUE)

    # THEN one per level renders
    expectRenders(r$postPlots$get("x")$get("A"))
})
