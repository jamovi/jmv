# A 2 x 3 table of counts, N = 116, used throughout this file:
#          t1  t2  t3
#    g1    12  25  18
#    g2    30  22   9
llData <- data.frame(
    a = factor(c("g1", "g1", "g1", "g2", "g2", "g2")),
    b = factor(c("t1", "t2", "t3", "t1", "t2", "t3")),
    n = c(12, 25, 18, 30, 22, 9)
)

# n on a and b (references g1 and t1), in one block
runMain <- function(...) {
    jmv::logLinear(
        llData, factors = c("a", "b"), counts = "n", blocks = list(list("a", "b")),
        refLevels = list(list(var = "a", ref = "g1"), list(var = "b", ref = "t1")),
        ...
    )
}

# Statistics

testthat::test_that("logLinear: coefficients, their se, z and p", {
    # GIVEN the counts on a and b
    # WHEN the model is run
    r <- runMain()
    coef <- r$models[[1]]$coef$asDF

    # THEN the coefficients are those of a Poisson GLM, z being the root of
    # SPSS's Wald χ²
    #   Reference: GENLIN n WITH a2 b2 b3 /MODEL DISTRIBUTION=POISSON in SPSS 31
    testthat::expect_equal(coef$term, c("Intercept", "a:", "g2 – g1", "b:", "t2 – t1", "t3 – t1"))
    testthat::expect_equal(coef$est[c(1, 3, 5, 6)], c(2.9914126, 0.1035407, 0.1124780, -0.4418328), tolerance = 1e-6)
    testthat::expect_equal(coef$se[c(1, 3, 5, 6)], c(0.1826764, 0.1859442, 0.2123349, 0.2466710), tolerance = 1e-5)
    testthat::expect_equal(coef$z[6], -sqrt(3.2083355), tolerance = 1e-5)
    testthat::expect_equal(coef$p[c(3, 5, 6)], c(0.57763863, 0.59630631, 0.07326398), tolerance = 1e-5)
})

testthat::test_that("logLinear: CIs of the coefficients at 95% and 90%", {
    # GIVEN the counts on a and b
    # WHEN the CIs are requested at 95% and 90%
    r95 <- runMain(ci = TRUE)
    r90 <- runMain(ci = TRUE, ciWidth = 90)
    c95 <- r95$models[[1]]$coef$asDF
    c90 <- r90$models[[1]]$coef$asDF

    # THEN they are Wald intervals
    #   Reference: GENLIN /CRITERIA CILEVEL=95 and 90 CITYPE=WALD in SPSS 31
    testthat::expect_equal(c95$lower[6], -0.92529894, tolerance = 1e-5)
    testthat::expect_equal(c95$upper[6], 0.04163344, tolerance = 1e-4)
    testthat::expect_equal(c90$lower[6], -0.84757037, tolerance = 1e-5)
    testthat::expect_equal(c90$upper[6], -0.03609513, tolerance = 1e-4)
})

testthat::test_that("logLinear: rate ratios and their CIs", {
    # GIVEN the counts on a and b
    # WHEN the rate ratios are requested with CIs at 95% and 90%
    r95 <- runMain(RR = TRUE, ciRR = TRUE)
    r90 <- runMain(RR = TRUE, ciRR = TRUE, ciWidthRR = 90)
    c95 <- r95$models[[1]]$coef$asDF
    c90 <- r90$models[[1]]$coef$asDF

    # THEN they are SPSS's Exp(B): t3 has 9/14 the count of t1
    #   Reference: GENLIN /PRINT SOLUTION (EXPONENTIATED) in SPSS 31
    testthat::expect_equal(c95$rate[c(3, 5, 6)], c(1.1090909, 1.1190476, 0.6428571), tolerance = 1e-6)
    testthat::expect_equal(c95$rateLower[6], 0.3964129, tolerance = 1e-5)
    testthat::expect_equal(c95$rateUpper[6], 1.0425123, tolerance = 1e-5)
    testthat::expect_equal(c90$rateLower[6], 0.4284547, tolerance = 1e-5)
    testthat::expect_equal(c90$rateUpper[6], 0.9645485, tolerance = 1e-5)
})

testthat::test_that("logLinear: deviance, AIC and BIC", {
    # GIVEN the counts on a and b
    # WHEN AIC and BIC are requested
    r <- runMain(bic = TRUE)
    table <- r$modelFit

    # THEN they are the Poisson GLM's, with the 6 cells as the observations
    #   Reference: GENLIN /PRINT FIT in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "dev"), 10.909037, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "aic"), 47.281369, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "bic"), 46.448407, tolerance = 1e-6)
})

testthat::test_that("logLinear: Cox & Snell's R²", {
    # GIVEN the counts on a and b
    # WHEN Cox & Snell's R² is requested
    r <- runMain(pseudoR2 = "r2cs")

    # THEN it is 1 - exp(-LR / n), with the model's likelihood ratio χ²,
    # 6.208923 (SPSS 31's omnibus test), over the 6 cells
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2cs"), 1 - exp(-6.2089233 / 6), tolerance = 1e-6)
})

testthat::test_that("logLinear: McFadden's and Nagelkerke's R² use the log likelihoods", {
    # GIVEN the counts on a and b, with log likelihoods -19.640685 for the
    # model and -22.745146 for the intercept-only model
    # WHEN McFadden's and Nagelkerke's R² are requested
    r <- runMain(pseudoR2 = c("r2mf", "r2n"))

    # THEN McFadden's is 1 - LL / LL0, and Nagelkerke's divides Cox &
    # Snell's by its maximum, 1 - exp(2 LL0 / n), over the 6 cells
    #   Reference: GENLIN /PRINT FIT in SPSS 31 (log likelihoods)
    ll <- -19.640685
    ll0 <- -22.745146
    cs <- 1 - exp(2 * (ll0 - ll) / 6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2mf"), 1 - ll / ll0, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2n"), cs / (1 - exp(2 * ll0 / 6)), tolerance = 1e-6)
})

testthat::test_that("logLinear: overall model test", {
    # GIVEN the counts on a and b
    # WHEN the overall model test is requested
    r <- runMain(modelTest = TRUE)
    table <- r$modelFit

    # THEN it is the likelihood ratio test against the intercept-only model
    #   Reference: GENLIN omnibus test in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "chi"), 6.2089233, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df"), 3)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.10187646, tolerance = 1e-6)
})

testthat::test_that("logLinear: likelihood ratio test of each term", {
    # GIVEN the counts on a and b
    # WHEN the omnibus tests are requested
    r <- runMain(omni = TRUE)
    table <- r$models[[1]]$lrt$asDF

    # THEN each term is tested by dropping it
    #   a: G² of the row totals 55 and 61 against 58 each
    #   b: G² of the column totals 42, 47 and 27 against 116 / 3 each
    g2 <- function(o) 2 * sum(o * log(o / mean(o)))
    testthat::expect_equal(table$term, c("a", "b"))
    testthat::expect_equal(table$chi, c(g2(c(55, 61)), g2(c(42, 47, 27))), tolerance = 1e-6)
    testthat::expect_equal(table$df, c(1, 2))
})

testthat::test_that("logLinear: blocks and their comparison", {
    # GIVEN the counts on a and b, then with their interaction
    # WHEN the two blocks are run
    r <- jmv::logLinear(
        llData, factors = c("a", "b"), counts = "n",
        blocks = list(list("a", "b"), list(c("a", "b"))),
        refLevels = list(list(var = "a", ref = "g1"), list(var = "b", ref = "t1"))
    )

    # THEN the second model is saturated, and the comparison is the first
    # model's deviance, 10.909037, on 2 df
    #   Reference: GENLIN /PRINT FIT in SPSS 31
    testthat::expect_equal(r$modelFit$asDF$dev, c(10.909037, 0), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "chi"), 10.909037, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df"), 2)
})

testthat::test_that("logLinear: marginal means", {
    # GIVEN the counts on a and b
    # WHEN the marginal means of b are requested
    r <- runMain(emMeans = list("b"), emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable$asDF

    # THEN they are the counts at the average of g1 and g2 on the log scale:
    # exp(intercept + g2 / 2 + b)
    lp <- 2.9914126 + 0.1035407 / 2 + c(0, 0.1124780, -0.4418328)
    testthat::expect_equal(table$b, c("t1", "t2", "t3"))
    testthat::expect_equal(table$counts, exp(lp), tolerance = 1e-6)
})

testthat::test_that("logLinear: one row per case gives the same model as counts", {
    # GIVEN the 116 cases as one row each
    data <- llData[rep(1:6, llData$n), c("a", "b")]

    # WHEN the model is run without counts
    r <- jmv::logLinear(
        data, factors = c("a", "b"), blocks = list(list("a", "b")),
        refLevels = list(list(var = "a", ref = "g1"), list(var = "b", ref = "t1"))
    )

    # THEN the coefficients and deviance are those of the counts
    testthat::expect_equal(r$models[[1]]$coef$asDF$est[c(1, 3, 5, 6)], c(2.9914126, 0.1035407, 0.1124780, -0.4418328), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "dev"), 10.909037, tolerance = 1e-6)
})

# Output shape

testthat::test_that("logLinear: reference levels default to the first level", {
    params <- list(
        list(refLevels = list(list(var = "a", ref = "x"), list(var = "b", ref = "X")), info = "Non-existing reference levels"),
        list(refLevels = NULL, info = "No reference levels"),
        list(refLevels = list(list(var = "wrong_factor", ref = "A")), info = "Wrong variable name")
    )
    for (param in params) {
        # GIVEN reference levels that don't exist, or none
        # WHEN the model is run
        r <- jmv::logLinear(llData, factors = c("a", "b"), counts = "n", blocks = list(list("a", "b")), refLevels = param$refLevels)

        # THEN the first levels, g1 and t1, are the references
        testthat::expect_equal(r$models[[1]]$coef$asDF$term[c(3, 5)], c("g2 – g1", "t2 – t1"), info = param$info)

        # AND a notice says so
        testthat::expect_match(r[[1]]$content, "reference level was not found", info = param$info)
    }
})

testthat::test_that("logLinear: names with spaces, symbols and other scripts", {
    # GIVEN the counts on a and b, with spaces, symbols and non-Latin letters
    # in the variable and level names
    data <- llData
    names(data) <- c("the gröup: a+b", "y^2 * ш", "n ツ")
    levels(data[[1]]) <- c("g1 月", "g2 (ш)")
    levels(data[[2]]) <- c("t1 'ш'", "t2, 月", "t3~")

    # WHEN the model is run with the interaction and marginal means
    r <- jmv::logLinear(
        data, factors = c("the gröup: a+b", "y^2 * ш"), counts = "n ツ",
        blocks = list(list("the gröup: a+b", "y^2 * ш")),
        refLevels = list(list(var = "the gröup: a+b", ref = "g1 月"), list(var = "y^2 * ш", ref = "t1 'ш'")),
        emMeans = list("y^2 * ш"), emmTables = TRUE
    )
    coef <- r$models[[1]]$coef$asDF

    # THEN the terms are named after the variables and levels
    testthat::expect_equal(coef$term[c(2, 3, 6)], c("the gröup: a+b:", "g2 (ш) – g1 月", "t3~ – t1 'ш'"))

    # AND the estimates are those with plain names
    testthat::expect_equal(coef$est[c(1, 3, 5, 6)], c(2.9914126, 0.1035407, 0.1124780, -0.4418328), tolerance = 1e-6)
    testthat::expect_equal(nrow(r$models[[1]]$emm[[1]]$emmTable$asDF), 3)
})

# Rejections

testthat::test_that("logLinear: rejects a factor with one level", {
    # GIVEN a factor that is "a" in every case
    data <- data.frame(x = factor(rep("a", 7)))

    # WHEN the model is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::logLinear(data, factors = "x", blocks = list(list("x"))),
        "Factors must have at least two levels"
    )
})

testthat::test_that("logLinear: rejects data with only missing values", {
    # GIVEN a factor with only missing values
    data <- data.frame(x = factor(rep(NA, 7)))

    # WHEN the model is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::logLinear(data, factors = "x", blocks = list(list("x"))),
        "The dataset contains 0 rows"
    )
})

# Shared code

testthat::test_that("logLinear: the user's contrasts option is restored", {
    # GIVEN a session that uses Helmert contrasts for unordered factors
    userContrasts <- c(unordered="contr.helmert", ordered="contr.poly")
    old <- options(contrasts=userContrasts)
    on.exit(options(old))
    data <- data.frame(
        r = factor(c("a", "a", "b", "b")),
        c = factor(c("x", "y", "x", "y")),
        n = c(10, 4, 5, 7)
    )

    # WHEN running the analysis, which fits its models with treatment contrasts
    jmv::logLinear(data, factors=c("r", "c"), counts="n", blocks=list(list("r", "c")))

    # THEN the session's contrasts are unchanged afterwards
    testthat::expect_equal(getOption("contrasts"), userContrasts)
})

testthat::test_that("logLinear: doesn't depend on or change the global contrasts option", {
    # GIVEN counts for a 2 x 3 table
    df <- data.frame(
        a = factor(rep(c("p", "q"), 3)),
        b = factor(rep(c("x", "y", "z"), each=2)),
        n = c(10, 4, 6, 8, 3, 12)
    )
    run <- function() jmv::logLinear(data=df, factors=c("a", "b"), counts="n", blocks=list(list("a", "b")))$models[[1]]$coef$asDF

    # WHEN it runs with the default and with sum-to-zero global contrasts
    default <- run()
    old <- options(contrasts=c("contr.sum", "contr.poly"))
    on.exit(options(old))
    sum <- run()

    # THEN the coefficients are the same, and the option is left as it was
    testthat::expect_equal(sum, default)
    testthat::expect_equal(getOption("contrasts"), c("contr.sum", "contr.poly"))
})
