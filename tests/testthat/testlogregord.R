# Thirty cases, 9 a, 11 b and 10 c (in that order), with a covariate that
# rises from a to c and a factor with 13 p and 17 q, used throughout this
# file
ordData <- data.frame(
    y = factor(rep(c("a", "b", "c"), c(9, 11, 10))),
    x = c(1.2, 2.5, 3.1, 1.8, 4.0, 2.2, 3.6, 2.9, 1.5,
          4.4, 3.3, 2.0, 5.1, 2.7, 3.9, 4.6, 3.0, 1.9, 4.8, 3.4,
          5.2, 3.8, 6.1, 2.8, 4.9, 5.5, 3.5, 6.4, 4.1, 5.8),
    f = factor(c("p", "q", "p", "p", "q", "p", "q", "q", "p",
                 "q", "q", "p", "q", "p", "q", "q", "p", "q", "p", "q",
                 "p", "q", "q", "p", "q", "p", "q", "q", "p", "q"))
)

# y on x and f (reference p), in one block
runFull <- function(data = ordData, ...) {
    jmv::logRegOrd(
        data, dep = "y", covs = "x", factors = "f", blocks = list(list("x", "f")),
        refLevels = list(list(var = "f", ref = "p")),
        ...
    )
}

# Statistics

testthat::test_that("logRegOrd: coefficients, their se, z and p", {
    # GIVEN y on x and f
    # WHEN the regression is run
    r <- runFull()
    coef <- r$models[[1]]$coef$asDF

    # THEN the estimates are SPSS's, and the SEs come from the observed
    # information, as in the ordinal package (SPSS uses the expected
    # information, giving 0.394036 and 0.844727)
    #   Reference: PLUM y WITH x fq in SPSS 31 (estimates);
    #   ordinal::clm() in ordinal 2026.7.26 (SE, z, p)
    testthat::expect_equal(coef$term, c("x", "f:", "q – p"))
    testthat::expect_equal(coef$est[c(1, 3)], c(1.3262187, -0.7547929), tolerance = 1e-5)
    testthat::expect_equal(coef$se[c(1, 3)], c(0.3886873, 0.8506512), tolerance = 1e-5)
    testthat::expect_equal(coef$z[c(1, 3)], c(3.4120453, -0.8873119), tolerance = 1e-5)
    testthat::expect_equal(coef$p[c(1, 3)], c(0.00064477, 0.37491102), tolerance = 1e-4)
})

testthat::test_that("logRegOrd: thresholds", {
    # GIVEN y on x and f
    # WHEN the thresholds are requested with odds
    r <- runFull(thres = TRUE, OR = TRUE)
    table <- r$models[[1]]$thres$asDF

    # THEN they are SPSS's, with their exponents as odds
    #   Reference: PLUM in SPSS 31 (estimates); ordinal::clm() in ordinal
    #   2026.7.26 (SE)
    testthat::expect_equal(table$term, c("a | b", "b | c"))
    testthat::expect_equal(table$est, c(3.0857162, 5.5005836), tolerance = 1e-5)
    testthat::expect_equal(table$se, c(1.2084439, 1.5160985), tolerance = 1e-5)
    testthat::expect_equal(table$odds, exp(c(3.0857162, 5.5005836)), tolerance = 1e-5)
})

testthat::test_that("logRegOrd: profile likelihood CIs at 95% and 90%", {
    # GIVEN y on x and f
    # WHEN the CIs are requested at 95% and 90%
    r95 <- runFull(ci = TRUE, OR = TRUE, ciOR = TRUE)
    r90 <- runFull(ci = TRUE, ciWidth = 90, OR = TRUE, ciOR = TRUE, ciWidthOR = 90)
    c95 <- r95$models[[1]]$coef$asDF
    c90 <- r90$models[[1]]$coef$asDF

    # THEN they are profile likelihood intervals, not Wald intervals, and the
    # odds ratios' CIs are their exponents
    #   Reference: confint(clm(), type = "profile") in ordinal 2026.7.26
    testthat::expect_equal(c95$lower[c(1, 3)], c(0.6378635, -2.5407757), tolerance = 1e-3)
    testthat::expect_equal(c95$upper[c(1, 3)], c(2.1909420, 0.8532705), tolerance = 1e-3)
    testthat::expect_equal(c90$lower[1], 0.740227, tolerance = 1e-3)
    testthat::expect_equal(c90$upper[1], 2.0363845, tolerance = 1e-3)
    testthat::expect_equal(c95$odds[1], exp(1.3262187), tolerance = 1e-5)
    testthat::expect_equal(c95$oddsLower[1], exp(c95$lower[1]))
    testthat::expect_equal(c90$oddsUpper[1], exp(c90$upper[1]))
})

testthat::test_that("logRegOrd: deviance, AIC and BIC", {
    # GIVEN y on x and f, with 4 parameters
    # WHEN AIC and BIC are requested
    r <- runFull(bic = TRUE)
    table <- r$modelFit

    # THEN the deviance is SPSS's -2LL, and AIC and BIC add 2 x 4 and
    # 4 x log(30) to it
    #   Reference: PLUM /PRINT=FIT in SPSS 31 (deviance)
    testthat::expect_equal(cellValue(table, 1, "dev"), 48.770332, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "aic"), 48.770332 + 2 * 4, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "bic"), 48.770332 + 4 * log(30), tolerance = 1e-6)
})

testthat::test_that("logRegOrd: pseudo R² and the overall model test", {
    # GIVEN y on x and f
    # WHEN the pseudo R² and the overall model test are requested
    r <- runFull(pseudoR2 = c("r2mf", "r2cs", "r2n"), modelTest = TRUE)
    table <- r$modelFit

    # THEN they match SPSS's
    #   Reference: PLUM /PRINT=FIT SUMMARY in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "r2mf"), 0.25786668, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "r2cs"), 0.43156540, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "r2n"), 0.48591805, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "chi"), 16.946071, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df"), 2)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.00020902947, tolerance = 1e-6)
})

testthat::test_that("logRegOrd: likelihood ratio test of each term", {
    # GIVEN y on x and f
    # WHEN the omnibus tests are requested
    r <- runFull(omni = TRUE)
    table <- r$models[[1]]$lrt$asDF

    # THEN each term is tested by dropping it: the model χ² with both,
    # 16.946071, less that without x, 0.435989, or without f, 16.125265
    #   Reference: PLUM y WITH fq, and WITH x, in SPSS 31
    testthat::expect_equal(table$term, c("x", "f"))
    testthat::expect_equal(table$chi, c(16.946071 - 0.435989, 16.946071 - 16.125265), tolerance = 1e-5)
    testthat::expect_equal(table$df, c(1, 1))
})

testthat::test_that("logRegOrd: blocks and their comparison", {
    # GIVEN y on x, then on x and f
    # WHEN the two blocks are run
    r <- jmv::logRegOrd(
        ordData, dep = "y", covs = "x", factors = "f", blocks = list(list("x"), list("f")),
        refLevels = list(list(var = "f", ref = "p"))
    )

    # THEN the comparison is the difference of the model χ², 16.946071 -
    # 16.125265, on 1 df
    #   Reference: PLUM y WITH x, and WITH x fq, in SPSS 31
    testthat::expect_equal(cellValue(r$modelComp, 1, "chi"), 16.946071 - 16.125265, tolerance = 1e-5)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df"), 1)
})

testthat::test_that("logRegOrd: frequency weights equal the data repeated", {
    # GIVEN 6 rows weighted 3, 1, 2, 2, 4, 1, and the same rows repeated
    data <- data.frame(
        y = factor(c("a", "b", "a", "c", "b", "c")),
        x = c(1, 2, 3, 2, 4, 3)
    )
    attr(data, "jmv-weights") <- c(3, 1, 2, 2, 4, 1)
    expanded <- data[rep(1:6, c(3, 1, 2, 2, 4, 1)), ]
    attr(expanded, "jmv-weights") <- NULL

    # WHEN the regression is run on both
    run <- function(data) jmv::logRegOrd(data, dep = "y", covs = "x", blocks = list(list("x")))
    weighted <- run(data)
    repeated <- run(expanded)

    # THEN the deviance and coefficients are the same
    testthat::expect_equal(weighted$modelFit$asDF$dev, repeated$modelFit$asDF$dev, tolerance = 1e-6)
    testthat::expect_equal(weighted$models[[1]]$coef$asDF$est, repeated$models[[1]]$coef$asDF$est, tolerance = 1e-4)
})

# Output shape

testthat::test_that("logRegOrd: a note gives the sample size", {
    # GIVEN 30 cases
    # WHEN the regression is run
    r <- runFull()

    # THEN a note gives N
    testthat::expect_equal(r$modelFit$notes$n$note, "Models estimated using sample size of N=30")
})

testthat::test_that("logRegOrd: reference levels default to the first level", {
    params <- list(
        list(refLevels = list(list(var = "f", ref = "X")), info = "Non-existing reference level"),
        list(refLevels = NULL, info = "No reference levels"),
        list(refLevels = list(list(var = "wrong_factor", ref = "A")), info = "Wrong variable name")
    )
    for (param in params) {
        # GIVEN a reference level that doesn't exist, or none
        # WHEN the regression is run
        r <- jmv::logRegOrd(ordData, dep = "y", factors = "f", blocks = list(list("f")), refLevels = param$refLevels)

        # THEN the first level, p, is the reference
        testthat::expect_equal(r$models[[1]]$coef$asDF$term[2], "q – p", info = param$info)

        # AND a notice says so
        testthat::expect_match(r[[1]]$content, "reference level was not found", info = param$info)
    }
})

testthat::test_that("logRegOrd: names with spaces, symbols and other scripts", {
    # GIVEN y on x and f, with spaces, symbols and non-Latin letters in the
    # variable and level names
    data <- ordData
    names(data) <- c("my out~ツ", "cov-1 / 月", "the gröup: a+b")
    levels(data[[1]]) <- c("a 月", "b (ш)", "c, ツ")
    levels(data[[3]]) <- c("p 'ш'", "q, 月")

    # WHEN the regression is run with thresholds
    r <- jmv::logRegOrd(
        data, dep = "my out~ツ", covs = "cov-1 / 月", factors = "the gröup: a+b",
        blocks = list(list("cov-1 / 月", "the gröup: a+b")),
        refLevels = list(list(var = "the gröup: a+b", ref = "p 'ш'")), thres = TRUE
    )
    coef <- r$models[[1]]$coef$asDF

    # THEN the terms and thresholds are named after the variables and levels
    testthat::expect_equal(coef$term, c("cov-1 / 月", "the gröup: a+b:", "q, 月 – p 'ш'"))
    testthat::expect_equal(r$models[[1]]$thres$asDF$term, c("a 月 | b (ш)", "b (ш) | c, ツ"))

    # AND the estimates are those with plain names
    testthat::expect_equal(coef$est[c(1, 3)], c(1.3262187, -0.7547929), tolerance = 1e-5)
})

# Rejections

testthat::test_that("logRegOrd: rejects data with no rows left after missing values", {
    # GIVEN a covariate whose values are all missing
    data <- ordData
    data$x <- NA_real_

    # WHEN the regression is run
    # THEN it is rejected
    testthat::expect_error(runFull(data), regexp = "contains 0 rows", ignore.case = TRUE)
})

testthat::test_that("logRegOrd: rejects a dependent variable with fewer than two observed levels", {
    # GIVEN y with levels a, b and c, of which only a is observed
    data <- ordData
    data$y <- factor(rep("a", 30), levels = c("a", "b", "c"))

    # WHEN the regression is run
    # THEN it is rejected, naming y
    testthat::expect_error(
        runFull(data),
        regexp = "'y'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegOrd: rejects a factor with fewer than two observed levels", {
    # GIVEN f with levels p and q, of which only p is observed
    data <- ordData
    data$f <- factor(rep("p", 30), levels = c("p", "q"))

    # WHEN the regression is run
    # THEN it is rejected rather than reporting a zero contrast
    testthat::expect_error(
        runFull(data),
        regexp = "'f'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegOrd: rejects a dependent variable with only two levels", {
    # GIVEN y with only a and b
    data <- ordData[ordData$y != "c", ]
    data$y <- droplevels(data$y)

    # WHEN the regression is run
    # THEN it is rejected, pointing at binomial logistic regression
    testthat::expect_error(runFull(data), regexp = "consider doing a binomial", ignore.case = TRUE)
})

# Shared code

testthat::test_that("logRegOrd: Cox & Snell and Nagelkerke R² divide by the number of cases", {
    # GIVEN 20 cases with outcome counts 8/6/6, so the null deviance is
    # -2 * (8 * log(0.4) + 12 * log(0.3)) = 43.556 and the model deviance is 38.666
    counts <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c"), ordered=TRUE),
        x = c(0, 0, 0, 1, 1, 1),
        n = c(6, 3, 1, 2, 3, 5)
    )
    data <- counts[rep(seq_len(nrow(counts)), counts$n), c("y", "x")]

    # WHEN fitting the model with one row per case
    results <- jmv::logRegOrd(
        data, dep="y", covs="x", blocks=list(list("x")), pseudoR2=c("r2cs", "r2n")
    )

    # THEN R²CS = 1 - exp(-(43.556 - 38.666) / 20) and R²N = R²CS / (1 - exp(-43.556 / 20)),
    # matching performance::r2_coxsnell() and performance::r2_nagelkerke()
    modelFit <- results$modelFit$asDF
    testthat::expect_equal(modelFit[['r2cs']], 0.2169, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2n']], 0.2446, tolerance = 1e-3)
})

testthat::test_that("logRegOrd: Cox & Snell and Nagelkerke R² match between weighted and case data", {
    # GIVEN the same 20 cases stored as 6 rows with frequency weights
    data <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c"), ordered=TRUE),
        x = c(0, 0, 0, 1, 1, 1)
    )
    attr(data, "jmv-weights") <- c(6, 3, 1, 2, 3, 5)

    # WHEN fitting the weighted model
    results <- jmv::logRegOrd(
        data, dep="y", covs="x", blocks=list(list("x")), pseudoR2=c("r2cs", "r2n")
    )

    # THEN n is the sum of the weights, giving the same R² as the case data
    modelFit <- results$modelFit$asDF
    testthat::expect_equal(modelFit[['r2cs']], 0.2169, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2n']], 0.2446, tolerance = 1e-3)
})

testthat::test_that("logRegOrd: the user's contrasts option is restored", {
    # GIVEN a session that uses Helmert contrasts for unordered factors
    userContrasts <- c(unordered="contr.helmert", ordered="contr.poly")
    old <- options(contrasts=userContrasts)
    on.exit(options(old))
    data <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c", "a", "b", "c", "a"), ordered=TRUE),
        x = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 10)
    )

    # WHEN running the analysis, which fits its models with treatment contrasts
    jmv::logRegOrd(data, dep="y", covs="x", blocks=list(list("x")))

    # THEN the session's contrasts are unchanged afterwards
    testthat::expect_equal(getOption("contrasts"), userContrasts)
})

testthat::test_that("logRegOrd: doesn't depend on or change the global contrasts option", {
    # GIVEN a factor predictor of an ordinal outcome
    df <- data.frame(
        g = factor(rep(c("x", "y", "z"), each=6)),
        y = factor(c(1, 1, 2, 2, 3, 1, 1, 2, 2, 3, 3, 2, 2, 3, 3, 3, 1, 3), ordered=TRUE)
    )
    run <- function() jmv::logRegOrd(data=df, dep="y", factors="g", blocks=list(list("g")))$models[[1]]$coef$asDF

    # WHEN it runs with the default and with sum-to-zero global contrasts
    default <- run()
    old <- options(contrasts=c("contr.sum", "contr.poly"))
    on.exit(options(old))
    sum <- run()

    # THEN the coefficients are the same, and the option is left as it was
    testthat::expect_equal(sum, default)
    testthat::expect_equal(getOption("contrasts"), c("contr.sum", "contr.poly"))
})
