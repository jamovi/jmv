# Thirty cases, 9 a, 11 b and 10 c, with a covariate that rises from a to
# c and a factor with 13 p and 17 q, used throughout this file
mnData <- data.frame(
    y = factor(rep(c("a", "b", "c"), c(9, 11, 10))),
    x = c(1.2, 2.5, 3.1, 1.8, 4.0, 2.2, 3.6, 2.9, 1.5,
          4.4, 3.3, 2.0, 5.1, 2.7, 3.9, 4.6, 3.0, 1.9, 4.8, 3.4,
          5.2, 3.8, 6.1, 2.8, 4.9, 5.5, 3.5, 6.4, 4.1, 5.8),
    f = factor(c("p", "q", "p", "p", "q", "p", "q", "q", "p",
                 "q", "q", "p", "q", "p", "q", "q", "p", "q", "p", "q",
                 "p", "q", "q", "p", "q", "p", "q", "q", "p", "q"))
)

# y (reference a) on x and f (reference p), in one block
runFull <- function(data = mnData, ...) {
    jmv::logRegMulti(
        data, dep = "y", covs = "x", factors = "f", blocks = list(list("x", "f")),
        refLevels = list(list(var = "y", ref = "a"), list(var = "f", ref = "p")),
        ...
    )
}

# SPSS's estimates, from NOMREG y (BASE=FIRST) WITH x fq in SPSS 31; nnet's
# optimiser stops about 1e-5 from them, hence the tolerance of 1e-4
spssB <- c(-2.9242670, 1.1047783, -0.3679745)
spssC <- c(-6.9912929, 2.2083481, -1.3782555)

# Statistics

testthat::test_that("logRegMulti: coefficients, their se, z and p", {
    # GIVEN y on x and f
    # WHEN the regression is run
    r <- runFull()
    coef <- r$models[[1]]$coef$asDF

    # THEN each outcome has its coefficients against a, z being the root of
    # SPSS's Wald statistic
    #   Reference: NOMREG /PRINT=PARAMETER in SPSS 31
    testthat::expect_equal(coef$dep, rep(c("b - a", "c - a"), each = 4))
    testthat::expect_equal(coef$term, rep(c("Intercept", "x", "f:", "q – p"), 2))
    testthat::expect_equal(coef$est[-c(3, 7)], c(spssB, spssC), tolerance = 1e-4)
    testthat::expect_equal(
        coef$se[-c(3, 7)],
        c(1.7209516, 0.6487395, 1.1886830, 2.4866020, 0.7802987, 1.4475792),
        tolerance = 1e-4
    )
    testthat::expect_equal(coef$z[2], sqrt(2.9000772), tolerance = 1e-4)
    # AND p is SPSS's to the 3 decimals shown, nnet's estimates moving the
    # larger ones in the 4th
    testthat::expect_equal(
        round(coef$p[-c(3, 7)], 3),
        round(c(0.08927866, 0.08857531, 0.75689189, 0.00492981, 0.00465288, 0.34104091), 3)
    )
})

testthat::test_that("logRegMulti: CIs of the coefficients at 95% and 90%", {
    # GIVEN y on x and f
    # WHEN the CIs are requested at 95% and 90%
    r95 <- runFull(ci = TRUE)
    r90 <- runFull(ci = TRUE, ciWidth = 90)
    c95 <- r95$models[[1]]$coef$asDF
    c90 <- r90$models[[1]]$coef$asDF

    # THEN they are the Wald intervals, the logs of SPSS's for Exp(B)
    #   Reference: NOMREG /CRITERIA CIN(95) and CIN(90) in SPSS 31
    testthat::expect_equal(c95$lower[6], log(1.9718867), tolerance = 1e-4)
    testthat::expect_equal(c95$upper[6], log(42.001506), tolerance = 1e-4)
    testthat::expect_equal(c90$lower[6], log(2.5215430), tolerance = 1e-4)
    testthat::expect_equal(c90$upper[6], log(32.845846), tolerance = 1e-4)
})

testthat::test_that("logRegMulti: odds ratios and their CIs", {
    # GIVEN y on x and f
    # WHEN the odds ratios are requested with CIs at 95% and 90%
    r95 <- runFull(OR = TRUE, ciOR = TRUE)
    r90 <- runFull(OR = TRUE, ciOR = TRUE, ciWidthOR = 90)
    c95 <- r95$models[[1]]$coef$asDF
    c90 <- r90$models[[1]]$coef$asDF

    # THEN they are SPSS's Exp(B) and its CI
    #   Reference: NOMREG /PRINT=PARAMETER in SPSS 31
    testthat::expect_equal(c95$odds[c(2, 4, 6, 8)], c(3.0185552, 0.6921349, 9.1006710, 0.2520178), tolerance = 1e-4)
    testthat::expect_equal(c95$oddsLower[c(2, 4)], c(0.8464300, 0.0673569), tolerance = 1e-4)
    testthat::expect_equal(c95$oddsUpper[c(2, 4)], c(10.764830, 7.1121268), tolerance = 1e-4)
    testthat::expect_equal(c90$oddsLower[2], 1.0384163, tolerance = 1e-4)
    testthat::expect_equal(c90$oddsUpper[2], 8.7745881, tolerance = 1e-4)
})

testthat::test_that("logRegMulti: deviance, AIC and BIC", {
    # GIVEN y on x and f, with 6 parameters
    # WHEN AIC and BIC are requested
    r <- runFull(bic = TRUE)
    table <- r$modelFit

    # THEN the deviance is SPSS's -2LL, and AIC and BIC add 2 x 6 and
    # 6 x log(30) to it
    #   Reference: NOMREG /PRINT=FIT in SPSS 31 (deviance)
    testthat::expect_equal(cellValue(table, 1, "dev"), 48.278250, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "aic"), 48.278250 + 2 * 6, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "bic"), 48.278250 + 6 * log(30), tolerance = 1e-6)
})

testthat::test_that("logRegMulti: pseudo R²", {
    # GIVEN y on x and f
    # WHEN the pseudo R² are requested
    r <- runFull(pseudoR2 = c("r2mf", "r2cs", "r2n"))
    table <- r$modelFit

    # THEN they are McFadden's, Cox & Snell's and Nagelkerke's
    #   Reference: NOMREG /PRINT=SUMMARY in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "r2mf"), 0.26535464, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "r2cs"), 0.44081323, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "r2n"), 0.49633057, tolerance = 1e-6)
})

testthat::test_that("logRegMulti: overall model test", {
    # GIVEN y on x and f
    # WHEN the overall model test is requested
    r <- runFull(modelTest = TRUE)
    table <- r$modelFit

    # THEN it is the likelihood ratio test against the intercept-only model
    #   Reference: NOMREG /PRINT=FIT in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "chi"), 17.438152, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df"), 4)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.0015884674, tolerance = 1e-6)
})

testthat::test_that("logRegMulti: likelihood ratio test of each term", {
    # GIVEN y on x and f
    # WHEN the omnibus tests are requested
    r <- runFull(omni = TRUE)
    table <- r$models[[1]]$lrt$asDF

    # THEN each term is tested by dropping it, on 2 df
    #   Reference: NOMREG /PRINT=LRT in SPSS 31
    testthat::expect_equal(table$term, c("x", "f"))
    testthat::expect_equal(table$chi, c(16.630387, 1.1390823), tolerance = 1e-6)
    testthat::expect_equal(table$df, c(2, 2))
    testthat::expect_equal(table$p, c(0.00024476949, 0.56578500), tolerance = 1e-6)
})

testthat::test_that("logRegMulti: blocks and their comparison", {
    # GIVEN y on x, then on x and f
    # WHEN the two blocks are run
    r <- jmv::logRegMulti(
        mnData, dep = "y", covs = "x", factors = "f", blocks = list(list("x"), list("f")),
        refLevels = list(list(var = "y", ref = "a"), list(var = "f", ref = "p"))
    )

    # THEN each model has its deviance, and the comparison is their
    # difference, 49.417332 - 48.278250, on 2 df
    #   Reference: NOMREG y WITH x, and WITH x fq, in SPSS 31
    testthat::expect_equal(r$modelFit$asDF$dev, c(49.417332, 48.278250), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "chi"), 1.1390823, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df"), 2)
    testthat::expect_equal(cellValue(r$modelComp, 1, "p"), 0.56578500, tolerance = 1e-6)
})

testthat::test_that("logRegMulti: marginal means of a covariate", {
    # GIVEN y on x and f
    # WHEN the marginal means of x are requested
    r <- runFull(emMeans = list("x"), emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable$asDF

    # THEN they are at the mean of x, 3.666667, and one SD, 1.404999, either
    # side, averaging the probabilities of p and q (equal weights)
    p <- function(x, q) {
        e <- c(1, exp(sum(spssB * c(1, x, q))), exp(sum(spssC * c(1, x, q))))
        e / sum(e)
    }
    m <- mean(mnData$x)
    s <- sd(mnData$x)
    expected <- unlist(lapply(c(m - s, m, m + s), function(x) (p(x, 0) + p(x, 1)) / 2))
    testthat::expect_equal(table$x, rep(c(m - s, m, m + s), each = 3), tolerance = 1e-6)
    testthat::expect_equal(table$y, rep(c("a", "b", "c"), 3))
    testthat::expect_equal(table$prob, expected, tolerance = 1e-4)
})

testthat::test_that("logRegMulti: marginal means of a factor", {
    # GIVEN y on x and f
    # WHEN the marginal means of f are requested
    r <- runFull(emMeans = list("f"), emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable$asDF

    # THEN they are the probabilities for p and q at the mean of x
    p <- function(x, q) {
        e <- c(1, exp(sum(spssB * c(1, x, q))), exp(sum(spssC * c(1, x, q))))
        e / sum(e)
    }
    m <- mean(mnData$x)
    testthat::expect_equal(table$f, rep(c("p", "q"), each = 3))
    testthat::expect_equal(table$prob, c(p(m, 0), p(m, 1)), tolerance = 1e-4)
})

testthat::test_that("logRegMulti: frequency weights equal the data repeated", {
    # GIVEN 6 rows weighted 3, 1, 2, 2, 4, 1, and the same rows repeated
    data <- data.frame(
        y = factor(c("a", "b", "a", "c", "b", "c")),
        x = c(1, 2, 3, 2, 4, 3)
    )
    attr(data, "jmv-weights") <- c(3, 1, 2, 2, 4, 1)
    expanded <- data[rep(1:6, c(3, 1, 2, 2, 4, 1)), ]
    attr(expanded, "jmv-weights") <- NULL

    # WHEN the regression is run on both
    run <- function(data) jmv::logRegMulti(data, dep = "y", covs = "x", blocks = list(list("x")))
    weighted <- run(data)
    repeated <- run(expanded)

    # THEN the deviance and coefficients are the same
    testthat::expect_equal(weighted$modelFit$asDF$dev, repeated$modelFit$asDF$dev, tolerance = 1e-6)
    testthat::expect_equal(weighted$models[[1]]$coef$asDF$est, repeated$models[[1]]$coef$asDF$est, tolerance = 1e-4)
})

# Output shape

testthat::test_that("logRegMulti: a note gives the sample size", {
    # GIVEN 30 cases
    # WHEN the regression is run
    r <- runFull()

    # THEN a note gives N
    testthat::expect_equal(r$modelFit$notes$n$note, "Models estimated using sample size of N=30")
})

testthat::test_that("logRegMulti: reference levels default to the first level", {
    params <- list(
        list(refLevels = list(list(var = "y", ref = "x"), list(var = "f", ref = "X")), info = "Non-existing reference levels"),
        list(refLevels = NULL, info = "No reference levels"),
        list(refLevels = list(list(var = "wrong_factor", ref = "A")), info = "Wrong variable name")
    )
    for (param in params) {
        # GIVEN reference levels that don't exist, or none
        # WHEN the regression is run
        r <- jmv::logRegMulti(mnData, dep = "y", factors = "f", blocks = list(list("f")), refLevels = param$refLevels)

        # THEN the first levels, a and p, are the references
        testthat::expect_equal(r$models[[1]]$coef$asDF$dep[1], "b - a", info = param$info)
        testthat::expect_equal(r$models[[1]]$coef$asDF$term[3], "q – p", info = param$info)

        # AND a notice says so
        testthat::expect_match(r[[1]]$content, "reference level was not found", info = param$info)
    }
})

testthat::test_that("logRegMulti: names with spaces, symbols and other scripts", {
    # GIVEN y on x and f, with spaces, symbols and non-Latin letters in the
    # variable and level names
    data <- mnData
    names(data) <- c("my out~ツ", "cov-1 / 月", "the gröup: a+b")
    levels(data[[1]]) <- c("a 月", "b (ш)", "c, ツ")
    levels(data[[3]]) <- c("p 'ш'", "q, 月")

    # WHEN the regression is run with marginal means
    r <- jmv::logRegMulti(
        data, dep = "my out~ツ", covs = "cov-1 / 月", factors = "the gröup: a+b",
        blocks = list(list("cov-1 / 月", "the gröup: a+b")),
        refLevels = list(list(var = "my out~ツ", ref = "a 月"), list(var = "the gröup: a+b", ref = "p 'ш'")),
        emMeans = list("the gröup: a+b"), emmTables = TRUE
    )
    coef <- r$models[[1]]$coef$asDF

    # THEN the terms are named after the variables and levels
    testthat::expect_equal(coef$dep[1], "b (ш) - a 月")
    testthat::expect_equal(coef$term[1:4], c("Intercept", "cov-1 / 月", "the gröup: a+b:", "q, 月 – p 'ш'"))

    # AND the estimates are those with plain names
    testthat::expect_equal(coef$est[-c(3, 7)], c(spssB, spssC), tolerance = 1e-4)
    testthat::expect_equal(nrow(r$models[[1]]$emm[[1]]$emmTable$asDF), 6)
})

# Rejections

testthat::test_that("logRegMulti: rejects data with no rows left after missing values", {
    # GIVEN a covariate whose values are all missing
    data <- mnData
    data$x <- NA_real_

    # WHEN the regression is run
    # THEN it is rejected
    testthat::expect_error(
        runFull(data),
        regexp = "contains 0 rows",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegMulti: rejects a dependent variable with fewer than two observed levels", {
    # GIVEN y with levels a, b and c, of which only a is observed
    data <- mnData
    data$y <- factor(rep("a", 30), levels = c("a", "b", "c"))

    # WHEN the regression is run
    # THEN it is rejected, naming y
    testthat::expect_error(
        runFull(data),
        regexp = "'y'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegMulti: rejects a factor with fewer than two observed levels", {
    # GIVEN f with levels p and q, of which only p is observed
    data <- mnData
    data$f <- factor(rep("p", 30), levels = c("p", "q"))

    # WHEN the regression is run
    # THEN it is rejected rather than reporting a zero contrast
    testthat::expect_error(
        runFull(data),
        regexp = "'f'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegMulti: rejects a dependent variable with only two levels", {
    # GIVEN y with only a and b
    data <- mnData[mnData$y != "c", ]
    data$y <- droplevels(data$y)

    # WHEN the regression is run
    # THEN it is rejected, pointing at binomial logistic regression
    testthat::expect_error(
        runFull(data),
        regexp = "consider doing a binomial",
        ignore.case = TRUE
    )
})

# Shared code

testthat::test_that("logRegMulti: Cox & Snell and Nagelkerke R² divide by the number of cases", {
    # GIVEN 20 cases with outcome counts 8/6/6, so the null deviance is
    # -2 * (8 * log(0.4) + 12 * log(0.3)) = 43.556 and the model deviance is 38.552
    counts <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c")),
        x = c(0, 0, 0, 1, 1, 1),
        n = c(6, 3, 1, 2, 3, 5)
    )
    data <- counts[rep(seq_len(nrow(counts)), counts$n), c("y", "x")]

    # WHEN fitting the model with one row per case
    results <- jmv::logRegMulti(
        data, dep="y", covs="x", blocks=list(list("x")), pseudoR2=c("r2cs", "r2n")
    )

    # THEN R²CS = 1 - exp(-(43.556 - 38.552) / 20) and R²N = R²CS / (1 - exp(-43.556 / 20))
    modelFit <- results$modelFit$asDF
    testthat::expect_equal(modelFit[['r2cs']], 0.2214, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2n']], 0.2496, tolerance = 1e-3)
})

testthat::test_that("logRegMulti: Cox & Snell and Nagelkerke R² match between weighted and case data", {
    # GIVEN the same 20 cases stored as 6 rows with frequency weights
    data <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c")),
        x = c(0, 0, 0, 1, 1, 1)
    )
    attr(data, "jmv-weights") <- c(6, 3, 1, 2, 3, 5)

    # WHEN fitting the weighted model
    results <- jmv::logRegMulti(
        data, dep="y", covs="x", blocks=list(list("x")), pseudoR2=c("r2cs", "r2n")
    )

    # THEN n is the sum of the weights, giving the same R² as the case data
    modelFit <- results$modelFit$asDF
    testthat::expect_equal(modelFit[['r2cs']], 0.2214, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2n']], 0.2496, tolerance = 1e-3)
})

testthat::test_that("logRegMulti: the user's contrasts option is restored", {
    # GIVEN a session that uses Helmert contrasts for unordered factors
    userContrasts <- c(unordered="contr.helmert", ordered="contr.poly")
    old <- options(contrasts=userContrasts)
    on.exit(options(old))
    data <- data.frame(
        y = factor(c("a", "b", "c", "a", "b", "c", "a", "b", "c", "a")),
        x = c(1, 3, 2, 5, 4, 6, 8, 7, 9, 10)
    )

    # WHEN running the analysis, which fits its models with treatment contrasts
    jmv::logRegMulti(data, dep="y", covs="x", blocks=list(list("x")))

    # THEN the session's contrasts are unchanged afterwards
    testthat::expect_equal(getOption("contrasts"), userContrasts)
})

testthat::test_that("logRegMulti: marginal means CIs are z intervals on the logit scale", {
    # GIVEN 25 cases per group, with 2 of the 25 in group x in category b
    df <- data.frame(
        g = factor(rep(c("x", "y"), each=25)),
        y = factor(c(rep("a", 15), rep("b", 2), rep("c", 8), rep("a", 15), rep("b", 1), rep("c", 9)))
    )

    # WHEN the marginal means of the group are computed
    r <- jmv::logRegMulti(
        data=df, dep="y", factors="g", blocks=list(list("g")),
        refLevels=list(list(var="y", ref="a"), list(var="g", ref="x")),
        emMeans=~g, emmTables=TRUE
    )
    emm <- r$models[[1]]$emm[[1]]$emmTable$asDF
    bx <- emm[emm$g == "x" & emm$y == "b", ]

    # THEN p = .08 and SE = sqrt(.08 * .92 / 25), and the CI is
    # plogis(qlogis(p) -/+ 1.96 * SE / (p * (1 - p))), which stays above 0
    testthat::expect_equal(bx$prob, 0.08, tolerance=1e-4)
    testthat::expect_equal(bx$se, sqrt(0.08 * 0.92 / 25), tolerance=1e-3)
    testthat::expect_equal(bx$lower, 0.0201, tolerance=1e-2)
    testthat::expect_equal(bx$upper, 0.2694, tolerance=1e-2)
})

testthat::test_that("logRegMulti: doesn't depend on or change the global contrasts option", {
    # GIVEN a factor predictor of a three-level outcome
    df <- data.frame(
        g = factor(rep(c("x", "y", "z"), each=6)),
        y = factor(rep(c("a", "b", "c", "a", "a", "b"), 3))
    )
    df$y[c(7, 14)] <- "c"
    run <- function() jmv::logRegMulti(data=df, dep="y", factors="g", blocks=list(list("g")))$models[[1]]$coef$asDF

    # WHEN it runs with the default and with sum-to-zero global contrasts
    default <- run()
    old <- options(contrasts=c("contr.sum", "contr.poly"))
    on.exit(options(old))
    sum <- run()

    # THEN the coefficients are the same, and the option is left as it was
    testthat::expect_equal(sum, default)
    testthat::expect_equal(getOption("contrasts"), c("contr.sum", "contr.poly"))
})
