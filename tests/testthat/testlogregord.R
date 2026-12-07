# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('logregord')

testthat::test_that('All options in the logRegOrd work (sunny)', {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)

    df <- data.frame(
        `dep 1` = sample(letters[1:3], 100, replace = TRUE),
        `cov 1` = rnorm(100),
        `cov 2` = rnorm(100),
        `factor 1` = sample(LETTERS[20:21], 100, replace = TRUE),
        check.names = FALSE,
        stringsAsFactors = TRUE
    )

    r <- jmv::logRegOrd(
        data = df,
        dep = "dep 1",
        covs = c("cov 1", "cov 2"),
        factors = c("factor 1"),
        blocks = list(list("cov 1", "cov 2", "factor 1")),
        refLevels = list(
            list(var="factor 1", ref=LETTERS[20])
        ),
        modelTest = TRUE,
        bic = TRUE,
        pseudoR2 = c("r2mf", "r2cs", "r2n"),
        omni = TRUE,
        thres = TRUE,
        ci = TRUE,
        OR = TRUE,
        ciOR = TRUE
    )

    # Test model fit table
    modelFitTable <- r$modelFit$asDF
    testthat::expect_equal(1, modelFitTable[['model']])
    testthat::expect_equal(216.412, modelFitTable[['dev']], tolerance = 1e-3)
    testthat::expect_equal(226.412, modelFitTable[['aic']], tolerance = 1e-3)
    testthat::expect_equal(239.437, modelFitTable[['bic']], tolerance = 1e-3)
    testthat::expect_equal(0.007, modelFitTable[['r2mf']], tolerance = 1e-3)
    testthat::expect_equal(0.015, modelFitTable[['r2cs']], tolerance = 1e-3)
    testthat::expect_equal(0.017, modelFitTable[['r2n']], tolerance = 1e-3)
    testthat::expect_equal(1.492, modelFitTable[['chi']], tolerance = 1e-3)
    testthat::expect_equal(3, modelFitTable[['df']])
    testthat::expect_equal(0.684, modelFitTable[['p']], tolerance = 1e-3)

    #  Test omnibus likelihood ratio tests table
    lrtTable <- r$models[[1]]$lrt$asDF
    testthat::expect_equal(c('cov 1', 'cov 2', 'factor 1'), lrtTable[['term']])
    testthat::expect_equal(c(0.151, 0.046, 1.368), lrtTable[['chi']], tolerance = 1e-3)
    testthat::expect_equal(c(1, 1, 1), lrtTable[['df']])
    testthat::expect_equal(c(0.697, 0.83, 0.242), lrtTable[['p']], tolerance = 1e-3)

    # Test model coefficients table
    coefTable <- r$models[[1]]$coef$asDF
    testthat::expect_equal(c('cov 1', 'cov 2', 'factor 1:', 'U – T'), coefTable[['term']])
    testthat::expect_equal(c(0.075, 0.037, NA, -0.435), coefTable[['est']], tolerance = 1e-3)
    testthat::expect_equal(c(-0.304, -0.301, NA, -1.172), coefTable[['lower']], tolerance = 1e-3)
    testthat::expect_equal(c(0.462, 0.377, NA, 0.293), coefTable[['upper']], tolerance = 1e-3)
    testthat::expect_equal(c(0.194, 0.172, NA, 0.373), coefTable[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(0.389, 0.214, NA, -1.167), coefTable[['z']], tolerance = 1e-3)
    testthat::expect_equal(c(0.698, 0.83, NA, 0.243), coefTable[['p']], tolerance = 1e-3)
    testthat::expect_equal(c(1.078, 1.038, NA, 0.647), coefTable[['odds']], tolerance = 1e-3)
    testthat::expect_equal(c(0.738, 0.74, NA, 0.31), coefTable[['oddsLower']], tolerance = 1e-3)
    testthat::expect_equal(c(1.587, 1.458, NA, 1.341), coefTable[['oddsUpper']], tolerance = 1e-3)

    # Test model thresholds table
    thresTable <- r$models[[1]]$thres$asDF
    testthat::expect_equal(c('a | b', 'b | c'), thresTable[['term']])
    testthat::expect_equal(c(-0.915, 0.255), thresTable[['est']], tolerance = 1e-3)
    testthat::expect_equal(c(0.282, 0.267), thresTable[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(-3.249, 0.956), thresTable[['z']], tolerance = 1e-3)
    testthat::expect_equal(c(0.001, 0.339), thresTable[['p']], tolerance = 1e-3)
    testthat::expect_equal(c(0.401, 1.291), thresTable[['odds']], tolerance = 1e-3)
})

testthat::test_that("Model comparison works", {
    # GIVEN a dataset with a dependent variable and two covariates
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    df <- data.frame(
        dep = sample(letters[1:3], 100, replace = TRUE),
        cov1 = rnorm(100),
        cov2 = rnorm(100),
        stringsAsFactors = TRUE
    )

    # WHEN an ordinal regression model is fitted in two blocks
    r <- jmv::logRegOrd(
        data = df,
        dep = "dep",
        covs = c("cov1", "cov2"),
        blocks = list(list("cov1"), list("cov2"))
    )

    # THEN the model comparison table contains the model fit statistics
    modelCompTable <- r$modelComp$asDF
    testthat::expect_equal(0.0369, modelCompTable$chi, tolerance = 1e-3)
    testthat::expect_equal(1, modelCompTable$df)
    testthat::expect_equal(0.848, modelCompTable$p, tolerance = 1e-3)
})

testthat::test_that("Analysis works with global weights", {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)

    weights <- sample(1:10, 100, replace=TRUE)

    df <- data.frame(
        dep = sample(letters[1:3], 100, replace = TRUE),
        cov = rnorm(100),
        factor = sample(LETTERS[20:21], 100, replace = TRUE),
        check.names = FALSE,
        stringsAsFactors = TRUE
    )
    attr(df, "jmv-weights") <- weights

    r <- jmv::logRegOrd(
        data = df,
        dep = "dep",
        covs = "cov",
        factors = "factor",
        blocks = list(list("cov", "factor")),
        refLevels = list(
            list(var="factor", ref=LETTERS[20])
        )
    )

    # Test model fit table
    modelFitTable <- r$modelFit$asDF
    testthat::expect_equal(1, modelFitTable[['model']])
    testthat::expect_equal(1246.297, modelFitTable[['dev']], tolerance = 1e-3)
    testthat::expect_equal(1254.297, modelFitTable[['aic']], tolerance = 1e-3)
    testthat::expect_equal(0.028, modelFitTable[['r2mf']], tolerance = 1e-3)

    # Test model coefficients table
    coefTable <- r$models[[1]]$coef$asDF
    testthat::expect_equal(c(-0.41, NA, 0.326), coefTable[['est']], tolerance = 1e-3)
    testthat::expect_equal(c(0.079, NA, 0.156), coefTable[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(-5.204, NA, 2.092), coefTable[['z']], tolerance = 1e-3)
    testthat::expect_equal(c(0, NA, 0.036), coefTable[['p']], tolerance = 1e-3)
})

testthat::test_that('Model fit table contains sample size footnote', {
    df <- data.frame(
        y = sample(letters[1:3], 15, replace = TRUE),
        x = rnorm(15),
        check.names = FALSE,
        stringsAsFactors = TRUE
    )

    r <- jmv::logRegOrd(
        df,
        dep="y",
        covs="x",
        blocks=list(list("x"))
    )

    testthat::expect_match(r$modelFit$notes$n$note, "N=15")
})

params <- list(
    list(refLevels = list(list(var="factor", ref="X")), info = "Non-existing reference levels"),
    list(refLevels = NULL, info = "No reference levels"),
    list(refLevels = list(list(var="wrong_factor", ref="A")), info = "Wrong variable name")
)
testthat::test_that('Reference level defaults to first level for faulty reference levels', {
    for (param in params) {
        # GIVEN a dataset with a factor with two levels
        df <- data.frame(
            dep = rep(letters[1:3], length.out=10),
            factor = rep(LETTERS[1:2], length.out=10),
            stringsAsFactors = TRUE
        )

        # WHEN a ordinal logistic regression is fitted with reference level set to a non-existing level
        r <- jmv::logRegOrd(
            df,
            dep = "dep",
            factors = "factor",
            blocks = list(list("factor")),
            refLevels = param$refLevels
        )

        # THEN the reference level should default to the first level
        testthat::expect_match(r$models[[1]]$coef$asDF$term[2], "B – A", info=param$info)
        # AND a warning is added informing the user that the user defined reference level does not
        #   exist and therefore was changed to the first level
        testthat::expect_match(r[[1]]$content, "reference level was not found", info=param$info)
    }
})

testthat::test_that("logRegOrd rejects factors with fewer than two observed levels", {
    set.seed(1)
    n <- 60

    # GIVEN a factor whose second level has no observations left
    dep <- factor(sample(c("lo", "mid", "hi"), n, replace=TRUE))
    f <- factor(rep("a", n), levels=c("a", "b"))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegOrd with that factor as a predictor
    # THEN the analysis is rejected naming the factor, rather than failing internally
    testthat::expect_error(
        jmv::logRegOrd(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="f", ref="a"))
        ),
        regexp="'f'.*fewer than two levels with observations",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegOrd rejects data with no rows left after missing values", {
    set.seed(1)
    n <- 30

    # GIVEN a covariate whose values are all missing, so no rows survive
    data <- data.frame(dep=factor(sample(c("lo", "mid", "hi"), n, replace=TRUE)), cov=rep(NA_real_, n))

    # WHEN running logRegOrd
    # THEN the analysis is rejected saying the dataset has no rows left
    testthat::expect_error(
        jmv::logRegOrd(
            data, dep="dep", covs="cov", blocks=list(list("cov"))
        ),
        regexp="contains 0 rows",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegOrd rejects a dependent variable with fewer than two observed levels", {
    set.seed(1)
    n <- 60

    # GIVEN a dependent variable whose other levels have no observations
    dep <- factor(rep("lo", n), levels=c("lo", "mid", "hi"))
    f <- factor(sample(c("a", "b"), n, replace=TRUE))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegOrd
    # THEN the analysis is rejected naming the dependent variable
    testthat::expect_error(
        jmv::logRegOrd(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="f", ref="a"))
        ),
        regexp="'dep'.*fewer than two levels with observations",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegOrd rejects a dependent variable with only two levels", {
    set.seed(1)
    n <- 40

    # GIVEN a dependent variable with two levels
    dep <- factor(sample(c("a", "b"), n, replace=TRUE))
    f <- factor(sample(c("x", "y"), n, replace=TRUE))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegOrd
    # THEN the analysis is rejected, pointing at binomial logistic regression
    testthat::expect_error(
        jmv::logRegOrd(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="f", ref="x"))
        ),
        regexp="consider doing a binomial",
        ignore.case=TRUE
    )
})

testthat::test_that("Cox & Snell and Nagelkerke R² divide by the number of cases", {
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

testthat::test_that("Cox & Snell and Nagelkerke R² match between weighted and case data", {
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

testthat::test_that("the user's contrasts option is restored", {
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

testthat::test_that("logRegOrd doesn't depend on or change the global contrasts option", {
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
