# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('logregbin')

testthat::test_that('All options in the logRegBin work (sunny)', {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)

    N <- 100
    cov1 <- rnorm(N)
    cov2 <- rnorm(N)
    z <- 1 + 2*cov1 + 3*cov2
    pr <- 1 / ( 1 + exp(-z))
    dep <- factor(rbinom(N, 1, pr))

    df <- data.frame(
        `dep 1`=dep, `cov 1`=cov1, `cov 2`=cov2, check.names = FALSE
    )

    r <- jmv::logRegBin(
        data = df,
        dep = "dep 1",
        covs = c("cov 1", "cov 2"),
        blocks = list(list("cov 1", "cov 2")),
        refLevels = list(list(var="dep 1", ref="0")),
        modelTest = TRUE,
        bic = TRUE,
        pseudoR2 = c("r2mf", "r2cs", "r2n", "r2t"),
        omni = TRUE,
        ci = TRUE,
        OR = TRUE,
        ciOR = TRUE,
        class = TRUE,
        acc = TRUE,
        spec = TRUE,
        sens = TRUE,
        auc = TRUE,
        collin = TRUE,
        emMeans = ~`cov 1` + `cov 2`,
        emmPlots = FALSE,
        emmTables = TRUE
    )

    # Test model fit table
    modelFitTable <- r$modelFit$asDF
    testthat::expect_equal(1, modelFitTable[['model']])
    testthat::expect_equal(39.039, modelFitTable[['dev']], tolerance = 1e-3)
    testthat::expect_equal(45.039, modelFitTable[['aic']], tolerance = 1e-3)
    testthat::expect_equal(52.854, modelFitTable[['bic']], tolerance = 1e-3)
    testthat::expect_equal(0.701, modelFitTable[['r2mf']], tolerance = 1e-3)
    testthat::expect_equal(0.6, modelFitTable[['r2cs']], tolerance = 1e-3)
    testthat::expect_equal(0.823, modelFitTable[['r2n']], tolerance = 1e-3)
    testthat::expect_equal(0.733, modelFitTable[['r2t']], tolerance = 1e-3)
    testthat::expect_equal(91.645, modelFitTable[['chi']], tolerance = 1e-3)
    testthat::expect_equal(2, modelFitTable[['df']])
    testthat::expect_equal(0, modelFitTable[['p']])

    #  Test omnibus likelihood ratio tests table
    lrtTable <- r$models[[1]]$lrt$asDF
    testthat::expect_equal(c('cov 1', 'cov 2'), lrtTable[['term']])
    testthat::expect_equal(c(43.325, 72.433), lrtTable[['chi']], tolerance = 1e-3)
    testthat::expect_equal(c(1, 1), lrtTable[['df']])
    testthat::expect_equal(c(0, 0), lrtTable[['p']], tolerance = 1e-3)

    # Test model coefficients table
    coefTable <- r$models[[1]]$coef$asDF
    testthat::expect_equal(c('Intercept', 'cov 1', 'cov 2'), coefTable[['term']])
    testthat::expect_equal(c(0.926, 3.042, 4.929), coefTable[['est']], tolerance = 1e-3)
    testthat::expect_equal(c(0.022, 1.445, 2.643), coefTable[['lower']], tolerance = 1e-3)
    testthat::expect_equal(c(1.829, 4.639, 7.215), coefTable[['upper']], tolerance = 1e-3)
    testthat::expect_equal(c(0.461, 0.815, 1.166), coefTable[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(2.008, 3.734, 4.226), coefTable[['z']], tolerance = 1e-3)
    testthat::expect_equal(c(0.045, 0, 0), coefTable[['p']], tolerance = 1e-3)
    testthat::expect_equal(c(2.524, 20.944, 138.297), coefTable[['odds']], tolerance = 1e-3)
    testthat::expect_equal(c(1.023, 4.242, 14.06), coefTable[['oddsLower']], tolerance = 1e-3)
    testthat::expect_equal(c(6.229, 103.41, 1360.308), coefTable[['oddsUpper']], tolerance = 1e-3)

    # Test collinearity table
    collinTable <- r$models[[1]]$assump$collin$asDF
    testthat::expect_equal(c('cov 1', 'cov 2'), collinTable[['term']])
    testthat::expect_equal(c(2.331, 2.331), collinTable[['vif']], tolerance = 1e-3)
    testthat::expect_equal(c(0.429, 0.429), collinTable[['tol']], tolerance = 1e-3)

    # Test estimated marginal means table
    emmeansTable1 <- r$models[[1]]$emm[[1]]$emmTable$asDF
    testthat::expect_equal(c(-0.828, 0.237, 1.302), emmeansTable1[['cov 1']], tolerance = 1e-3)
    testthat::expect_equal(c(0.199, 0.864, 0.994), emmeansTable1[['prob']], tolerance = 1e-3)
    testthat::expect_equal(c(0.126, 0.062, 0.007), emmeansTable1[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(0.05, 0.691, 0.939), emmeansTable1[['lower']], tolerance = 1e-3)
    testthat::expect_equal(c(0.539, 0.947, 0.999), emmeansTable1[['upper']], tolerance = 1e-3)

    emmeansTable2 <- r$models[[1]]$emm[[2]]$emmTable$asDF
    testthat::expect_equal(c(-0.965, 0.041, 1.048), emmeansTable2[['cov 2']], tolerance = 1e-3)
    testthat::expect_equal(c(0.043, 0.864, 0.999), emmeansTable2[['prob']], tolerance = 1e-3)
    testthat::expect_equal(c(0.038, 0.062, 0.002), emmeansTable2[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(0.007, 0.691, 0.977), emmeansTable2[['lower']], tolerance = 1e-3)
    testthat::expect_equal(c(0.218, 0.947, 1), emmeansTable2[['upper']], tolerance = 1e-3)

    # Test classification table
    classTable <- r$models[[1]]$pred$class$asDF
    testthat::expect_equal('0', classTable[['name[0]']])
    testthat::expect_equal(28, classTable[['neg[0]']])
    testthat::expect_equal(8, classTable[['pos[0]']])
    testthat::expect_equal(77.778, classTable[['perc[0]']], tolerance = 1e-3)
    testthat::expect_equal('1', classTable[['name[1]']])
    testthat::expect_equal(5, classTable[['neg[1]']])
    testthat::expect_equal(59, classTable[['pos[1]']])
    testthat::expect_equal(92.188, classTable[['perc[1]']], tolerance = 1e-3)

    # Test predictive measures table
    measuresTable <- r$models[[1]]$pred$measures$asDF
    testthat::expect_equal(0.87, measuresTable[['accuracy']], tolerance = 1e-3)
    testthat::expect_equal(0.778, measuresTable[['spec']], tolerance = 1e-3)
    testthat::expect_equal(0.922, measuresTable[['sens']], tolerance = 1e-3)
    testthat::expect_equal(0.976, measuresTable[['auc']], tolerance = 1e-3)
})

testthat::test_that('logregbin works with factors', {
    set.seed(1337)

    N <- 100
    x <- sample(LETTERS[1:3], N, replace=TRUE)
    y <- sample(0:1, N, replace=TRUE)
    df <- data.frame(y=y, x=x)

    refLevels <- list(list(var="y", ref="0"),
                      list(var="x", ref="A"))

    logReg <- jmv::logRegBin(data = df, dep = "y", factors = "x",
                             blocks = list("x"), refLevels = refLevels)

    # Test coefficients table
    coef <- logReg$models[[1]]$coef$asDF
    testthat::expect_equal("x:", coef$term[2])
    testthat::expect_equal("B – A", coef$term[3])
    testthat::expect_equal("C – A", coef$term[4])
    testthat::expect_equal(-0.0606, coef$est[1], tolerance = 1e-3)
    testthat::expect_equal(-0.0824, coef$est[3], tolerance = 1e-3)
    testthat::expect_equal(0.112, coef$est[4], tolerance = 1e-3)
    testthat::expect_equal(0.348, coef$se[1], tolerance = 1e-3)
    testthat::expect_equal(0.515, coef$se[3], tolerance = 1e-3)
    testthat::expect_equal(0.473, coef$se[4], tolerance = 1e-3)
    testthat::expect_equal(-0.174, coef$z[1], tolerance = 1e-3)
    testthat::expect_equal(-0.160, coef$z[3], tolerance = 1e-3)
    testthat::expect_equal(0.236, coef$z[4], tolerance = 1e-3)
    testthat::expect_equal(0.862, coef$p[1], tolerance = 1e-3)
    testthat::expect_equal(0.873, coef$p[3], tolerance = 1e-3)
    testthat::expect_equal(0.813, coef$p[4], tolerance = 1e-3)
})

testthat::test_that('logregbin works with ordered factors', {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)

    N <- 100
    x <- factor(sample(LETTERS[1:3], N, replace=TRUE), ordered = TRUE)
    y <- factor(sample(0:1, N, replace=TRUE), ordered = TRUE)
    df <- data.frame(y=y, x=x)

    refLevels <- list(list(var="y", ref="0"),
                      list(var="x", ref="A"))

    logReg <- jmv::logRegBin(data = df, dep = "y", factors = "x",
                             blocks = list("x"), refLevels = refLevels)

    # Test coefficients table
    coef <- logReg$models[[1]]$coef$asDF
    testthat::expect_equal("x:", coef$term[2])
    testthat::expect_equal("B – A", coef$term[3])
    testthat::expect_equal("C – A", coef$term[4])
    testthat::expect_equal(-0.0606, coef$est[1], tolerance = 1e-3)
    testthat::expect_equal(-0.0824, coef$est[3], tolerance = 1e-3)
    testthat::expect_equal(0.112, coef$est[4], tolerance = 1e-3)
    testthat::expect_equal(0.348, coef$se[1], tolerance = 1e-3)
    testthat::expect_equal(0.515, coef$se[3], tolerance = 1e-3)
    testthat::expect_equal(0.473, coef$se[4], tolerance = 1e-3)
    testthat::expect_equal(-0.174, coef$z[1], tolerance = 1e-3)
    testthat::expect_equal(-0.160, coef$z[3], tolerance = 1e-3)
    testthat::expect_equal(0.236, coef$z[4], tolerance = 1e-3)
    testthat::expect_equal(0.862, coef$p[1], tolerance = 1e-3)
    testthat::expect_equal(0.873, coef$p[3], tolerance = 1e-3)
    testthat::expect_equal(0.813, coef$p[4], tolerance = 1e-3)
})

testthat::test_that('Emmeans work with nuisance parameters (no interactions)', {
    #' Test that nuisance factors are handled correctly in the estimated marginal means
    #' See: https://cran.r-project.org/web/packages/emmeans/vignettes/messy-data.html
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    df <- data.frame(
        dep = sample(0:1, 100, replace=TRUE),
        cov1 = rnorm(100),
        cov2 = rnorm(100),
        factor1 = sample(letters[1:3], 100, replace=TRUE),
        factor2 = sample(LETTERS[1:2], 100, replace=TRUE),
        stringsAsFactors = TRUE
    )

    dep <- "dep"
    covs <- paste0("cov", 1:2)
    factors <- paste0("factor", 1:2)
    blocks = list(as.list(c(covs, factors)))
    refLevels = list(
        list(var="dep", ref="0"),
        list(var=factors[1], ref="a"),
        list(var=factors[2], ref="A")
    )

    r <- jmv::logRegBin(
        df,
        dep = !!dep,
        covs = !!covs,
        factors = !!factors,
        blocks = blocks,
        refLevels = refLevels,
        emMeans = ~ cov1:cov2,
        emmPlots = FALSE,
        emmTables = TRUE
    )

    # Test estimated marginal means
    emmeansTable <- r$models[[1]]$emm[[1]]$emmTable$asDF
    testthat::expect_equal(
        c(-1.149, -1.149, -1.149, -0.08, -0.08, -0.08, 0.988, 0.988, 0.988),
        emmeansTable[['cov2']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(-0.852, 0.116, 1.083, -0.852, 0.116, 1.083, -0.852, 0.116, 1.083),
        emmeansTable[['cov1']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.593, 0.59, 0.587, 0.549, 0.546, 0.543, 0.505, 0.502, 0.499),
        emmeansTable[['prob']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.089, 0.072, 0.088, 0.074, 0.051, 0.073, 0.09, 0.073, 0.091),
        emmeansTable[['se']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.414, 0.445, 0.411, 0.405, 0.446, 0.4, 0.335, 0.362, 0.328),
        emmeansTable[['lower']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.75, 0.721, 0.743, 0.686, 0.643, 0.68, 0.674, 0.641, 0.67),
        emmeansTable[['upper']]
        , tolerance = 1e-3
    )
})

testthat::test_that('Emmeans work with nuisance parameters (with interactions)', {
    #' Test that nuisance factors are handled correctly in the estimated marginal means
    #' When a nuisance factor is included in an interaction it should still be included
    #' in the reference grid.
    #' See: https://cran.r-project.org/web/packages/emmeans/vignettes/messy-data.html
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    df <- data.frame(
        dep = sample(0:1, 100, replace=TRUE),
        cov1 = rnorm(100),
        cov2 = rnorm(100),
        factor1 = sample(letters[1:3], 100, replace=TRUE),
        factor2 = sample(LETTERS[1:2], 100, replace=TRUE),
        stringsAsFactors = TRUE
    )

    dep <- "dep"
    covs <- c("cov1", "cov2")
    factors <- c("factor1", "factor2")
    blocks = list(list("cov1", "cov2", "factor1", "factor2", c("cov1", "factor1")))
    refLevels = list(
        list(var="dep", ref="0"),
        list(var=factors[1], ref="a"),
        list(var=factors[2], ref="A")
    )

    r <- jmv::linReg(
        df,
        dep = !!dep,
        covs = !!covs,
        factors = !!factors,
        blocks = blocks,
        refLevels = refLevels,
        emMeans = ~ cov1:cov2,
        emmPlots = FALSE,
        emmTables = TRUE
    )

    # Test estimated marginal means
    emmeansTable <- r$models[[1]]$emm[[1]]$emmTable$asDF
    testthat::expect_equal(
        c(-1.149, -1.149, -1.149, -0.08, -0.08, -0.08, 0.988, 0.988, 0.988),
        emmeansTable[['cov2']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(-0.852, 0.116, 1.083, -0.852, 0.116, 1.083, -0.852, 0.116, 1.083),
        emmeansTable[['cov1']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.613, 0.589, 0.564, 0.567, 0.542, 0.518, 0.521, 0.496, 0.472),
        emmeansTable[['emmean']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.089, 0.071, 0.088, 0.073, 0.05, 0.074, 0.088, 0.072, 0.091),
        emmeansTable[['se']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.436, 0.447, 0.389, 0.423, 0.442, 0.372, 0.346, 0.352, 0.291),
        emmeansTable[['lower']],
        tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.791, 0.731, 0.74, 0.711, 0.643, 0.664, 0.696, 0.64, 0.652),
        emmeansTable[['upper']],
        tolerance = 1e-3
    )
})

testthat::test_that("Analysis works with global weights", {
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)

    weights <- sample(1:10, 100, replace=TRUE)

    df <- data.frame(
        dep = factor(sample(0:1, 100, replace=TRUE)),
        cov = rnorm(100),
        factor = factor(sample(LETTERS[1:3], 100, replace=TRUE))
    )
    attr(df, "jmv-weights") <- weights

    refLevels = list(list(var="dep", ref="0"), list(var="factor", ref="A"))

    r <- jmv::logRegBin(
        df,
        dep="dep",
        covs="cov",
        factors="factor",
        blocks=list(list("cov", "factor")),
        refLevels=refLevels,
    )

    # Test model fit table
    modelFitTable <- r$modelFit$asDF
    testthat::expect_equal(1, modelFitTable[['model']], tolerance = 1e-3)
    testthat::expect_equal(793.107, modelFitTable[['dev']], tolerance = 1e-3)
    testthat::expect_equal(801.107, modelFitTable[['aic']], tolerance = 1e-3)
    testthat::expect_equal(0.02, modelFitTable[['r2mf']], tolerance = 1e-3)

    # Test model coefficients table
    coefTable <- r$models[[1]]$coef$asDF
    testthat::expect_equal(c(-0.199, -0.251, NA, 0.457, 0.027), coefTable[['est']], tolerance = 1e-3)
    testthat::expect_equal(c(0.14, 0.085, NA, 0.201, 0.21), coefTable[['se']], tolerance = 1e-3)
    testthat::expect_equal(c(-1.418, -2.949, NA, 2.276, 0.128), coefTable[['z']], tolerance = 1e-3)
    testthat::expect_equal(c(0.156, 0.003, NA, 0.023, 0.899), coefTable[['p']], tolerance = 1e-3)
})

testthat::test_that("Analysis adds note when design matrix is singular", {
    # GIVEN a singular data set
    suppressWarnings(RNGversion("3.5.0"))
    set.seed(1337)
    df <- data.frame(
        dep = rep(0:1, times=50),
        var1 = c(sample(letters[2:3], replace=TRUE, 50), rep(letters[1], 50)),
        var2 = c(sample(LETTERS[2:3], replace=TRUE, 50), rep(LETTERS[1], 50))
    )
    refLevels = list(
        list(var="dep", ref="0"), list(var="var1", ref=letters[1]), list(var="var2", ref=LETTERS[1])
    )

    # WHEN a binomial logistic regression is run on this data set
    r <- jmv::logRegBin(
        df,
        dep="dep",
        factors=c("var1", "var2"),
        blocks=list(list("var1", "var2")),
        refLevels=refLevels
    )

    # THEN the coefficients table contains a note informing the user on the singularity of the data
    notes <- r$models[[1]]$coef$notes
    testthat::expect_true("singular" %in% names(notes))
})

testthat::test_that('Model fit table contains sample size footnote', {
    df <- data.frame(
        y = sample(0:1, 11, replace = TRUE),
        x = rnorm(11)
    )

    r <- jmv::logRegBin(
        df,
        dep="y",
        covs="x",
        blocks=list(list("x")),
        refLevels=list(list(var="y", ref="0"))
    )

    testthat::expect_match(r$modelFit$notes$n$note, "N=11")
})

params <- list(
    list(refLevels = list(list(var="dep", ref="c"), list(var="factor", ref="C")), info = "Non-existing reference levels"),
    list(refLevels = NULL, info = "No reference levels"),
    list(refLevels = list(list(var="wrong_factor", ref="A")), info = "Wrong variable name")
)
testthat::test_that('Reference level defaults to first level for faulty reference levels', {
    for (param in params) {
        # GIVEN a dataset with a factor with two levels
        df <- data.frame(
            dep = rep(letters[1:2], length.out=10),
            factor = rep(LETTERS[1:2], length.out=10),
            stringsAsFactors = TRUE
        )

        # WHEN a binomial logtistic regression is fitted with reference level set to a non-existing level
        r <- jmv::logRegBin(
            df,
            dep = "dep",
            factors = "factor",
            blocks = list(list("factor")),
            refLevels = param$refLevels
        )

        # THEN the reference level should default to the first level for the dep variable
        testthat::expect_match(r$models[[1]]$coef$notes$est$note, '"dep = b" vs. "dep = a"', info=param$info)
        # THEN the reference level should default to the first level for the factor
        testthat::expect_match(r$models[[1]]$coef$asDF$term[3], "B – A", info=param$info)
        # AND a warning is added informing the user that the user defined reference level does not
        #   exist and therefore was changed to the first level
        testthat::expect_match(r[[1]]$content, "reference level was not found", info=param$info)
    }
})


testthat::test_that("logRegBin rejects factors with fewer than two observed levels", {
    set.seed(1)
    n <- 40
    dep <- factor(sample(c("no", "yes"), n, replace=TRUE))

    # GIVEN a factor whose second level has no observations left
    f <- factor(rep("a", n), levels=c("a", "b"))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegBin with that factor as a predictor
    # THEN the analysis is rejected naming the factor, rather than failing on contrasts
    testthat::expect_error(
        jmv::logRegBin(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="dep", ref="no"), list(var="f", ref="a"))
        ),
        regexp="'f'.*fewer than two levels with observations",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegBin rejects a dependent variable with fewer than two observed levels", {
    set.seed(1)
    n <- 40

    # GIVEN a dependent variable whose second level has no observations
    dep <- factor(rep("no", n), levels=c("no", "yes"))
    f <- factor(sample(c("a", "b"), n, replace=TRUE))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegBin
    # THEN the analysis is rejected naming the dependent variable
    testthat::expect_error(
        jmv::logRegBin(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="dep", ref="no"), list(var="f", ref="a"))
        ),
        regexp="'dep'.*fewer than two levels with observations",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegBin still runs when a factor has unused levels but two observed", {
    set.seed(1)
    n <- 40
    dep <- factor(sample(c("no", "yes"), n, replace=TRUE))

    # GIVEN a factor with three declared levels of which two have observations
    f <- factor(sample(c("a", "b"), n, replace=TRUE), levels=c("a", "b", "c"))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegBin
    r <- jmv::logRegBin(
        data, dep="dep", factors="f", blocks=list(list("f")),
        refLevels=list(list(var="dep", ref="no"), list(var="f", ref="a"))
    )

    # THEN the analysis runs and estimates the contrast for the observed levels
    testthat::expect_equal("b – a", r$models[[1]]$coef$asDF$term[3])
    testthat::expect_false(is.na(r$models[[1]]$coef$asDF$est[3]))
})

testthat::test_that("logRegBin rejects data with no rows left after missing values", {
    set.seed(1)
    n <- 30

    # GIVEN a covariate whose values are all missing, so no rows survive
    data <- data.frame(dep=factor(sample(c("no", "yes"), n, replace=TRUE)), cov=rep(NA_real_, n))

    # WHEN running logRegBin
    # THEN the analysis is rejected saying the dataset has no rows left
    testthat::expect_error(
        jmv::logRegBin(
            data, dep="dep", covs="cov", blocks=list(list("cov")),
            refLevels=list(list(var="dep", ref="no"))
        ),
        regexp="contains 0 rows",
        ignore.case=TRUE
    )
})

testthat::test_that("logRegBin rejects a dependent variable with more than two levels", {
    set.seed(1)
    n <- 40

    # GIVEN a dependent variable with three levels
    dep <- factor(sample(c("a", "b", "c"), n, replace=TRUE))
    f <- factor(sample(c("x", "y"), n, replace=TRUE))
    data <- data.frame(dep=dep, f=f)

    # WHEN running logRegBin
    # THEN the analysis is rejected, as binomial regression needs two levels
    testthat::expect_error(
        jmv::logRegBin(
            data, dep="dep", factors="f", blocks=list(list("f")),
            refLevels=list(list(var="dep", ref="a"), list(var="f", ref="x"))
        ),
        regexp="more than two levels",
        ignore.case=TRUE
    )
})

testthat::test_that("pseudo-R² and sample size count frequency weights as cases", {
    # GIVEN 30 cases (16 no, 14 yes) stored as 6 rows with frequency weights, so the
    # null deviance is -2 * (16 * log(16/30) + 14 * log(14/30)) = 41.455
    data <- data.frame(
        y = factor(c("no", "yes", "no", "yes", "no", "yes")),
        x = c(0, 0, 1, 1, 2, 2)
    )
    attr(data, "jmv-weights") <- c(8, 2, 6, 4, 2, 8)

    # WHEN fitting the weighted model
    results <- jmv::logRegBin(
        data, dep="y", covs="x", blocks=list(list("x")), pseudoR2=c("r2cs", "r2n", "r2t")
    )

    # THEN the values equal those of the 30 unweighted cases, as given by
    # performance::r2_coxsnell(), r2_nagelkerke() and r2_tjur()
    modelFit <- results$modelFit$asDF
    testthat::expect_equal(modelFit[['dev']], 33.703, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2cs']], 0.2277, tolerance = 1e-3)
    testthat::expect_equal(modelFit[['r2n']], 0.3041, tolerance = 1e-3)
    # Tjur's R² = mean fitted P(yes) for yes (0.596) - for no (0.354)
    testthat::expect_equal(modelFit[['r2t']], 0.2425, tolerance = 1e-3)
    testthat::expect_match(results$modelFit$notes$n$note, "N=30")
})

testthat::test_that("classification and AUC count frequency weights as cases", {
    # GIVEN 30 cases (16 no, 14 yes) stored as 6 rows with frequency weights; the
    # fitted P(yes) is 0.172, 0.456 and 0.772 for x = 0, 1 and 2
    data <- data.frame(
        y = factor(c("no", "yes", "no", "yes", "no", "yes")),
        x = c(0, 0, 1, 1, 2, 2)
    )
    attr(data, "jmv-weights") <- c(8, 2, 6, 4, 2, 8)

    # WHEN requesting the prediction measures with a cut-off of 0.5
    results <- jmv::logRegBin(
        data, dep="y", covs="x", blocks=list(list("x")),
        class=TRUE, acc=TRUE, spec=TRUE, sens=TRUE, auc=TRUE
    )

    # THEN only x = 2 is predicted yes, so no splits 14/2 and yes splits 6/8
    classTable <- results$models[[1]]$pred$class$asDF
    testthat::expect_equal(classTable[['neg[0]']], 14)
    testthat::expect_equal(classTable[['pos[0]']], 2)
    testthat::expect_equal(classTable[['neg[1]']], 6)
    testthat::expect_equal(classTable[['pos[1]']], 8)

    # AND accuracy = 22/30, specificity = 14/16, sensitivity = 8/14, and
    # AUC = (144 concordant + 56 tied / 2) / 224 yes-no pairs
    measures <- results$models[[1]]$pred$measures$asDF
    testthat::expect_equal(measures[['accuracy']], 22 / 30)
    testthat::expect_equal(measures[['spec']], 14 / 16)
    testthat::expect_equal(measures[['sens']], 8 / 14)
    testthat::expect_equal(measures[['auc']], 172 / 224)
})

testthat::test_that("predicted values include cases with a missing dependent variable", {
    # GIVEN 8 cases where case 2 misses the dependent and case 4 misses the covariate
    data <- data.frame(
        y = factor(c("a", NA, "b", "a", "a", "b", "b", "a")),
        x = c(1, 2, 3, NA, 5, 6, 7, 8)
    )

    # WHEN fitting the model on the 6 complete cases and computing predicted values
    options <- jmv:::logRegBinOptions$new(dep="y", covs="x", blocks=list(list("x")))
    analysis <- jmv:::logRegBinClass$new(options=options, data=data)
    analysis$init()
    analysis$run()

    # THEN case 2 gets a prediction, plogis(-0.597 + 0.119 * 2), case 4 is skipped,
    # and the predictions keep the original row numbers
    predicted <- analysis$predicted[[1]]
    testthat::expect_equal(names(predicted), c("1", "2", "3", "5", "6", "7", "8"))
    testthat::expect_equal(unname(predicted[["2"]]), plogis(-0.5966 + 0.1192 * 2), tolerance = 1e-3)
})

testthat::test_that("ROC curve steps through the cutoffs from high to low", {
    # GIVEN two positives (.9, .8) and two negatives (.8, .3), with a tie at .8
    scores <- c(.9, .8, .8, .3)
    labels <- c(1, 1, 0, 0)

    # WHEN the ROC curve is computed
    roc <- jmv:::rocCurve(scores, labels)

    # THEN each cutoff classifies the scores at or above it as positive
    testthat::expect_equal(roc$cutoff, c(Inf, .9, .8, .3))
    testthat::expect_equal(roc$tpr, c(0, .5, 1, 1))
    testthat::expect_equal(roc$fpr, c(0, 0, .5, 1))

    # AND the AUC is the share of positive-negative pairs ranked correctly,
    # ties counting half: (1 + 1 + 0.5 + 1) / 4
    testthat::expect_equal(jmv:::rocAUC(roc), 3.5 / 4)
})

testthat::test_that("ROC curve and AUC use non-integer weights as they are", {
    # GIVEN positives scoring .9 and .4 and negatives scoring .6 and .2,
    # with weights 0.5, 1, 1.5 and 2
    scores <- c(.9, .4, .6, .2)
    labels <- c(1, 1, 0, 0)
    weights <- c(.5, 1, 1.5, 2)

    # WHEN the ROC curve is computed
    roc <- jmv:::rocCurve(scores, labels, weights)

    # THEN the AUC is the weighted share of positive-negative pairs ranked
    # correctly: all pairs weigh (0.5 + 1) * (1.5 + 2) = 5.25, and only
    # (.4, .6) is ranked wrongly, weighing 1 * 1.5
    testthat::expect_equal(jmv:::rocAUC(roc), (5.25 - 1.5) / 5.25)
})

testthat::test_that("AUC uses non-integer frequency weights as they are", {
    # GIVEN the 30 cases above with all weights divided by 4, so some are 0.5
    data <- data.frame(
        y = factor(c("no", "yes", "no", "yes", "no", "yes")),
        x = c(0, 0, 1, 1, 2, 2)
    )
    attr(data, "jmv-weights") <- c(8, 2, 6, 4, 2, 8) / 4

    # WHEN requesting the AUC
    results <- suppressWarnings(jmv::logRegBin(
        data, dep="y", covs="x", blocks=list(list("x")), auc=TRUE
    ))

    # THEN it is unchanged, as scaling all weights doesn't change the
    # share of yes-no pairs ranked correctly (no case is left out)
    measures <- results$models[[1]]$pred$measures$asDF
    testthat::expect_equal(measures[['auc']], 172 / 224)
})

testthat::test_that("model fit table is shown when only Tjur's R2 is requested", {
    # GIVEN a binary logistic regression
    data <- data.frame(
        y = factor(c("a", "b", "a", "b", "a", "b", "b", "a")),
        x = c(1, 2, 3, 4, 5, 6, 7, 8)
    )

    # WHEN Tjur's R2 is the only model fit measure requested
    results <- jmv::logRegBin(
        data, dep="y", covs="x", blocks=list(list("x")),
        dev=FALSE, aic=FALSE, bic=FALSE, modelTest=FALSE, pseudoR2="r2t"
    )

    # THEN the model fit table is visible
    testthat::expect_true(results$modelFit$visible)
})

testthat::test_that("classification table title names the dependent variable", {
    # GIVEN a binary dependent variable called 'outcome'
    data <- data.frame(
        outcome = factor(c("a", "b", "a", "b", "a", "b", "b", "a")),
        x = c(1, 2, 3, 4, 5, 6, 7, 8)
    )

    # WHEN requesting the classification table
    results <- jmv::logRegBin(data, dep="outcome", covs="x", blocks=list(list("x")), class=TRUE)

    # THEN its title includes the variable name
    testthat::expect_equal(results$models[[1]]$pred$class$title, "Classification Table – outcome")
})

# Twenty cases, 9 no and 11 yes, with two covariates and a factor with
# groups of 6 (a), 5 (b) and 9 (c), used by the tests below
#   mean x1 3.095, mean x2 5.5
lbData <- data.frame(
    y = factor(
        c("yes", "no", "no", "no", "yes", "no", "yes", "yes", "no", "yes",
          "no", "yes", "no", "no", "yes", "yes", "yes", "no", "yes", "yes"),
        levels = c("no", "yes")
    ),
    x1 = c(1.2, 2.5, 3.1, 1.8, 4.0, 2.2, 3.6, 2.9, 1.5, 4.4, 3.3, 2.0, 5.1, 2.7, 3.9, 4.6, 3.0, 1.9, 4.8, 3.4),
    x2 = c(3, 5, 4, 6, 7, 2, 5, 8, 4, 6, 3, 7, 6, 5, 9, 4, 6, 8, 7, 5),
    f = factor(c("a", "b", "c", "a", "c", "b", "a", "c", "b", "c", "a", "c", "b", "c", "a", "c", "b", "c", "a", "c"))
)

# y (reference no) on x1, x2 and f (reference a), in one block
runFull <- function(data = lbData, ...) {
    jmv::logRegBin(
        data,
        dep = "y",
        covs = c("x1", "x2"),
        factors = "f",
        blocks = list(list("x1", "x2", "f")),
        refLevels = list(list(var = "y", ref = "no"), list(var = "f", ref = "a")),
        ...
    )
}

testthat::test_that("logRegBin: collinearity statistics with a factor", {
    # GIVEN y on x1, x2 and f
    # WHEN collinearity statistics are requested
    r <- runFull(collin = TRUE)
    collin <- r$models[[1]]$assump$collin

    # THEN a covariate's VIF is still its VIF, as without the factor, and the
    # factor's is the generalized VIF of its 2 dummies
    #   Reference: car::vif(glm(y ~ x1 + x2 + f, binomial)) (GVIF) in car 3.1.5
    testthat::expect_equal(cellValue(collin, 1, "vif"), 1.073219, tolerance = 1e-6)
    testthat::expect_equal(cellValue(collin, 1, "tol"), 1 / 1.073219, tolerance = 1e-6)
    testthat::expect_equal(cellValue(collin, 3, "vif"), 1.188153, tolerance = 1e-6)
})
