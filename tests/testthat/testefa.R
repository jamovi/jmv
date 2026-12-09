# The attitude data of base R: 30 departments rating their supervisor on 7
# items, none missing, used throughout this file. Analyses name the items
# in each call, as jmv reads a bare name as a column.

# Statistics

testthat::test_that("efa: minimum residual extraction", {
    # GIVEN the first 6 items
    # WHEN one factor is extracted by minimum residual (the default)
    r <- jmv::efa(
        attitude, vars = c("rating", "complaints", "privileges", "learning", "raises", "critical"),
        nFactorMethod = "fixed", nFactors = 1, rotation = "none", hideLoadings = 0
    )

    # THEN the loadings are SPSS's unweighted least squares ones
    #   Reference: FACTOR /EXTRACTION ULS in SPSS 31
    testthat::expect_equal(round(r$loadings$asDF$pc1, 4), c(0.8198, 0.8961, 0.5915, 0.7461, 0.7851, 0.2555))
})

testthat::test_that("efa: maximum likelihood extraction", {
    # GIVEN the 7 items
    # WHEN two factors are extracted by maximum likelihood
    r <- jmv::efa(
        attitude, vars = names(attitude),
        nFactorMethod = "fixed", nFactors = 2, extraction = "ml", rotation = "none", hideLoadings = 0
    )

    # THEN the uniquenesses are 1 less SPSS's communalities
    #   Reference: FACTOR /EXTRACTION ML in SPSS 31
    communalities <- c(0.79027229, 0.86766449, 0.35898480, 0.60361657, 0.68226040, 0.10314368, 0.96338401)
    testthat::expect_equal(r$loadings$asDF$uniq, 1 - communalities, tolerance = 1e-5)
})

testthat::test_that("efa: model fit", {
    # GIVEN the 7 items
    # WHEN two factors are extracted by maximum likelihood, with the fit
    r <- jmv::efa(
        attitude, vars = names(attitude),
        nFactorMethod = "fixed", nFactors = 2, extraction = "ml", modelFit = TRUE
    )
    table <- r$modelFit$fit

    # THEN χ² is SPSS's goodness of fit test
    #   Reference: FACTOR /EXTRACTION ML in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "chi"), 5.4742012, tolerance = 1e-5)
    testthat::expect_equal(cellValue(table, 1, "df"), 8)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.70589658, tolerance = 1e-5)

    # AND BIC is χ² - df log(n), RMSEA is 0 as χ² < df, and TLI compares
    # χ² / df with that of the null model, 98.752779 on 21 df, both with
    # Bartlett's correction for 2 factors, (n - 1 - (2p + 5) / 6 - 2k / 3)
    testthat::expect_equal(cellValue(table, 1, "bic"), 5.4742012 - 8 * log(30), tolerance = 1e-5)
    testthat::expect_equal(cellValue(table, 1, "rmsea"), 0)
    null <- 98.752779 * (29 - 19 / 6 - 4 / 3) / (29 - 19 / 6) / 21
    testthat::expect_equal(cellValue(table, 1, "tli"), (null - 5.4742012 / 8) / (null - 1), tolerance = 1e-5)
})

testthat::test_that("efa: factor summary", {
    # GIVEN the 7 items
    # WHEN two factors are extracted by maximum likelihood, with their summary
    r <- jmv::efa(
        attitude, vars = names(attitude),
        nFactorMethod = "fixed", nFactors = 2, extraction = "ml", rotation = "none", factorSummary = TRUE
    )
    summary <- r$factorStats$factorSummary$asDF

    # THEN the sums of squared loadings are SPSS's to 2 decimals (the two ML
    # fits split them slightly differently), and together explain SPSS's
    # 62.418% of the variance of the 7 items
    #   Reference: FACTOR /EXTRACTION ML /ROTATION NOROTATE in SPSS 31
    testthat::expect_equal(round(summary$loadings, 2), c(2.47, 1.90))
    testthat::expect_equal(summary$varProp, summary$loadings / 7 * 100, tolerance = 1e-6)
    testthat::expect_equal(summary$varCum[2], 62.418, tolerance = 1e-4)
})

testthat::test_that("efa: rotations keep the reproduced correlations", {
    none <- jmv::efa(
        attitude, vars = c("rating", "complaints", "privileges", "learning", "raises", "critical"),
        nFactorMethod = "fixed", nFactors = 2, extraction = "ml", rotation = "none", hideLoadings = 0
    )
    L <- as.matrix(none$loadings$asDF[c("pc1", "pc2")])

    for (rotation in c("varimax", "quartimax", "oblimin", "promax", "simplimax")) {
        # GIVEN the first 6 items, two factors extracted by maximum likelihood
        # WHEN they are rotated
        r <- jmv::efa(
            attitude, vars = c("rating", "complaints", "privileges", "learning", "raises", "critical"),
            nFactorMethod = "fixed", nFactors = 2, extraction = "ml", rotation = rotation,
            hideLoadings = 0, factorCor = TRUE
        )

        # THEN the loadings P and factor correlations Phi reproduce the
        # correlations of the unrotated loadings L: P Phi P' = L L'
        P <- as.matrix(r$loadings$asDF[c("pc1", "pc2")])
        phi <- as.numeric(cellValue(r$factorStats$factorCor, 1, "pc2"))
        Phi <- matrix(c(1, phi, phi, 1), 2)
        testthat::expect_equal(unname(P %*% Phi %*% t(P)), unname(L %*% t(L)), tolerance = 1e-4, info = rotation)

        # AND the factors are uncorrelated for an orthogonal rotation
        testthat::expect_equal(phi == 0, rotation %in% c("varimax", "quartimax"), info = rotation)
    }
})

testthat::test_that("efa: factors with an eigenvalue above the threshold", {
    # GIVEN the 7 items, whose common-factor eigenvalues are 3.29, 0.52,
    # 0.17, 0.03 and then negative
    # WHEN the factors are chosen by eigenvalue
    for (minEigen in c(0, 0.5, 1)) {
        r <- jmv::efa(attitude, vars = names(attitude), nFactorMethod = "eigen", minEigen = minEigen, eigen = TRUE)

        # THEN there are as many as the eigenvalues in the table above it
        eigen <- r$eigen$initEigen$asDF$eigen
        nFactors <- sum(grepl("^pc", names(r$loadings$asDF)))
        testthat::expect_equal(nFactors, sum(eigen > minEigen), info = minEigen)
    }
})

# Data handling

testthat::test_that("efa: a case missing a value is left out", {
    # GIVEN the items with rating missing in the first case
    data <- attitude
    data$rating[1] <- NA

    # WHEN two factors are extracted
    r <- jmv::efa(data, vars = names(attitude), nFactorMethod = "fixed", nFactors = 2, extraction = "ml", modelFit = TRUE)

    # THEN the results are those without that case (psych's oblimin starts
    # from random rotations, so the loadings vary in the sixth decimal)
    expected <- jmv::efa(attitude[-1, ], vars = names(attitude), nFactorMethod = "fixed", nFactors = 2, extraction = "ml", modelFit = TRUE)
    testthat::expect_equal(r$loadings$asDF, expected$loadings$asDF, tolerance = 1e-4)
    testthat::expect_equal(r$modelFit$fit$asDF, expected$modelFit$fit$asDF)
})

testthat::test_that("efa: names with spaces, symbols and other scripts", {
    # GIVEN the items with spaces, symbols and non-Latin letters in their names
    data <- attitude
    names(data) <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月", "x 4", "x(5)", "x+6", "x'7")

    # WHEN two factors are extracted with the fit and KMO
    r <- jmv::efa(data, vars = names(data), nFactorMethod = "fixed", nFactors = 2, extraction = "ml", modelFit = TRUE, kmo = TRUE)

    # THEN the rows are named after them, with the values of plain names
    testthat::expect_equal(r$loadings$asDF$name, names(data))
    testthat::expect_equal(cellValue(r$modelFit$fit, 1, "chi"), 5.4742012, tolerance = 1e-5)
    testthat::expect_equal(r$assump$kmo$asDF$name[-1], names(data))
})

# Rejections

testthat::test_that("efa: rejects more factors than items", {
    # GIVEN 2 items
    # WHEN 3 factors are asked for
    # THEN it is rejected
    testthat::expect_error(
        jmv::efa(attitude, vars = c("rating", "complaints"), nFactorMethod = "fixed", nFactors = 3),
        "Number of factors cannot be bigger than number of variables",
        fixed = TRUE
    )
})

testthat::test_that("efa: rejects an eigenvalue threshold no factor reaches", {
    # GIVEN the 7 items, whose largest common-factor eigenvalue is 3.29
    # WHEN factors need an eigenvalue above 4
    # THEN it is rejected
    testthat::expect_error(
        jmv::efa(attitude, vars = names(attitude), nFactorMethod = "eigen", minEigen = 4),
        "No factors have an eigenvalue greater than 4"
    )
})

# Plots

testthat::test_that("efa: scree plot", {
    # GIVEN the 7 items
    # WHEN the scree plot is requested
    r <- jmv::efa(attitude, vars = names(attitude), nFactorMethod = "eigen", screePlot = TRUE)

    # THEN it renders
    expectRenders(r$eigen$screePlot)
})

# Parallel analysis

testthat::test_that("efa: data is only simulated for parallel analysis", {
    # GIVEN 15 personality items
    data <- psych::bfi[1:200, 1:15]

    # WHEN extracting a fixed number of factors
    results <- jmv::efa(data, vars=names(data), nFactorMethod="fixed", nFactors=2, screePlot=TRUE)

    # THEN no simulated eigenvalues are computed, but the observed ones are still plotted
    state <- results$eigen$screePlot$state
    testthat::expect_true(all(is.na(state$eigen[state$type == "Simulations"])))
    testthat::expect_false(anyNA(state$eigen[state$type == "Data"]))
})

testthat::test_that("efa: parallel analysis reuses the simulation from the previous run", {
    # GIVEN a first run of a parallel analysis
    data <- psych::bfi[1:200, 1:10]
    options <- jmv:::efaOptions$new(vars=names(data), nFactorMethod="parallel")
    first <- jmv:::efaClass$new(options=options, data=data)
    first$init()
    first$run()
    previous <- first$results$eigen$state

    # WHEN running again after changing an unrelated option, with the previous state restored
    options <- jmv:::efaOptions$new(vars=names(data), nFactorMethod="parallel", kmo=TRUE)
    second <- jmv:::efaClass$new(options=options, data=data)
    second$init()
    second$results$eigen$setState(previous)
    second$run()

    # THEN the simulated eigenvalues are not drawn again
    testthat::expect_identical(second$results$eigen$state, previous)
})

testthat::test_that("efa: parallel analysis simulates again when the number of cases changed", {
    # GIVEN the state of a run on 200 cases
    data <- psych::bfi[1:200, 1:10]
    options <- jmv:::efaOptions$new(vars=names(data), nFactorMethod="parallel")
    first <- jmv:::efaClass$new(options=options, data=data)
    first$init()
    first$run()
    previous <- first$results$eigen$state

    # WHEN running on 150 cases with that state restored
    second <- jmv:::efaClass$new(options=options, data=data[1:150, ])
    second$init()
    second$results$eigen$setState(previous)
    second$run()

    # THEN a new simulation is stored for the new number of cases
    testthat::expect_false(identical(second$results$eigen$state$simEigenCI, previous$simEigenCI))
    testthat::expect_lte(second$results$eigen$state$simulated[[1]], 150)
})
