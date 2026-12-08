# The Holzinger and Swineford (1939) data, 301 cases with none missing, and
# the three-factor model of Rosseel (2012), used throughout this file.
# Reference values are from Rosseel, Y. (2012). lavaan: An R package for
# structural equation modeling. Journal of Statistical Software, 48(2).
hs <- lavaan::HolzingerSwineford1939
hsFactors <- list(
    list(label = "visual", vars = c("x1", "x2", "x3")),
    list(label = "textual", vars = c("x4", "x5", "x6")),
    list(label = "speed", vars = c("x7", "x8", "x9"))
)

# The model with the first loading of each factor fixed to 1, as in Rosseel
# (2012), with listwise deletion, which leaves plain ML as there is no
# missing data
runMarker <- function(...) {
    jmv::cfa(hs, factors = hsFactors, resCov = list(), constrain = "facInd", miss = "listwise", ...)
}

# Statistics

testthat::test_that("cfa: loadings with the first indicator fixed", {
    # GIVEN the three-factor model, the first loading of each factor fixed
    # WHEN it is fitted
    r <- runMarker()
    table <- r$factorLoadings$asDF

    # THEN the loadings and their SEs are those published
    #   Reference: Rosseel (2012)
    testthat::expect_equal(table$factor, rep(c("visual", "textual", "speed"), each = 3))
    testthat::expect_equal(table$indicator, paste0("x", 1:9))
    testthat::expect_equal(round(table$est, 3), c(1, 0.554, 0.729, 1, 1.113, 0.926, 1, 1.180, 1.082))
    testthat::expect_equal(round(table$se[-c(1, 4, 7)], 3), c(0.100, 0.109, 0.065, 0.055, 0.165, 0.151))
    testthat::expect_equal(table$z, table$est / table$se)

    # AND the fixed loadings are footnoted
    testthat::expect_equal(r$factorLoadings$getCell(rowNo = 1, "est")$footnotes, "fixed parameter")
})

testthat::test_that("cfa: factor covariances with the first indicator fixed", {
    # GIVEN the three-factor model, the first loading of each factor fixed
    # WHEN it is fitted
    r <- runMarker()
    table <- r$factorEst$factorCov$asDF

    # THEN the factor variances and covariances are those published
    #   Reference: Rosseel (2012)
    testthat::expect_equal(table$factor1, c("visual", "visual", "visual", "textual", "textual", "speed"))
    testthat::expect_equal(table$factor2, c("visual", "textual", "speed", "textual", "speed", "speed"))
    testthat::expect_equal(round(table$est, 3), c(0.809, 0.408, 0.262, 0.979, 0.173, 0.384))
    testthat::expect_equal(round(table$se, 3), c(0.145, 0.074, 0.056, 0.112, 0.049, 0.086))
})

testthat::test_that("cfa: factor variances fixed to 1", {
    # GIVEN the three-factor model, with the factor variances fixed (the
    # default)
    # WHEN it is fitted
    r <- jmv::cfa(hs, factors = hsFactors, resCov = list(), miss = "listwise")
    loadings <- r$factorLoadings$asDF
    cov <- r$factorEst$factorCov$asDF

    # THEN each loading is the marker loading times the factor's SD, and the
    # covariances are correlations
    #   Reference: Rosseel (2012), rescaled by hand
    sds <- sqrt(c(0.809316, 0.979491, 0.383748))
    marker <- c(1, 0.553500, 0.729370, 1, 1.113077, 0.926146, 1, 1.179951, 1.081530)
    testthat::expect_equal(loadings$est, marker * rep(sds, each = 3), tolerance = 1e-5)
    testthat::expect_equal(cov$est, c(1, 0.408232 / sds[1] / sds[2], 0.262225 / sds[1] / sds[3], 1, 0.173495 / sds[2] / sds[3], 1), tolerance = 1e-5)
})

testthat::test_that("cfa: CIs of the loadings at 95% and 90%", {
    # GIVEN the three-factor model
    # WHEN the CIs are requested at 95% and 90%
    r95 <- runMarker(ci = TRUE)$factorLoadings$asDF
    r90 <- runMarker(ci = TRUE, ciWidth = 90)$factorLoadings$asDF

    # THEN they are Wald intervals, estimate ± z × SE
    testthat::expect_equal(r95$lower[2], r95$est[2] - qnorm(0.975) * r95$se[2])
    testthat::expect_equal(r95$upper[2], r95$est[2] + qnorm(0.975) * r95$se[2])
    testthat::expect_equal(r90$lower[2], r90$est[2] - qnorm(0.95) * r90$se[2])
    testthat::expect_equal(r90$upper[2], r90$est[2] + qnorm(0.95) * r90$se[2])
})

testthat::test_that("cfa: standardised loadings", {
    # GIVEN the three-factor model
    # WHEN the standardised estimates are requested
    r <- runMarker(stdEst = TRUE)

    # THEN they are those published, the same for either constraint
    #   Reference: Rosseel (2012), Std.all
    std <- c(0.772, 0.424, 0.581, 0.852, 0.855, 0.838, 0.570, 0.723, 0.665)
    testthat::expect_equal(round(r$factorLoadings$asDF$stdEst, 3), std)
    r2 <- jmv::cfa(hs, factors = hsFactors, resCov = list(), miss = "listwise", stdEst = TRUE)
    testthat::expect_equal(round(r2$factorLoadings$asDF$stdEst, 3), std)
})

testthat::test_that("cfa: residual variances and intercepts", {
    # GIVEN the three-factor model, with a free intercept for each indicator
    # WHEN the residual estimates are requested
    r <- runMarker(resCovEst = TRUE, resInterceptEst = TRUE)
    resCov <- r$resEst$resCov$asDF
    resIntercept <- r$resEst$resIntercept$asDF

    # THEN the residual variances are those published
    #   Reference: Rosseel (2012)
    testthat::expect_equal(resCov$var1, paste0("x", 1:9))
    testthat::expect_equal(round(resCov$est, 3), c(0.549, 1.134, 0.844, 0.371, 0.446, 0.356, 0.799, 0.488, 0.566))

    # AND the intercepts are the means, with SE the ML SD over sqrt(n)
    x <- hs[paste0("x", 1:9)]
    testthat::expect_equal(resIntercept$var, paste0("x", 1:9))
    testthat::expect_equal(resIntercept$est, unname(colMeans(x)), tolerance = 1e-6)
    testthat::expect_equal(resIntercept$se, unname(sqrt(apply(x, 2, var) * 300 / 301 / 301)), tolerance = 1e-5)
})

testthat::test_that("cfa: factor means are fixed at 0", {
    # GIVEN the three-factor model, whose mean structure is identified by
    # the factor means
    # WHEN the factor intercepts are requested
    r <- runMarker(factInterceptEst = TRUE)
    table <- r$factorEst$factorIntercept$asDF

    # THEN they are 0, without SE
    testthat::expect_equal(table$factor, c("visual", "textual", "speed"))
    testthat::expect_equal(table$est, c(0, 0, 0))
    testthat::expect_true(all(is.na(table$se)))
})

testthat::test_that("cfa: model test", {
    # GIVEN the three-factor model
    # WHEN it is fitted
    r <- runMarker()

    # THEN the χ² test is the one published
    #   Reference: Rosseel (2012)
    testthat::expect_equal(round(cellValue(r$modelFit$test, 1, "chi"), 3), 85.306)
    testthat::expect_equal(cellValue(r$modelFit$test, 1, "df"), 24)
    testthat::expect_equal(cellValue(r$modelFit$test, 1, "p"), pchisq(85.30552, 24, lower.tail = FALSE), tolerance = 1e-5)
})

testthat::test_that("cfa: fit measures", {
    # GIVEN the three-factor model
    # WHEN the fit measures are requested
    r <- runMarker(fitMeasures = c("cfi", "tli", "rmsea", "aic", "bic"))
    table <- r$modelFit$fitMeasures

    # THEN they are those published, AIC and BIC counting the 9 intercepts
    # that the published model leaves out: 2 × 9, and log(301) × 9
    #   Reference: Rosseel (2012)
    testthat::expect_equal(round(cellValue(table, 1, "cfi"), 3), 0.931)
    testthat::expect_equal(round(cellValue(table, 1, "tli"), 3), 0.896)
    testthat::expect_equal(round(cellValue(table, 1, "rmsea"), 3), 0.092)
    testthat::expect_equal(round(cellValue(table, 1, "rmseaLower"), 3), 0.071)
    testthat::expect_equal(round(cellValue(table, 1, "rmseaUpper"), 3), 0.114)
    testthat::expect_equal(round(cellValue(table, 1, "aic"), 3), 7517.490 + 2 * 9)
    testthat::expect_equal(round(cellValue(table, 1, "bic") - log(301) * 9, 3), 7595.339)
})

testthat::test_that("cfa: SRMR leaves out the saturated means", {
    for (miss in c("listwise", "fiml")) {
        # GIVEN the three-factor model, whose free intercepts fit the means
        # exactly
        # WHEN SRMR is requested
        r <- jmv::cfa(hs, factors = hsFactors, resCov = list(), miss = miss, fitMeasures = "srmr")

        # THEN it is the one published for the covariances alone
        #   Reference: Rosseel (2012)
        testthat::expect_equal(round(cellValue(r$modelFit$fitMeasures, 1, "srmr"), 3), 0.065, info = miss)
    }
})

testthat::test_that("cfa: a residual covariance", {
    # GIVEN the three-factor model, with x7 and x8's residuals correlated
    # WHEN it is fitted
    r <- jmv::cfa(
        hs, factors = hsFactors, resCov = list(list(i1 = "x7", i2 = "x8")),
        constrain = "facInd", miss = "listwise", resCovEst = TRUE
    )

    # THEN χ² falls by about the modification index of x7 ~~ x8 (34.145),
    # on one df fewer
    #   Reference: lavaan 0.6-21, cfa() with x7 ~~ x8 added
    testthat::expect_equal(round(cellValue(r$modelFit$test, 1, "chi"), 3), 53.272)
    testthat::expect_equal(cellValue(r$modelFit$test, 1, "df"), 23)

    # AND the covariance is in the residual table
    resCov <- r$resEst$resCov$asDF
    row <- which(resCov$var1 == "x7" & resCov$var2 == "x8")
    testthat::expect_length(row, 1)
    testthat::expect_true(resCov$est[row] > 0)
})

testthat::test_that("cfa: residual correlations", {
    # GIVEN the three-factor model
    # WHEN the residual correlations are requested
    r <- runMarker(corRes = TRUE)
    table <- r$modelPerformance$corRes

    # THEN each is the observed correlation less the implied one, which for
    # two indicators of a factor is the product of their standardised
    # loadings
    x1 <- jmvcore::toB64("x1")
    x2 <- jmvcore::toB64("x2")
    testthat::expect_equal(cellValue(table, 1, x2), cor(hs$x1, hs$x2) - 0.771880 * 0.423601, tolerance = 1e-5)
    testthat::expect_equal(cellValue(table, 1, x1), "")
})

testthat::test_that("cfa: large residual correlations are highlighted", {
    # GIVEN the three-factor model, with residual correlations of -0.140 for
    # x1 and x7 and -0.030 for x1 and x2
    # WHEN they are highlighted above 0.1
    r <- runMarker(corRes = TRUE, hlCorRes = 0.1)
    table <- r$modelPerformance$corRes

    # THEN x1 and x7 is highlighted and x1 and x2 isn't
    testthat::expect_equal(table$getCell(rowNo = 1, jmvcore::toB64("x7"))$format, jmvcore::Cell.NEGATIVE)
    testthat::expect_equal(table$getCell(rowNo = 1, jmvcore::toB64("x2"))$format, 0)
})

testthat::test_that("cfa: modification indices", {
    # GIVEN the three-factor model
    # WHEN the modification indices are requested
    r <- runMarker(mi = TRUE)
    loadings <- r$modelPerformance$modIndices$factorLoadingsMod
    resCov <- r$modelPerformance$modIndices$resCovMod

    # THEN the largest are those published, for visual =~ x9 and x7 ~~ x8
    #   Reference: Rosseel (2012)
    testthat::expect_equal(round(cellValue(loadings, 9, jmvcore::toB64("visual")), 3), 36.411)
    testthat::expect_equal(round(cellValue(resCov, 7, jmvcore::toB64("x8")), 3), 34.145)

    # AND the loadings already in the model have none
    testthat::expect_equal(cellValue(loadings, 1, jmvcore::toB64("visual")), "")
})

testthat::test_that("cfa: large modification indices are highlighted", {
    # GIVEN the three-factor model, where visual =~ x9 has an index of 36.4
    # and textual =~ x2 of 0.017
    # WHEN they are highlighted above 3
    r <- runMarker(mi = TRUE, hlMI = 3)
    table <- r$modelPerformance$modIndices$factorLoadingsMod

    # THEN visual =~ x9 is highlighted and textual =~ x2 isn't
    testthat::expect_equal(table$getCell(rowNo = 9, jmvcore::toB64("visual"))$format, jmvcore::Cell.NEGATIVE)
    testthat::expect_equal(table$getCell(rowNo = 2, jmvcore::toB64("textual"))$format, 0)
})

# Data handling

testthat::test_that("cfa: missing values with listwise deletion", {
    # GIVEN the data with x1 missing in the first 20 cases
    data <- hs
    data$x1[1:20] <- NA

    # WHEN the model is fitted with listwise deletion
    r <- jmv::cfa(data, factors = hsFactors, resCov = list(), miss = "listwise")

    # THEN it is the model of the other 281 cases
    expected <- jmv::cfa(hs[-(1:20), ], factors = hsFactors, resCov = list(), miss = "listwise")
    testthat::expect_equal(r$factorLoadings$asDF, expected$factorLoadings$asDF)
})

testthat::test_that("cfa: missing values with full information ML", {
    # GIVEN the data with x1 missing in the first 20 cases
    data <- hs
    data$x1[1:20] <- NA

    # WHEN the model is fitted with FIML (the default)
    r <- jmv::cfa(data, factors = hsFactors, resCov = list(), constrain = "facInd")

    # THEN all 301 cases are used
    #   Reference: lavaan 0.6-21, cfa(missing = "ml")
    model <- "visual =~ x1 + x2 + x3\n textual =~ x4 + x5 + x6\n speed =~ x7 + x8 + x9"
    fit <- lavaan::cfa(model, data, missing = "ml")
    est <- lavaan::parameterEstimates(fit)
    testthat::expect_equal(r$factorLoadings$asDF$est, est$est[est$op == "=~"], tolerance = 1e-6)
    testthat::expect_equal(r$factorLoadings$asDF$se[-c(1, 4, 7)], est$se[est$op == "=~"][-c(1, 4, 7)], tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit$test, 1, "chi"), lavaan::fitMeasures(fit, "chisq")[[1]], tolerance = 1e-6)
})

testthat::test_that("cfa: names with spaces, symbols and other scripts", {
    # GIVEN the data with spaces, symbols and non-Latin letters in the
    # indicator and factor names
    data <- hs[paste0("x", 1:9)]
    newNames <- c("my scöre~ツ", "y^2 * ш", "cov-1 / 月", "x 4", "x(5)", "x+6", "x.7", "x'8", "x9 ш")
    names(data) <- newNames
    factors <- list(
        list(label = "the gröup: a+b", vars = newNames[1:3]),
        list(label = "f (月)", vars = newNames[4:6]),
        list(label = "speed", vars = newNames[7:9])
    )

    # WHEN the model is fitted with a residual covariance, the residual
    # correlations and the modification indices
    run <- function(data, factors, resCov) {
        jmv::cfa(
            data, factors = factors, resCov = list(resCov),
            constrain = "facInd", miss = "listwise", corRes = TRUE, mi = TRUE
        )
    }
    r <- run(data, factors, list(i1 = "x.7", i2 = "x'8"))

    # THEN the results are named after them
    loadings <- r$factorLoadings$asDF
    testthat::expect_equal(loadings$factor[c(1, 4)], c("the gröup: a+b", "f (月)"))
    testthat::expect_equal(loadings$indicator, newNames)

    # AND they are those with plain names
    plain <- run(hs, hsFactors, list(i1 = "x7", i2 = "x8"))
    testthat::expect_equal(loadings$est, plain$factorLoadings$asDF$est)
    testthat::expect_equal(round(cellValue(r$modelFit$test, 1, "chi"), 3), 53.272)
    testthat::expect_equal(
        cellValue(r$modelPerformance$corRes, 1, jmvcore::toB64("y^2 * ш")),
        cellValue(plain$modelPerformance$corRes, 1, jmvcore::toB64("x2"))
    )
    testthat::expect_equal(
        cellValue(r$modelPerformance$modIndices$factorLoadingsMod, 9, jmvcore::toB64("the gröup: a+b")),
        cellValue(plain$modelPerformance$modIndices$factorLoadingsMod, 9, jmvcore::toB64("visual"))
    )
})

# Rejections

testthat::test_that("cfa: rejects an indicator with no variance", {
    # GIVEN x2 that is 5 in every case
    data <- hs
    data$x2 <- 5

    # WHEN the model is fitted
    # THEN it is rejected, naming x2
    testthat::expect_error(
        jmv::cfa(data, factors = hsFactors, resCov = list()),
        "Variable 'x2' has no variance"
    )
})

testthat::test_that("cfa: rejects an indicator with infinite values", {
    # GIVEN x2 with an infinite value
    data <- hs
    data$x2[4] <- Inf

    # WHEN the model is fitted
    # THEN it is rejected, naming x2 and the infinite value
    testthat::expect_error(
        jmv::cfa(data, factors = hsFactors, resCov = list()),
        "Variable 'x2' contains infinite values",
        fixed = TRUE
    )
})

testthat::test_that("cfa: rejects a model that doesn't converge", {
    # GIVEN 10 cases of 20 variables, more variables than cases
    data <- as.data.frame(outer(1:10, 1:20, function(i, j) ((i * 7 + j * 13) %% 11) - 5))
    names(data) <- paste0("w", 1:20)

    # WHEN one factor is fitted to all of them
    # THEN it is rejected as a model error
    testthat::expect_error(
        jmv::cfa(data, factors = list(list(label = "f", vars = names(data))), resCov = NULL),
        class = exceptions$modelError
    )
})

# Plots

testthat::test_that("cfa: path diagram", {
    # GIVEN the three-factor model
    # WHEN the path diagram is requested
    r <- runMarker(pathDiagram = TRUE)

    # THEN it renders
    expectRenders(r$pathDiagram)
})

testthat::test_that("cfa: path diagram shows the fitted loadings and covariances", {
    # GIVEN two factors, one indicator loading on both, and a residual covariance
    data <- lavaan::HolzingerSwineford1939
    factors <- list(
        list(label="Visual", vars=c("x1", "x2", "x3")),
        list(label="Textual", vars=c("x4", "x5", "x6", "x3"))
    )

    # WHEN the path diagram is requested
    options <- jmv:::cfaOptions$new(
        factors=factors, resCov=list(list(i1="x1", i2="x4")), pathDiagram=TRUE
    )
    analysis <- jmv:::cfaClass$new(options=options, data=data)
    analysis$init()
    analysis$run()
    image <- analysis$results$pathDiagram

    # THEN its state lists the loadings and covariances with their real names
    testthat::expect_equal(
        image$state$loadings,
        data.frame(
            lhs=c(rep("Visual", 3), rep("Textual", 4)),
            rhs=c("x1", "x2", "x3", "x4", "x5", "x6", "x3")
        )
    )
    testthat::expect_equal(
        image$state$covs,
        data.frame(lhs=c("x1", "Visual"), rhs=c("x4", "Textual"))
    )

    # AND the image is sized for six indicator rows, and draws without error
    testthat::expect_equal(image$height, 70 * (6 + 0.2))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    plot <- jmv:::plotPathDiagram(image$state$loadings, image$state$covs, theme$ggtheme, theme$theme)
    testthat::expect_s3_class(plot, "ggplot")
    testthat::expect_silent(ggplot2::ggplot_build(plot))
})

testthat::test_that("cfa: path diagram joins neighbouring factors with straight arrows", {
    # GIVEN three correlated factors, one below the other
    loadings <- data.frame(
        lhs=rep(c("A", "B", "C"), each=3),
        rhs=paste0("x", 1:9)
    )
    covs <- data.frame(lhs=c("A", "B", "A"), rhs=c("B", "C", "C"))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the path diagram is drawn
    p <- jmv:::plotPathDiagram(loadings, covs, theme$ggtheme[[1]], theme$theme)
    layout <- jmv:::pathDiagramLayout(loadings, covs)
    layers <- function(geom) Filter(function(l) inherits(l$geom, geom), p$layers)

    # THEN A-B and B-C are straight double arrows, down from one factor to the next
    both <- Filter(function(l) identical(l$geom_params$arrow$ends, 3L), layers("GeomSegment"))
    testthat::expect_length(both, 1)
    straight <- both[[1]]$data
    testthat::expect_equal(nrow(straight), 2)
    testthat::expect_equal(straight$x, rep(layout$facX, 2))
    testthat::expect_equal(straight$xend, rep(layout$facX, 2))

    # AND only A-C, which passes B, is curved
    testthat::expect_equal(length(unique(layers("GeomPath")[[1]]$data$id)), 1)
})

testthat::test_that("cfa: path diagram arrows stop at the box's border instead of entering it", {
    # GIVEN one factor and its indicators
    loadings <- data.frame(lhs="F", rhs=c("x1", "x2", "x3"))
    covs <- data.frame(lhs="x1", rhs="x3")
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the path diagram is drawn
    p <- jmv:::plotPathDiagram(loadings, covs, theme$ggtheme[[1]], theme$theme)
    layout <- jmv:::pathDiagramLayout(loadings, covs)
    layer <- function(geom) Filter(function(l) inherits(l$geom, geom), p$layers)[[1]]

    # THEN the loadings end a line's width (1.28 pt, at 70 pt a unit)
    # right of the boxes, and the residual covariance as far left
    gap <- 0.6 * ggplot2::.pt * 0.75 / 70
    testthat::expect_equal(layer("GeomSegment")$data$xend, rep(layout$boxW + gap, 3))
    testthat::expect_equal(layer("GeomPath")$data$x[1], -layout$boxW - gap)
})

testthat::test_that("cfa: path diagram labels are the size of the theme's axis text", {
    # GIVEN one factor and its indicators
    loadings <- data.frame(lhs="F", rhs=c("x1", "x2", "x3"))
    covs <- data.frame(lhs=character(), rhs=character())
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    ggtheme <- theme$ggtheme[[1]]

    # WHEN the path diagram is drawn
    p <- jmv:::plotPathDiagram(loadings, covs, ggtheme, theme$theme)

    # THEN its labels are as large as the theme's axis text
    text <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)[[1]]
    testthat::expect_equal(text$aes_params$size * ggplot2::.pt, ggplot2::calc_element("axis.text.x", ggtheme)$size)
})

testthat::test_that("cfa: path diagram has its final size before the model is fitted", {
    # GIVEN three factors, one indicator loading on two, and a residual covariance
    data <- lavaan::HolzingerSwineford1939
    options <- jmv:::cfaOptions$new(
        factors=list(
            list(label="Visual", vars=c("x1", "x2", "x3")),
            list(label="Textual", vars=c("x4", "x5", "x6", "x3")),
            list(label="Speed", vars=c("x7", "x8", "x9"))
        ),
        resCov=list(list(i1="x1", i2="x4")), pathDiagram=TRUE
    )
    size <- function(run) {
        analysis <- jmv:::cfaClass$new(options=options, data=data)
        analysis$init()
        if (run)
            analysis$run()
        c(analysis$results$pathDiagram$width, analysis$results$pathDiagram$height)
    }

    # WHEN the analysis is only set up, and when the model is fitted
    # THEN the diagram's size is the same, so it doesn't jump when fitted
    testthat::expect_equal(size(run=FALSE), size(run=TRUE))
})

# Notices

testthat::test_that("cfa: lavaan warnings are shown in a notice", {
    # GIVEN only 15 cases, for which lavaan estimates negative residual variances
    data <- lavaan::HolzingerSwineford1939[1:15, ]

    # WHEN fitting a two-factor model
    results <- jmv::cfa(
        data,
        factors=list(
            list(label="visual", vars=c("x1", "x2", "x3")),
            list(label="textual", vars=c("x4", "x5", "x6"))
        ),
        resCov=NULL
    )

    # THEN a (plain) warning notice above the results passes on lavaan's warning
    notice <- results[[1]]
    testthat::expect_equal(notice$name, "lavaanWarning")
    testthat::expect_equal(notice$type, jmvcore::NoticeType$WARNING)
    content <- gsub("[[:space:]]+", " ", notice$asString())
    testthat::expect_match(content, "results may be unreliable")
    testthat::expect_match(content, "variances are negative")
})

testthat::test_that("cfa: gives results for an unidentified model instead of crashing", {
    # GIVEN two factors on exactly the same three indicators (not identified)
    data <- lavaan::HolzingerSwineford1939[, c("x1", "x2", "x3")]
    factors <- list(
        list(label="F1", vars=c("x1", "x2", "x3")),
        list(label="F2", vars=c("x1", "x2", "x3"))
    )

    for (mi in c(FALSE, TRUE)) {
        # WHEN the analysis runs, with and without modification indices
        r <- jmv::cfa(data=data, factors=factors, resCov=list(), mi=mi)

        # THEN the loadings are shown, with a notice instead of an error
        notices <- Filter(function(x) inherits(x, "Notice"), r$items)
        contents <- sapply(notices, function(x) x$content)
        testthat::expect_equal(nrow(r$factorLoadings$asDF), 6)
        testthat::expect_true(any(grepl("not identified", contents)))
        testthat::expect_equal(
            any(grepl("modification indices could not be computed", contents)), mi
        )

        # AND each notice is a plain warning with its own name
        names <- sapply(notices, function(x) x$name)
        testthat::expect_equal(anyDuplicated(names), 0)
        testthat::expect_true(all(sapply(notices, function(x) x$type) == jmvcore::NoticeType$WARNING))
    }
})
