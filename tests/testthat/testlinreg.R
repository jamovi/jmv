# Twelve cases with two correlated covariates (r = 0.6664788) and a factor
# with groups of 4 (a), 3 (b) and 5 (c), used throughout this file
#   mean x1 4.75 (SD 2.3979158), mean x2 3.1 (SD 1.1433603),
#   SD y 2.1436835, total SS 50.549167
lrData <- data.frame(
    y = c(3.2, 4.1, 5.0, 4.4, 6.3, 5.9, 7.8, 6.1, 8.4, 9.0, 7.7, 10.2),
    x1 = c(1, 2, 2.5, 3, 4, 4.5, 5, 5.5, 6, 7, 7.5, 9),
    x2 = c(2.1, 1.5, 3.0, 2.2, 2.8, 4.1, 3.3, 2.0, 4.6, 3.9, 2.5, 5.2),
    f = factor(c("a", "b", "c", "a", "c", "b", "a", "c", "b", "c", "a", "c"))
)

# y on x1, x2 and f (reference a), in one block
runFull <- function(data = lrData, ...) {
    jmv::linReg(
        data,
        dep = "y",
        covs = c("x1", "x2"),
        factors = "f",
        blocks = list(list("x1", "x2", "f")),
        refLevels = list(list(var = "f", ref = "a")),
        ...
    )
}

# Statistics

testthat::test_that("linReg: coefficients, their se, t and p", {
    # GIVEN y on x1, x2 and f
    # WHEN the regression is run
    r <- runFull()
    coef <- r$models[[1]]$coef

    # THEN the rows are the intercept, x1, x2, a heading for f and its levels
    # against a, with SPSS's values
    #   Reference: REGRESSION /DEPENDENT y /METHOD=ENTER x1 x2 fb fc in SPSS 31
    testthat::expect_equal(coef$asDF$term, c("Intercept", "x1", "x2", "f:", "b – a", "c – a"))
    testthat::expect_equal(cellValue(coef, 1, "est"), 1.6548300, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "est"), 0.6534139, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "se"), 0.1197473, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "t"), 5.4566050, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "p"), 0.0009492943, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 5, "est"), -0.1626479, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 5, "se"), 0.5547063, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 6, "p"), 0.8415305, tolerance = 1e-6)
})

testthat::test_that("linReg: CI of the coefficients at 95% and 90%", {
    # GIVEN y on x1, x2 and f
    # WHEN CIs at 95% and 90% are requested
    r95 <- runFull(ci = TRUE)
    r90 <- runFull(ci = TRUE, ciWidth = 90)

    # THEN they match SPSS's
    #   Reference: REGRESSION /STATISTICS CI(95) and CI(90) in SPSS 31
    testthat::expect_equal(cellValue(r95$models[[1]]$coef, 3, "lower"), -0.04319856, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r95$models[[1]]$coef, 3, "upper"), 1.1717829, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r90$models[[1]]$coef, 3, "lower"), 0.07755990, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r90$models[[1]]$coef, 3, "upper"), 1.0510244, tolerance = 1e-6)
})

testthat::test_that("linReg: standardized estimates of covariates", {
    # GIVEN y on x1, x2 and f
    # WHEN standardized estimates and their CI are requested
    r <- runFull(stdEst = TRUE, ciStdEst = TRUE)
    coef <- r$models[[1]]$coef

    # THEN a covariate's is its estimate times SD x / SD y
    #   x1: 0.6534139 * 2.3979158 / 2.1436835 = 0.7309062
    #   CI: 0.3702564 and 0.9365713, times 2.3979158 / 2.1436835
    #   Reference: REGRESSION ... (Beta) in SPSS 31
    testthat::expect_equal(cellValue(coef, 2, "stdEst"), 0.7309062, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "stdEstLower"), 0.4141674, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "stdEstUpper"), 1.0476450, tolerance = 1e-6)

    # AND the intercept's is left empty
    testthat::expect_equal(cellValue(coef, 1, "stdEst"), "")
})

testthat::test_that("linReg: standardized estimates of factor levels", {
    # GIVEN y on x1, x2 and f
    # WHEN standardized estimates are requested
    r <- runFull(stdEst = TRUE)

    # THEN a level's is its estimate divided by SD y; the 0/1 dummy isn't
    # standardized, as SPSS does (which gives -0.0343149)
    #   b - a: -0.1626479 / 2.1436835 = -0.07587309
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 5, "stdEst"), -0.07587309, tolerance = 1e-6)
})

testthat::test_that("linReg: model fit", {
    # GIVEN y on x1, x2 and f
    # WHEN every fit measure and the overall model test are requested
    r <- runFull(r2Adj = TRUE, aic = TRUE, bic = TRUE, rmse = TRUE, modelTest = TRUE)

    # THEN R, R², adjusted R², F, df and p match SPSS
    #   Reference: REGRESSION /STATISTICS R ANOVA in SPSS 31
    testthat::expect_equal(cellValue(r$modelFit, 1, "r"), 0.9688117, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2"), 0.9385961, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2Adj"), 0.9035081, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "f"), 26.749811, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "df1"), 4)
    testthat::expect_equal(cellValue(r$modelFit, 1, "df2"), 7)
    testthat::expect_equal(cellValue(r$modelFit, 1, "p"), 0.0002458362, tolerance = 1e-6)

    # AND RMSE, AIC and BIC follow from the residual SS of 3.1039168 with
    # n = 12 and 6 parameters (5 coefficients and the residual variance)
    #   RMSE = sqrt(3.1039168 / 12) = 0.5085860
    #   AIC = 12 log(2 pi) + 12 log(3.1039168 / 12) + 12 + 2 * 6 = 29.827623
    #   BIC = the same with log(12) * 6 for 2 * 6 = 32.737063
    testthat::expect_equal(cellValue(r$modelFit, 1, "rmse"), 0.5085860, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "aic"), 29.827623, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "bic"), 32.737063, tolerance = 1e-6)
})

testthat::test_that("linReg: blocks and the model comparison", {
    # GIVEN x1 in block 1, and x2 and f added in block 2
    # WHEN the regression is run
    r <- jmv::linReg(
        lrData,
        dep = "y",
        covs = c("x1", "x2"),
        factors = "f",
        blocks = list(list("x1"), list("x2", "f")),
        refLevels = list(list(var = "f", ref = "a")),
        modelTest = TRUE
    )

    # THEN there is a row per model
    #   Reference: REGRESSION /METHOD=ENTER x1 /METHOD=ENTER x2 fb fc in SPSS 31
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2"), 0.8910483, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "f"), 81.783790, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 2, "r2"), 0.9385961, tolerance = 1e-6)

    # AND the comparison tests the change in R²
    #   Reference: REGRESSION /STATISTICS CHANGE in SPSS 31
    testthat::expect_equal(cellValue(r$modelComp, 1, "r2"), 0.04754778, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "f"), 1.8068038, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df1"), 3)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df2"), 7)
    testthat::expect_equal(cellValue(r$modelComp, 1, "p"), 0.2336165, tolerance = 1e-6)

    # AND each model has its own coefficients
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.8438735, tolerance = 1e-6)
})

testthat::test_that("linReg: ANOVA test with type 3 sums of squares", {
    # GIVEN y on x1, x2 and f
    # WHEN the ANOVA test is requested
    r <- runFull(anova = TRUE)
    anova <- r$models[[1]]$anova

    # THEN each term is tested after the others
    #   Reference: UNIANOVA y BY f WITH x1 x2 /DESIGN=x1 x2 f in SPSS 31
    testthat::expect_equal(anova$asDF$term, c("x1", "x2", "f", "Residuals"))
    testthat::expect_equal(cellValue(anova, 3, "ss"), 0.1135385, tolerance = 1e-6)
    testthat::expect_equal(cellValue(anova, 3, "df"), 2)
    testthat::expect_equal(cellValue(anova, 3, "F"), 0.1280269, tolerance = 1e-6)
    testthat::expect_equal(cellValue(anova, 3, "p"), 0.8818433, tolerance = 1e-6)
    testthat::expect_equal(cellValue(anova, 4, "ss"), 3.1039168, tolerance = 1e-6)
})

testthat::test_that("linReg: weights", {
    # GIVEN cases weighted 1, 2, 1, 1.5, 0.5, 1, 2, 1, 1, 0.5, 1.5 and 1
    data <- lrData
    attr(data, "jmv-weights") <- c(1, 2, 1, 1.5, 0.5, 1, 2, 1, 1, 0.5, 1.5, 1)

    # WHEN the regression is run
    r <- runFull(data)

    # THEN it is a weighted least squares fit
    #   Reference: REGRESSION /REGWGT=w in SPSS 31
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.6402310, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "se"), 0.1273484, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 6, "est"), -0.1183310, tolerance = 1e-6)
})

testthat::test_that("linReg: weights from the weights option", {
    # GIVEN the same weights as a variable called w
    data <- lrData
    data$w <- c(1, 2, 1, 1.5, 0.5, 1, 2, 1, 1, 0.5, 1.5, 1)

    # WHEN the regression is run with weights = "w"
    r <- runFull(data, weights = "w")

    # THEN the fit is the same weighted fit
    #   Reference: REGRESSION /REGWGT=w in SPSS 31
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.6402310, tolerance = 1e-6)

    # AND a note names the weights
    testthat::expect_equal(r$models[[1]]$coef$notes$weights$note, "Weighted by 'w'")
})

testthat::test_that("linReg: intercept as the grand mean", {
    # GIVEN y on f only, with group means a 5.775, b 6.133333 and c 7.32
    # WHEN the intercept is set to the grand mean
    r <- jmv::linReg(
        lrData, dep = "y", factors = "f", blocks = list(list("f")),
        refLevels = list(list(var = "f", ref = "a")), intercept = "grandMean"
    )
    coef <- r$models[[1]]$coef

    # THEN it is the mean of the group means, (5.775 + 6.133333 + 7.32) / 3
    testthat::expect_equal(cellValue(coef, 1, "est"), 6.409444, tolerance = 1e-6)

    # AND the levels are still compared with the reference: 6.133333 - 5.775
    testthat::expect_equal(cellValue(coef, 3, "est"), 0.3583333, tolerance = 1e-6)

    # AND a footnote says so
    testthat::expect_equal(coef$footnotes, "Represents grand mean")
})

testthat::test_that("linReg: reference level", {
    # GIVEN y on f only
    # WHEN c is the reference level
    r <- jmv::linReg(
        lrData, dep = "y", factors = "f", blocks = list(list("f")),
        refLevels = list(list(var = "f", ref = "c"))
    )
    coef <- r$models[[1]]$coef

    # THEN the intercept is c's mean and the other levels are compared with it
    #   a - c: 5.775 - 7.32 = -1.545
    testthat::expect_equal(cellValue(coef, 1, "est"), 7.32)
    testthat::expect_equal(coef$asDF$term[3], "a – c")
    testthat::expect_equal(cellValue(coef, 3, "est"), -1.545)
})

testthat::test_that("linReg: marginal means of a factor", {
    # GIVEN y on x1, x2 and f
    # WHEN the marginal means of f are requested
    r <- runFull(emMeans = ~f, emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable

    # THEN they are at the covariates' means
    #   Reference: UNIANOVA ... /EMMEANS=TABLES(f) WITH(x1=MEAN x2=MEAN) in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "emmean"), 6.5078517, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "se"), 0.3511595, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 2, "lower"), 5.3820378, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 3, "upper"), 7.3327625, tolerance = 1e-6)
})

testthat::test_that("linReg: marginal means of a covariate average over the factor's levels", {
    # GIVEN y on x1, x2 and f
    # WHEN the marginal means of x1 are requested
    r <- runFull(emMeans = ~x1, emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable

    # THEN they are at x1's mean - 1 SD, mean and mean + 1 SD, with x2 at its
    # mean and f's levels weighted equally
    #   at 4.75: 1.65483 + 0.6534139 * 4.75 + 0.5642922 * 3.1
    #            + (0 - 0.1626479 + 0.0987447) / 3 = 6.4865506
    testthat::expect_equal(cellValue(table, 1, "x1"), 4.75 - 2.3979158, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "emmean"), 4.9197191, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 2, "emmean"), 6.4865506, tolerance = 1e-6)
})

testthat::test_that("linReg: marginal means of a covariate when a factor interacts with another covariate", {
    # GIVEN y on x1, x2, f and x1 x f
    # WHEN the marginal means of x2 are requested
    r <- jmv::linReg(
        lrData,
        dep = "y",
        covs = c("x1", "x2"),
        factors = "f",
        blocks = list(list("x1", "x2", "f", c("x1", "f"))),
        refLevels = list(list(var = "f", ref = "a")),
        emMeans = ~x2,
        emmTables = TRUE
    )

    # THEN f's levels are still weighted equally, each with its own slope of
    # x1 at x1's mean
    #   coefficients from lm(y ~ x1 + x2 + f + x1:f) in R 4.6.0: 1.0477965,
    #   x1 0.6981794, x2 0.7315697, fb 0.7147550, fc 0.6641904,
    #   x1:fb -0.2461526, x1:fc -0.1383031
    #   at x2 = 3.1 + 1.1433603: the mean over a, b and c = 7.3193894
    table <- r$models[[1]]$emm[[1]]$emmTable
    testthat::expect_equal(cellValue(table, 3, "emmean"), 7.3193894, tolerance = 1e-6)
})

testthat::test_that("linReg: marginal means of two covariates when one has two values", {
    # GIVEN y on x1 and z, which is only ever 0 or 1
    data <- lrData
    data$z <- c(0, 1, 0, 1, 1, 0, 1, 0, 1, 1, 0, 1)

    # WHEN the marginal means of x1 x z are requested
    r <- jmv::linReg(data, dep = "y", covs = c("x1", "z"), blocks = list(list("x1", "z")), emMeans = ~x1:z, emmTables = TRUE)
    table <- r$models[[1]]$emm[[1]]$emmTable

    # THEN z also gets its mean and mean +- 1 SD, so there are 3 x 3 rows
    testthat::expect_equal(nrow(table$asDF), 9)

    # AND at both means the prediction is the mean of y, 78.1 / 12
    testthat::expect_equal(cellValue(table, 5, "emmean"), 78.1 / 12, tolerance = 1e-6)
})

# Assumption checks

testthat::test_that("linReg: Durbin-Watson statistic", {
    # GIVEN y on x1, x2 and f
    # WHEN the Durbin-Watson test is requested
    r <- runFull(durbin = TRUE)
    durbin <- r$models[[1]]$assump$durbin

    # THEN DW and the lag 1 autocorrelation of the residuals are given
    #   Reference: REGRESSION /RESIDUALS DURBIN in SPSS 31
    testthat::expect_equal(cellValue(durbin, 1, "dw"), 3.1038934, tolerance = 1e-6)
    #   sum(e[-1] * e[-12]) / sum(e^2) = -0.5876886
    testthat::expect_equal(cellValue(durbin, 1, "autoCor"), -0.5876886, tolerance = 1e-6)
})

testthat::test_that("linReg: collinearity statistics without factors", {
    # GIVEN y on x1 and x2, which correlate 0.6664788
    # WHEN collinearity statistics are requested
    r <- jmv::linReg(lrData, dep = "y", covs = c("x1", "x2"), blocks = list(list("x1", "x2")), collin = TRUE)
    collin <- r$models[[1]]$assump$collin

    # THEN VIF is 1 / (1 - 0.6664788^2) = 1.799189, and tolerance its inverse
    testthat::expect_equal(cellValue(collin, 1, "vif"), 1.799189, tolerance = 1e-6)
    testthat::expect_equal(cellValue(collin, 1, "tol"), 1 / 1.799189, tolerance = 1e-6)
})

testthat::test_that("linReg: collinearity statistics with a factor", {
    # GIVEN y on x1, x2 and f
    # WHEN collinearity statistics are requested
    r <- runFull(collin = TRUE)
    collin <- r$models[[1]]$assump$collin

    # THEN a covariate's VIF is still its VIF, as without the factor
    #   Reference: REGRESSION /STATISTICS COLLIN TOL in SPSS 31
    testthat::expect_equal(cellValue(collin, 1, "vif"), 2.0454091, tolerance = 1e-6)
    testthat::expect_equal(cellValue(collin, 1, "tol"), 0.4888997, tolerance = 1e-6)

    # AND the factor's is the generalized VIF of its 2 dummies
    #   Reference: car::vif(lm(y ~ x1 + x2 + f)) (GVIF) in car 3.1.5
    testthat::expect_equal(cellValue(collin, 3, "vif"), 1.318859, tolerance = 1e-6)
})

testthat::test_that("linReg: shapiro-Wilk test of the residuals", {
    # GIVEN y on x1, x2 and f
    # WHEN the normality test is requested
    r <- runFull(norm = TRUE)

    # THEN it tests the residuals
    #   Reference: shapiro.test(resid(lm(y ~ x1 + x2 + f))) in R 4.6.0
    testthat::expect_equal(cellValue(r$models[[1]]$assump$norm, 1, "s[sw]"), 0.9409671, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$models[[1]]$assump$norm, 1, "p[sw]"), 0.5107021, tolerance = 1e-6)
})

testthat::test_that("linReg: Cook's distance summary", {
    # GIVEN y on x1, x2 and f
    # WHEN Cook's distance is requested
    r <- runFull(cooks = TRUE)
    cooks <- r$models[[1]]$dataSummary$cooks

    # THEN its mean, SD, minimum and maximum match SPSS
    #   Reference: REGRESSION /SAVE COOK in SPSS 31
    testthat::expect_equal(cellValue(cooks, 1, "mean"), 0.1428310, tolerance = 1e-6)
    testthat::expect_equal(cellValue(cooks, 1, "sd"), 0.1390084, tolerance = 1e-6)
    testthat::expect_equal(cellValue(cooks, 1, "min"), 0.003637480, tolerance = 1e-6)
    testthat::expect_equal(cellValue(cooks, 1, "max"), 0.4470323, tolerance = 1e-6)

    # AND its median
    #   Reference: median(cooks.distance(lm(y ~ x1 + x2 + f))) in R 4.6.0
    testthat::expect_equal(cellValue(cooks, 1, "median"), 0.1049667, tolerance = 1e-6)
})

testthat::test_that("linReg: Mahalanobis distance uses the covariates only", {
    # GIVEN y on x1, x2 and f
    # WHEN Mahalanobis distance is requested
    r <- runFull(mahal = TRUE)
    mahal <- r$models[[1]]$dataSummary$mahal

    # THEN it is the distance in x1 and x2, leaving f out (SPSS includes the
    # dummies); its mean is always 2 * (12 - 1) / 12
    #   Reference: mahalanobis(lrData[, c("x1", "x2")], ...) in R 4.6.0
    testthat::expect_equal(cellValue(mahal, 1, "mean"), 22 / 12, tolerance = 1e-6)
    testthat::expect_equal(cellValue(mahal, 1, "median"), 1.7799862, tolerance = 1e-6)
    testthat::expect_equal(cellValue(mahal, 1, "max"), 4.3051011, tolerance = 1e-6)
})

testthat::test_that("linReg: Mahalanobis distance lists the cases beyond the threshold", {
    # GIVEN the data plus a 13th case with a low x1 and a high x2, whose
    # distance is 7.30987 (p = 0.025863 on 2 df)
    data <- rbind(lrData, data.frame(y = 6, x1 = 1.5, x2 = 6, f = "a"))

    # WHEN Mahalanobis distance is requested with a p threshold of 0.05
    r <- jmv::linReg(data, dep = "y", covs = c("x1", "x2"), blocks = list(list("x1", "x2")), mahal = TRUE, mahalp = "0.05")

    # THEN only case 13 is listed
    testthat::expect_equal(cellValue(r$models[[1]]$dataSummary$mahal, 1, "excRow"), "13")
})

# Output shape

testthat::test_that("linReg: N in a note", {
    # GIVEN the data plus a 13th case missing x2
    data <- rbind(lrData, data.frame(y = 6, x1 = 3, x2 = NA, f = "a"))

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the note counts the 12 complete cases
    testthat::expect_match(r$modelFit$notes$n$note, "N=12")
})

# Data handling

testthat::test_that("linReg: cases missing a value are left out", {
    # GIVEN the data plus a 13th case missing x2
    data <- rbind(lrData, data.frame(y = 6, x1 = 3, x2 = NA, f = "a"))

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the results are those of the 12 complete cases
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.6534139, tolerance = 1e-6)
})

testthat::test_that("linReg: predicted values include cases with a missing dependent variable", {
    # GIVEN 8 cases where case 2 misses the dependent and case 4 misses the covariate
    data <- data.frame(
        y = c(1, NA, 3, 4, 6, 5, 8, 7),
        x = c(1, 2, 3, NA, 5, 6, 7, 8)
    )

    # WHEN fitting the model on the 6 complete cases and computing predicted values
    options <- jmv:::linRegOptions$new(dep = "y", covs = "x", blocks = list(list("x")))
    analysis <- jmv:::linRegClass$new(options = options, data = data)
    analysis$init()
    analysis$run()

    # THEN case 2 gets a prediction (0.294 + 0.941 * 2), case 4 is skipped,
    # and the predictions keep the original row numbers
    predicted <- analysis$predicted[[1]]
    testthat::expect_equal(names(predicted), c("1", "2", "3", "5", "6", "7", "8"))
    testthat::expect_equal(unname(predicted[["2"]]), 0.2941 + 0.9412 * 2, tolerance = 1e-3)
})

testthat::test_that("linReg: names with spaces, symbols and other scripts", {
    # GIVEN y on x1 and f, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- lrData
    names(data) <- c("my scöre~ツ", "cov-1 / 月", "x2", "the gröup: a+b")
    levels(data[[4]]) <- c("a 月", "b (月)", "c, ш")

    # WHEN the regression is run with marginal means, as are the data with
    # plain names
    run <- function(data, ref) {
        n <- names(data)
        jmv::linReg(
            data, dep = n[1], covs = n[2], factors = n[4], blocks = list(list(n[2], n[4])),
            refLevels = list(list(var = n[4], ref = ref)), emMeans = list(n[4]), emmTables = TRUE
        )
    }
    r <- run(data, "a 月")
    plain <- run(lrData, "a")

    # THEN the terms are named after the variables and levels
    testthat::expect_equal(
        r$models[[1]]$coef$asDF$term,
        c("Intercept", "cov-1 / 月", "the gröup: a+b:", "b (月) – a 月", "c, ш – a 月")
    )

    # AND the results are those with plain names
    testthat::expect_equal(r$models[[1]]$coef$asDF$est, plain$models[[1]]$coef$asDF$est)
    testthat::expect_equal(r$models[[1]]$emm[[1]]$emmTable$asDF$emmean, plain$models[[1]]$emm[[1]]$emmTable$asDF$emmean)
})

# Rejections and notices

testthat::test_that("linReg: rejects a factor with one level", {
    # GIVEN a factor that is "a" in every case
    data <- lrData
    data$f <- factor("a")

    # WHEN it is in the model
    # THEN it is rejected
    testthat::expect_error(
        jmv::linReg(data, dep = "y", factors = "f", blocks = list(list("f")), refLevels = list(list(var = "f", ref = "a"))),
        "needs to have at least 2 levels"
    )
})

testthat::test_that("linReg: rejects a factor with fewer than two observed levels", {
    # GIVEN a factor with levels a and b, but no case in b
    data <- lrData
    data$f <- factor(rep("a", 12), levels = c("a", "b"))

    # WHEN it is in the model
    # THEN it is rejected, naming the factor
    testthat::expect_error(
        jmv::linReg(data, dep = "y", factors = "f", blocks = list(list("f")), refLevels = list(list(var = "f", ref = "a"))),
        "'f'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("linReg: rejects data with no rows left after missing values", {
    # GIVEN a covariate whose values are all missing
    data <- lrData
    data$x1 <- NA_real_

    # WHEN it is in the model
    # THEN the analysis is rejected saying the dataset has no rows left
    testthat::expect_error(
        jmv::linReg(data, dep = "y", covs = "x1", blocks = list(list("x1"))),
        "contains 0 rows",
        ignore.case = TRUE
    )
})

testthat::test_that("linReg: rejects negative weights from the weights option", {
    # GIVEN a weights variable with one negative value
    data <- lrData
    data$w <- c(1, 1, 1, -1, 1, 1, 1, 1, 1, 1, 1, 1)

    # WHEN the regression is run with it
    # THEN it is rejected
    testthat::expect_error(
        jmv::linReg(data, dep = "y", covs = "x1", weights = "w", blocks = list(list("x1"))),
        "Negative weights are not permitted"
    )
})

testthat::test_that("linReg: rejects negative global weights, naming the weights variable", {
    # GIVEN data weighted by a variable called 'w' with one negative value
    data <- lrData
    attr(data, "jmv-weights") <- c(1, 1, 1, -1, 1, 1, 1, 1, 1, 1, 1, 1)
    attr(data, "jmv-weights-name") <- "w"

    # WHEN the regression is run
    # THEN the error names the weights variable
    testthat::expect_error(
        jmv::linReg(data, dep = "y", covs = "x1", blocks = list(list("x1"))),
        "'w' contains negative values"
    )
})

testthat::test_that("linReg: a constant covariate gets no estimate", {
    # GIVEN a covariate that is 1 in every case
    data <- lrData
    data$k <- 1

    # WHEN it is the only predictor
    r <- jmv::linReg(data, dep = "y", covs = "k", blocks = list(list("k")))

    # THEN the intercept is the mean of y and k's estimate is NaN
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 1, "est"), 78.1 / 12, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), NaN)
})

testthat::test_that("linReg: notes on a singular fit", {
    # GIVEN a covariate that is x1 + x2
    data <- lrData
    data$s <- data$x1 + data$x2

    # WHEN the ANOVA test, coefficients and collinearity statistics are requested
    r <- jmv::linReg(
        data, dep = "y", covs = c("x1", "x2", "s"), blocks = list(list("x1", "x2", "s")),
        anova = TRUE, collin = TRUE
    )
    note <- "Linear model contains aliased coefficients (singular fit)"

    # THEN each table has a note about the singular fit
    testthat::expect_equal(r$models[[1]]$anova$notes$alias$note, note)
    testthat::expect_equal(r$models[[1]]$coef$notes$alias$note, note)
    testthat::expect_equal(r$models[[1]]$assump$collin$notes$alias$note, note)
})

testthat::test_that("linReg: a reference level that doesn't exist falls back to the first level", {
    params <- list(
        list(refLevels = list(list(var = "f", ref = "z")), info = "Non-existing reference level"),
        list(refLevels = NULL, info = "No reference levels"),
        list(refLevels = list(list(var = "wrong", ref = "a")), info = "Wrong variable name")
    )
    for (param in params) {
        # GIVEN a factor with levels a, b and c
        # WHEN the reference level is missing or doesn't exist
        r <- jmv::linReg(lrData, dep = "y", factors = "f", blocks = list(list("f")), refLevels = param$refLevels)

        # THEN a is the reference
        testthat::expect_equal(r$models[[1]]$coef$asDF$term[3], "b – a", info = param$info)

        # AND a notice says so
        testthat::expect_match(r[[1]]$content, "reference level was not found", info = param$info)
    }
})

testthat::test_that("linReg: Mahalanobis distance needs two covariates in the model", {
    # GIVEN x1 in block 1 and x2 added in block 2
    # WHEN Mahalanobis distance is requested
    r <- jmv::linReg(lrData, dep = "y", covs = c("x1", "x2"), blocks = list(list("x1"), list("x2")), mahal = TRUE)

    # THEN model 1 has a notice and no table
    testthat::expect_equal(r$models[[1]]$dataSummary[[1]]$name, "warningMessage")
    testthat::expect_false(r$models[[1]]$dataSummary$mahal$visible)

    # AND model 2 has the table and no notice
    testthat::expect_true(r$models[[2]]$dataSummary$mahal$visible)
    testthat::expect_no_match(r$models[[2]]$dataSummary[[1]]$name, "warningMessage")
})

testthat::test_that("linReg: Mahalanobis distance explains why a model without covariates has none", {
    # GIVEN a model with a factor but no covariates
    # WHEN Mahalanobis distance is requested
    r <- jmv::linReg(lrData, dep = "y", factors = "f", blocks = list(list("f")), mahal = TRUE)
    dataSummary <- r$models[[1]]$dataSummary

    # THEN the empty table is hidden and a notice explains why
    testthat::expect_false(dataSummary$mahal$visible)
    testthat::expect_match(
        gsub("\\s+", " ", dataSummary[[1]]$asString()),
        "Mahalanobis distance can only be calculated for models with two or more covariates"
    )
})

# Plots

testthat::test_that("linReg: Q-Q plot", {
    # GIVEN y on x1, x2 and f
    # WHEN a Q-Q plot of the residuals is requested
    r <- runFull(qqPlot = TRUE)

    # THEN it renders
    expectRenders(r$models[[1]]$assump$qqPlot)
})

testthat::test_that("linReg: residual plots", {
    # GIVEN y on x1, x2 and f
    # WHEN residual plots are requested
    r <- runFull(resPlots = TRUE)

    # THEN the first renders
    expectRenders(r$models[[1]]$assump$resPlots[[1]])
})

testthat::test_that("linReg: marginal means plot", {
    # GIVEN y on x1, x2 and f
    # WHEN a marginal means plot of f is requested
    r <- runFull(emMeans = ~f, emmPlots = TRUE)

    # THEN it renders
    expectRenders(r$models[[1]]$emm[[1]]$emmPlot)
})
