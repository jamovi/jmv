# Twenty cases, 9 no and 11 yes, with two covariates and a factor with
# groups of 6 (a), 5 (b) and 9 (c), used throughout this file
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

# 30 cases (16 no, 14 yes) stored as 6 rows with frequency weights
weighted <- data.frame(
    y = factor(c("no", "yes", "no", "yes", "no", "yes")),
    x = c(0, 0, 1, 1, 2, 2)
)
attr(weighted, "jmv-weights") <- c(8, 2, 6, 4, 2, 8)

# Statistics

testthat::test_that("logRegBin: coefficients, their se, z and p", {
    # GIVEN y on x1, x2 and f
    # WHEN the regression is run
    r <- runFull()
    coef <- r$models[[1]]$coef

    # THEN the rows are the intercept, x1, x2, a heading for f and its levels
    # against a, with SPSS's values (SPSS's Wald is z squared)
    #   Reference: LOGISTIC REGRESSION y /METHOD=ENTER x1 x2 f
    #   /CONTRAST (f)=Indicator(1) in SPSS 31
    testthat::expect_equal(coef$asDF$term, c("Intercept", "x1", "x2", "f:", "b – a", "c – a"))
    testthat::expect_equal(cellValue(coef, 2, "est"), 0.6287112, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "se"), 0.5132166, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "z")^2, 1.5007250, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "p"), 0.2205598, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 5, "est"), -2.2799307, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 5, "p"), 0.1761776, tolerance = 1e-6)
})

testthat::test_that("logRegBin: the note names the levels compared", {
    # GIVEN y on x1, x2 and f, with no as the reference level
    # WHEN the regression is run
    r <- runFull()

    # THEN a note says the estimates are the log odds of yes against no
    testthat::expect_match(r$models[[1]]$coef$notes$est$note, '"y = yes" vs. "y = no"', fixed = TRUE)
})

testthat::test_that("logRegBin: odds ratios and their CI", {
    # GIVEN y on x1, x2 and f
    # WHEN odds ratios and their CI are requested
    r <- runFull(OR = TRUE, ciOR = TRUE)
    coef <- r$models[[1]]$coef

    # THEN each is exp(estimate), with a Wald CI
    #   Reference: LOGISTIC REGRESSION ... /PRINT=CI(95) in SPSS 31
    testthat::expect_equal(cellValue(coef, 2, "odds"), 1.8751923, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "oddsLower"), 0.6857962, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 2, "oddsUpper"), 5.1273923, tolerance = 1e-6)
    testthat::expect_equal(cellValue(coef, 3, "odds"), 1.4428226, tolerance = 1e-6)
})

testthat::test_that("logRegBin: CI of the estimates at 90%", {
    # GIVEN y on x1, x2 and f
    # WHEN a 90% CI of the estimates is requested
    r <- runFull(ci = TRUE, ciWidth = 90)

    # THEN it is the estimate +- qnorm(0.95) * se
    #   0.6287112 -+ 1.6448536 * 0.5132166 = -0.2154549 and 1.4728774
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "lower"), -0.2154549, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "upper"), 1.4728774, tolerance = 1e-6)
})

testthat::test_that("logRegBin: reference level of the dependent variable", {
    # GIVEN y on x1, x2 and f
    # WHEN yes is the reference level of y
    r <- jmv::logRegBin(
        lbData, dep = "y", covs = c("x1", "x2"), factors = "f", blocks = list(list("x1", "x2", "f")),
        refLevels = list(list(var = "y", ref = "yes"), list(var = "f", ref = "a"))
    )

    # THEN the estimates are the log odds of no against yes, so change sign
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), -0.6287112, tolerance = 1e-6)
    testthat::expect_match(r$models[[1]]$coef$notes$est$note, '"y = no" vs. "y = yes"', fixed = TRUE)
})

testthat::test_that("logRegBin: model fit", {
    # GIVEN y on x1, x2 and f
    # WHEN every fit measure and the overall model test are requested
    r <- runFull(dev = TRUE, aic = TRUE, bic = TRUE, pseudoR2 = c("r2mf", "r2cs", "r2n", "r2t"), modelTest = TRUE)

    # THEN the deviance, Cox and Snell's and Nagelkerke's R² and the model
    # test match SPSS
    #   Reference: LOGISTIC REGRESSION ... (Model Summary, Omnibus Tests) in SPSS 31
    testthat::expect_equal(cellValue(r$modelFit, 1, "dev"), 20.801655, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2cs"), 0.2855161, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2n"), 0.3819700, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "chi"), 6.7238973, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "df"), 4)
    testthat::expect_equal(cellValue(r$modelFit, 1, "p"), 0.1512185, tolerance = 1e-6)

    # AND AIC and BIC add 2 and log(20) for each of the 5 coefficients
    #   AIC = 20.801655 + 2 * 5 = 30.801655; BIC = 20.801655 + log(20) * 5 = 35.780317
    testthat::expect_equal(cellValue(r$modelFit, 1, "aic"), 30.801655, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "bic"), 35.780317, tolerance = 1e-6)

    # AND McFadden's R² is 1 - 20.801655 / 27.525553 (the null deviance)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2mf"), 1 - 20.801655 / 27.525553, tolerance = 1e-6)

    # AND Tjur's R² is the mean fitted P(yes) of the yes cases minus that of
    # the no cases
    #   Reference: mean(p[y == 1]) - mean(p[y == 0]) of glm(...) in R 4.6.0
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2t"), 0.2822993, tolerance = 1e-6)
})

testthat::test_that("logRegBin: blocks and the model comparison", {
    # GIVEN x1 in block 1, and x2 and f added in block 2
    # WHEN the regression is run
    r <- jmv::logRegBin(
        lbData, dep = "y", covs = c("x1", "x2"), factors = "f",
        blocks = list(list("x1"), list("x2", "f")),
        refLevels = list(list(var = "y", ref = "no"), list(var = "f", ref = "a")),
        modelTest = TRUE
    )

    # THEN there is a row per model
    #   Reference: LOGISTIC REGRESSION /METHOD=ENTER x1 /METHOD=ENTER x2 f in SPSS 31
    testthat::expect_equal(cellValue(r$modelFit, 1, "dev"), 25.099214, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelFit, 1, "chi"), 2.4263381, tolerance = 1e-6)

    # AND the comparison is SPSS's block test
    testthat::expect_equal(cellValue(r$modelComp, 1, "chi"), 4.2975591, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$modelComp, 1, "df"), 3)
    testthat::expect_equal(cellValue(r$modelComp, 1, "p"), 0.2310741, tolerance = 1e-6)

    # AND each model has its own coefficients
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.6761379, tolerance = 1e-6)
})

testthat::test_that("logRegBin: likelihood ratio tests of the terms", {
    # GIVEN y on x1, x2 and f
    # WHEN the omnibus tests are requested
    r <- runFull(omni = TRUE)
    lrt <- r$models[[1]]$lrt

    # THEN each term's chi² is the rise in deviance when it is left out
    #   x1: deviance of glm(y ~ x2 + f) 22.435300 - 20.801655 = 1.6336442
    #   f:  deviance of glm(y ~ x1 + x2) 23.236603 - 20.801655 = 2.4349479
    testthat::expect_equal(cellValue(lrt, 1, "chi"), 1.6336442, tolerance = 1e-6)
    testthat::expect_equal(cellValue(lrt, 1, "p"), 0.2011997, tolerance = 1e-6)
    testthat::expect_equal(cellValue(lrt, 3, "chi"), 2.4349479, tolerance = 1e-6)
    testthat::expect_equal(cellValue(lrt, 3, "df"), 2)
    testthat::expect_equal(cellValue(lrt, 3, "p"), 0.2959769, tolerance = 1e-6)
})

testthat::test_that("logRegBin: classification table and measures", {
    # GIVEN y on x1, x2 and f
    # WHEN the classification table and measures are requested
    r <- runFull(class = TRUE, acc = TRUE, spec = TRUE, sens = TRUE)

    # THEN with a cut-off of 0.5, 4 of 9 no and 9 of 11 yes are right
    #   Reference: LOGISTIC REGRESSION ... /CRITERIA=CUT(.5) in SPSS 31
    class <- r$models[[1]]$pred$class
    testthat::expect_equal(cellValue(class, 1, "neg[0]"), 4)
    testthat::expect_equal(cellValue(class, 1, "pos[0]"), 5)
    testthat::expect_equal(cellValue(class, 1, "neg[1]"), 2)
    testthat::expect_equal(cellValue(class, 1, "pos[1]"), 9)

    # AND accuracy = 13/20, specificity = 4/9 and sensitivity = 9/11
    measures <- r$models[[1]]$pred$measures
    testthat::expect_equal(cellValue(measures, 1, "accuracy"), 13 / 20)
    testthat::expect_equal(cellValue(measures, 1, "spec"), 4 / 9)
    testthat::expect_equal(cellValue(measures, 1, "sens"), 9 / 11)
})

testthat::test_that("logRegBin: classification with another cut-off", {
    # GIVEN y on x1, x2 and f, whose fitted P(yes) lie at 0.585, 0.586 and
    # 0.621 around 0.6
    # WHEN the cut-off is 0.6
    r <- runFull(class = TRUE, cutOff = 0.6)

    # THEN 8 of 9 no and 8 of 11 yes are right
    #   Reference: table(y, fitted(glm(...)) > 0.6) in R 4.6.0
    class <- r$models[[1]]$pred$class
    testthat::expect_equal(cellValue(class, 1, "neg[0]"), 8)
    testthat::expect_equal(cellValue(class, 1, "pos[1]"), 8)
})

testthat::test_that("logRegBin: AUC", {
    # GIVEN y on x1, x2 and f
    # WHEN the AUC is requested
    r <- runFull(auc = TRUE)

    # THEN it is 85 of the 99 yes-no pairs ranked correctly
    #   Reference: ROC PRE_1 BY y (1) in SPSS 31
    testthat::expect_equal(cellValue(r$models[[1]]$pred$measures, 1, "auc"), 85 / 99)
})

testthat::test_that("logRegBin: marginal means of a factor are probabilities", {
    # GIVEN y on x1, x2 and f
    # WHEN the marginal means of f are requested
    r <- runFull(emMeans = ~f, emmTables = TRUE)

    # THEN each is P(yes) for that level at the covariates' means
    #   a: plogis(-2.9860214 + 0.6287112 * 3.095 + 0.3666013 * 5.5) = 0.7263431
    testthat::expect_equal(cellValue(r$models[[1]]$emm[[1]]$emmTable, 1, "prob"), 0.7263431, tolerance = 1e-6)
})

testthat::test_that("logRegBin: marginal means of a covariate average over the factor's levels", {
    # GIVEN y on x1, x2 and f
    # WHEN the marginal means of x1 are requested
    r <- runFull(emMeans = ~x1, emmTables = TRUE)

    # THEN at x1's mean, f's levels are averaged on the log odds scale
    #   plogis(-2.9860214 + 0.6287112 * 3.095 + 0.3666013 * 5.5
    #          + (0 - 2.2799307 - 0.4908511) / 3) = 0.5131352
    testthat::expect_equal(cellValue(r$models[[1]]$emm[[1]]$emmTable, 2, "prob"), 0.5131352, tolerance = 1e-6)
})

testthat::test_that("logRegBin: collinearity statistics", {
    # GIVEN y on x1 and x2 only
    # WHEN collinearity statistics are requested
    r <- jmv::logRegBin(
        lbData, dep = "y", covs = c("x1", "x2"), blocks = list(list("x1", "x2")),
        refLevels = list(list(var = "y", ref = "no")), collin = TRUE
    )

    # THEN VIF is car::vif()'s, and tolerance its inverse
    #   Reference: car::vif(glm(y ~ x1 + x2, binomial)) in car 3.1.5
    collin <- r$models[[1]]$assump$collin
    vif <- car::vif(stats::glm(y ~ x1 + x2, stats::binomial, lbData))[["x1"]]
    testthat::expect_equal(cellValue(collin, 1, "vif"), vif, tolerance = 1e-6)
    testthat::expect_equal(cellValue(collin, 1, "tol"), 1 / vif, tolerance = 1e-6)
})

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

# Weights

testthat::test_that("logRegBin: weights act as frequency weights", {
    # GIVEN 30 cases stored as 6 rows with frequency weights
    # WHEN the regression is run
    r <- jmv::logRegBin(weighted, dep = "y", covs = "x", blocks = list(list("x")))

    # THEN the estimates are those of the 30 cases written out
    #   Reference: glm(y ~ x, binomial) on the 30 cases in R 4.6.0
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 1.395603, tolerance = 1e-6)
    # (the two fits stop iterating at slightly different points, so the se
    # agree to about 1e-5)
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "se"), 0.5621615, tolerance = 1e-4)
})

testthat::test_that("logRegBin: pseudo-R² and sample size count frequency weights as cases", {
    # GIVEN 30 cases (16 no, 14 yes) stored as 6 rows with frequency weights, so the
    # null deviance is -2 * (16 * log(16/30) + 14 * log(14/30)) = 41.455
    # WHEN the weighted model is fitted
    r <- jmv::logRegBin(weighted, dep = "y", covs = "x", blocks = list(list("x")), pseudoR2 = c("r2cs", "r2n", "r2t"))

    # THEN the values equal those of the 30 unweighted cases, as given by
    # performance::r2_coxsnell(), r2_nagelkerke() and r2_tjur()
    testthat::expect_equal(cellValue(r$modelFit, 1, "dev"), 33.703, tolerance = 1e-3)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2cs"), 0.2277, tolerance = 1e-3)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2n"), 0.3041, tolerance = 1e-3)
    # Tjur's R² = mean fitted P(yes) for yes (0.596) - for no (0.354)
    testthat::expect_equal(cellValue(r$modelFit, 1, "r2t"), 0.2425, tolerance = 1e-3)
    testthat::expect_match(r$modelFit$notes$n$note, "N=30")
})

testthat::test_that("logRegBin: classification and AUC count frequency weights as cases", {
    # GIVEN 30 cases (16 no, 14 yes) stored as 6 rows with frequency weights; the
    # fitted P(yes) is 0.172, 0.456 and 0.772 for x = 0, 1 and 2
    # WHEN the prediction measures are requested with a cut-off of 0.5
    r <- jmv::logRegBin(
        weighted, dep = "y", covs = "x", blocks = list(list("x")),
        class = TRUE, acc = TRUE, spec = TRUE, sens = TRUE, auc = TRUE
    )

    # THEN only x = 2 is predicted yes, so no splits 14/2 and yes splits 6/8
    class <- r$models[[1]]$pred$class
    testthat::expect_equal(cellValue(class, 1, "neg[0]"), 14)
    testthat::expect_equal(cellValue(class, 1, "pos[0]"), 2)
    testthat::expect_equal(cellValue(class, 1, "neg[1]"), 6)
    testthat::expect_equal(cellValue(class, 1, "pos[1]"), 8)

    # AND accuracy = 22/30, specificity = 14/16, sensitivity = 8/14, and
    # AUC = (144 concordant + 56 tied / 2) / 224 yes-no pairs
    measures <- r$models[[1]]$pred$measures
    testthat::expect_equal(cellValue(measures, 1, "accuracy"), 22 / 30)
    testthat::expect_equal(cellValue(measures, 1, "spec"), 14 / 16)
    testthat::expect_equal(cellValue(measures, 1, "sens"), 8 / 14)
    testthat::expect_equal(cellValue(measures, 1, "auc"), 172 / 224)
})

testthat::test_that("logRegBin: AUC uses non-integer frequency weights as they are", {
    # GIVEN the 30 cases above with all weights divided by 4, so some are 0.5
    data <- weighted
    attr(data, "jmv-weights") <- c(8, 2, 6, 4, 2, 8) / 4

    # WHEN the AUC is requested
    r <- suppressWarnings(jmv::logRegBin(data, dep = "y", covs = "x", blocks = list(list("x")), auc = TRUE))

    # THEN it is unchanged, as scaling all weights doesn't change the
    # share of yes-no pairs ranked correctly (no case is left out)
    testthat::expect_equal(cellValue(r$models[[1]]$pred$measures, 1, "auc"), 172 / 224)
})

testthat::test_that("logRegBin: ROC curve steps through the cutoffs from high to low", {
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

testthat::test_that("logRegBin: ROC curve and AUC use non-integer weights as they are", {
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

# Output shape

testthat::test_that("logRegBin: N in a note", {
    # GIVEN the data plus a 21st case missing x2
    data <- rbind(lbData, data.frame(y = factor("no", levels = c("no", "yes")), x1 = 2, x2 = NA, f = "a"))

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the note counts the 20 complete cases
    testthat::expect_match(r$modelFit$notes$n$note, "N=20")
})

testthat::test_that("logRegBin: the classification table's title names the dependent variable", {
    # GIVEN a dependent variable called y
    # WHEN the classification table is requested
    r <- runFull(class = TRUE)

    # THEN its title includes the variable name
    testthat::expect_equal(r$models[[1]]$pred$class$title, "Classification Table – y")
})

testthat::test_that("logRegBin: the model fit table is shown when only Tjur's R² is requested", {
    # GIVEN y on x1, x2 and f
    # WHEN Tjur's R² is the only model fit measure requested
    r <- runFull(dev = FALSE, aic = FALSE, bic = FALSE, modelTest = FALSE, pseudoR2 = "r2t")

    # THEN the model fit table is visible
    testthat::expect_true(r$modelFit$visible)
})

# Data handling

testthat::test_that("logRegBin: cases missing a value are left out", {
    # GIVEN the data plus a 21st case missing x2
    data <- rbind(lbData, data.frame(y = factor("no", levels = c("no", "yes")), x1 = 2, x2 = NA, f = "a"))

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the results are those of the 20 complete cases
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 2, "est"), 0.6287112, tolerance = 1e-6)
})

testthat::test_that("logRegBin: predicted values include cases with a missing dependent variable", {
    # GIVEN 8 cases where case 2 misses the dependent and case 4 misses the covariate
    data <- data.frame(
        y = factor(c("a", NA, "b", "a", "a", "b", "b", "a")),
        x = c(1, 2, 3, NA, 5, 6, 7, 8)
    )

    # WHEN fitting the model on the 6 complete cases and computing predicted values
    options <- jmv:::logRegBinOptions$new(dep = "y", covs = "x", blocks = list(list("x")))
    analysis <- jmv:::logRegBinClass$new(options = options, data = data)
    analysis$init()
    analysis$run()

    # THEN case 2 gets a prediction, plogis(-0.597 + 0.119 * 2), case 4 is skipped,
    # and the predictions keep the original row numbers
    predicted <- analysis$predicted[[1]]
    testthat::expect_equal(names(predicted), c("1", "2", "3", "5", "6", "7", "8"))
    testthat::expect_equal(unname(predicted[["2"]]), plogis(-0.5966 + 0.1192 * 2), tolerance = 1e-3)
})

testthat::test_that("logRegBin: ordered factors are treated as unordered", {
    # GIVEN y and f as ordered factors
    data <- lbData
    data$y <- factor(data$y, ordered = TRUE)
    data$f <- factor(data$f, ordered = TRUE)

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the levels are compared with the reference, as for unordered factors
    testthat::expect_equal(r$models[[1]]$coef$asDF$term[5], "b – a")
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 5, "est"), -2.2799307, tolerance = 1e-6)
})

testthat::test_that("logRegBin: a factor with an unused level still runs", {
    # GIVEN f with a declared level d that no case has
    data <- lbData
    data$f <- factor(data$f, levels = c("a", "b", "c", "d"))

    # WHEN the regression is run
    r <- runFull(data)

    # THEN the observed levels are compared with a as before
    testthat::expect_equal(r$models[[1]]$coef$asDF$term[5:6], c("b – a", "c – a"))
    testthat::expect_equal(cellValue(r$models[[1]]$coef, 5, "est"), -2.2799307, tolerance = 1e-6)
})

testthat::test_that("logRegBin: names with spaces, symbols and other scripts", {
    # GIVEN y on x1 and f, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- lbData
    names(data) <- c("my out~ツ", "cov-1 / 月", "x2", "the gröup: a+b")
    levels(data[[1]]) <- c("no 月", "yes (ш)")
    levels(data[[4]]) <- c("a 月", "b (月)", "c, ш")

    # WHEN the regression is run with odds ratios and marginal means, as
    # are the data with plain names
    run <- function(data) {
        n <- names(data)
        lv <- levels(data[[4]])
        jmv::logRegBin(
            data, dep = n[1], covs = n[2], factors = n[4], blocks = list(list(n[2], n[4])),
            refLevels = list(list(var = n[1], ref = levels(data[[1]])[1]), list(var = n[4], ref = lv[1])),
            OR = TRUE, emMeans = list(n[4]), emmTables = TRUE
        )
    }
    r <- run(data)
    plain <- run(lbData)

    # THEN the terms are named after the variables and levels
    testthat::expect_equal(
        r$models[[1]]$coef$asDF$term,
        c("Intercept", "cov-1 / 月", "the gröup: a+b:", "b (月) – a 月", "c, ш – a 月")
    )

    # AND the results are those with plain names
    testthat::expect_equal(r$models[[1]]$coef$asDF$odds, plain$models[[1]]$coef$asDF$odds)
    testthat::expect_equal(r$models[[1]]$emm[[1]]$emmTable$asDF$prob, plain$models[[1]]$emm[[1]]$emmTable$asDF$prob)
})

# Rejections and notices

testthat::test_that("logRegBin: rejects a factor with fewer than two observed levels", {
    # GIVEN a factor with levels a and b, but no case in b
    data <- lbData
    data$f <- factor(rep("a", 20), levels = c("a", "b"))

    # WHEN it is in the model
    # THEN the analysis is rejected naming the factor, rather than failing on contrasts
    testthat::expect_error(
        jmv::logRegBin(
            data, dep = "y", factors = "f", blocks = list(list("f")),
            refLevels = list(list(var = "y", ref = "no"), list(var = "f", ref = "a"))
        ),
        "'f'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegBin: rejects a dependent variable with fewer than two observed levels", {
    # GIVEN a dependent variable whose second level has no observations
    data <- lbData
    data$y <- factor(rep("no", 20), levels = c("no", "yes"))

    # WHEN the regression is run
    # THEN the analysis is rejected naming the dependent variable
    testthat::expect_error(
        runFull(data),
        "'y'.*fewer than two levels with observations",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegBin: rejects a dependent variable with more than two levels", {
    # GIVEN a dependent variable with three levels
    data <- lbData
    data$y <- data$f

    # WHEN the regression is run
    # THEN the analysis is rejected, as binomial regression needs two levels
    testthat::expect_error(
        jmv::logRegBin(
            data, dep = "y", covs = "x1", blocks = list(list("x1")),
            refLevels = list(list(var = "y", ref = "a"))
        ),
        "more than two levels",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegBin: rejects data with no rows left after missing values", {
    # GIVEN a covariate whose values are all missing
    data <- lbData
    data$x1 <- NA_real_

    # WHEN it is in the model
    # THEN the analysis is rejected saying the dataset has no rows left
    testthat::expect_error(
        jmv::logRegBin(data, dep = "y", covs = "x1", blocks = list(list("x1")), refLevels = list(list(var = "y", ref = "no"))),
        "contains 0 rows",
        ignore.case = TRUE
    )
})

testthat::test_that("logRegBin: note on a singular fit", {
    # GIVEN a covariate that is x1 + x2
    data <- lbData
    data$s <- data$x1 + data$x2

    # WHEN it is in the model with x1 and x2
    r <- jmv::logRegBin(
        data, dep = "y", covs = c("x1", "x2", "s"), blocks = list(list("x1", "x2", "s")),
        refLevels = list(list(var = "y", ref = "no"))
    )

    # THEN the coefficients table has a note about it
    testthat::expect_true("singular" %in% names(r$models[[1]]$coef$notes))
})

testthat::test_that("logRegBin: a reference level that doesn't exist falls back to the first level", {
    params <- list(
        list(refLevels = list(list(var = "y", ref = "maybe"), list(var = "f", ref = "z")), info = "Non-existing reference levels"),
        list(refLevels = NULL, info = "No reference levels"),
        list(refLevels = list(list(var = "wrong", ref = "a")), info = "Wrong variable name")
    )
    for (param in params) {
        # GIVEN y with levels no and yes, and f with levels a, b and c
        # WHEN the reference levels are missing or don't exist
        r <- jmv::logRegBin(lbData, dep = "y", factors = "f", blocks = list(list("f")), refLevels = param$refLevels)

        # THEN no is the reference of y
        testthat::expect_match(r$models[[1]]$coef$notes$est$note, '"y = yes" vs. "y = no"', fixed = TRUE, info = param$info)

        # AND a is the reference of f
        testthat::expect_equal(r$models[[1]]$coef$asDF$term[3], "b – a", info = param$info)

        # AND a notice says so
        testthat::expect_match(r[[1]]$content, "reference level was not found", info = param$info)
    }
})

# Plots

testthat::test_that("logRegBin: ROC curve plot", {
    # GIVEN y on x1, x2 and f
    # WHEN the ROC curve is requested
    r <- runFull(rocPlot = TRUE)

    # THEN it renders
    expectRenders(r$models[[1]]$pred$rocPlot)
})

testthat::test_that("logRegBin: cut-off plot", {
    # GIVEN y on x1, x2 and f
    # WHEN the cut-off plot is requested
    r <- runFull(cutOffPlot = TRUE)

    # THEN it renders
    expectRenders(r$models[[1]]$pred$cutOffPlot)
})

testthat::test_that("logRegBin: marginal means plot", {
    # GIVEN y on x1, x2 and f
    # WHEN a marginal means plot of f is requested
    r <- runFull(emMeans = ~f, emmPlots = TRUE)

    # THEN it renders
    expectRenders(r$models[[1]]$emm[[1]]$emmPlot)
})
