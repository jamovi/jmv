# ANCOVA shares its code with ANOVA (testanova.R covers the sums of squares,
# effect sizes, contrasts, post hoc tests and marginal means); these tests
# cover what a covariate changes.

# Three groups of unequal size with a covariate, used throughout this file:
#   a: score 3, 5, 6           cov 1, 3, 4         means 14/3 and 8/3
#   b: score 6, 8, 9, 11       cov 2, 4, 5, 7      means 8.5 and 4.5
#   c: score 9, 10, 12, 13, 15 cov 3, 3, 5, 6, 8   means 11.8 and 5
#   grand mean of cov 51 / 12 = 4.25
#   pooled within-group slope of score on cov:
#     cross products 14/3 + 13 + 20, cov sums of squares 14/3 + 13 + 18
#     b = (113/3) / (107/3) = 1.056075
withCov <- data.frame(
    score = c(3, 5, 6, 6, 8, 9, 11, 9, 10, 12, 13, 15),
    group = factor(rep(c("a", "b", "c"), c(3, 4, 5))),
    cov = c(1, 3, 4, 2, 4, 5, 7, 3, 3, 5, 6, 8)
)

# Statistics

testthat::test_that("ANCOVA: the covariate's SS, F and p", {
    # GIVEN three groups with a covariate
    # WHEN the ANCOVA is run
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov")

    # THEN the covariate's row is adjusted for group
    #   Reference: UNIANOVA score BY group WITH cov /DESIGN=cov group in SPSS 31
    testthat::expect_equal(cellValue(r$main, "cov", "ss"), 39.77882, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "cov", "df"), 1)
    testthat::expect_equal(cellValue(r$main, "cov", "F"), 462.6449, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "cov", "p"), 2.298364e-08, tolerance = 1e-6)

    # AND the residuals lose a df for it: 12 - 3 - 1 = 8
    testthat::expect_equal(cellValue(r$main, "", "ss"), 0.6878505, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "", "df"), 8)
})

testthat::test_that("ANCOVA: the factor's SS is adjusted for the covariate", {
    # GIVEN three groups with a covariate
    # WHEN the ANCOVA is run
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov")

    # THEN group's row is what group adds beyond cov
    #   Reference: UNIANOVA score BY group WITH cov /DESIGN=cov group in SPSS 31
    testthat::expect_equal(cellValue(r$main, "group", "ss"), 35.51395, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "group", "df"), 2)
    testthat::expect_equal(cellValue(r$main, "group", "F"), 206.5213, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "group", "p"), 1.303333e-07, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: overall model test", {
    # GIVEN three groups with a covariate
    # WHEN the overall model test is requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", modelTest = TRUE)

    # THEN its SS is the total SS minus the residual SS, on 3 df
    #   SS = 136.9167 - 0.6878505 = 136.2288
    #   Reference: UNIANOVA score BY group WITH cov (Corrected Model) in SPSS 31
    testthat::expect_equal(cellValue(r$main, ".", "ss"), 136.2288, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, ".", "df"), 3)
    testthat::expect_equal(cellValue(r$main, ".", "F"), 528.1335, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: partial eta squared", {
    # GIVEN three groups with a covariate
    # WHEN partial eta squared is requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", effectSize = "partEta")

    # THEN each row's SS is divided by itself plus the residual SS
    #   group: 35.51395 / (35.51395 + 0.6878505) = 0.9809996
    #   cov:   39.77882 / (39.77882 + 0.6878505) = 0.9830020
    #   Reference: UNIANOVA score BY group WITH cov /PRINT=ETASQ in SPSS 31
    testthat::expect_equal(cellValue(r$main, "group", "etaSqP"), 0.9809996, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "cov", "etaSqP"), 0.9830020, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: marginal means are adjusted to the covariate's mean", {
    # GIVEN three groups whose covariate means differ
    # WHEN the marginal means of group are requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", emMeans = ~group, emmTables = TRUE)
    table <- r$emm[[1]]$emmTable

    # THEN each is the group's mean moved along the pooled slope to cov = 4.25
    #   a: 14/3 - 1.056075 * (8/3 - 4.25) = 6.338785
    #   b: 8.5  - 1.056075 * (4.5 - 4.25) = 8.235981
    #   c: 11.8 - 1.056075 * (5 - 4.25)   = 11.00794
    testthat::expect_equal(cellValue(table, 1, "mean"), 6.338785, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 2, "mean"), 8.235981, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 3, "mean"), 11.00794, tolerance = 1e-6)

    # AND their se and CI match SPSS
    #   Reference: UNIANOVA score BY group WITH cov /EMMEANS=TABLES(group)
    #   WITH(cov=MEAN) in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "se"), 0.1862898, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "lower"), 5.909200, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "upper"), 6.768370, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: post hoc tests compare the adjusted means", {
    # GIVEN three groups with a covariate
    # WHEN post hoc tests without correction are requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", postHoc = ~group, postHocCorr = "none")

    # THEN a - b is the difference of the adjusted means, not of the raw
    # means (14/3 - 8.5 = -3.833333)
    #   6.338785 - 8.235981 = -1.897196
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "md"), -1.897196, tolerance = 1e-6)

    # AND its se and p match SPSS's comparison of the adjusted means
    #   Reference: UNIANOVA score BY group WITH cov /EMMEANS=TABLES(group)
    #   COMPARE ADJ(LSD) in SPSS 31
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "se"), 0.2413677, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pnone"), 4.956622e-05, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: Bonferroni post hoc p with a covariate", {
    # GIVEN three groups with a covariate
    # WHEN Bonferroni post hoc tests are requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", postHoc = ~group, postHocCorr = "bonf")

    # THEN p is the uncorrected p times the 3 comparisons
    #   Reference: UNIANOVA score BY group WITH cov /EMMEANS=TABLES(group)
    #   COMPARE ADJ(BONFERRONI) in SPSS 31
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pbonferroni"), 0.0001486987, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 3, "pbonferroni"), 1.989053e-06, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: contrasts compare the adjusted means", {
    # GIVEN three groups with a covariate
    # WHEN simple contrasts are requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", contrasts = list(list(var = "group", type = "simple")))

    # THEN b - a is the difference of the adjusted means
    #   8.235981 - 6.338785 = 1.897196
    #   Reference: UNIANOVA score BY group WITH cov /CONTRAST(group)=SIMPLE(1)
    #   in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), 1.897196, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "se"), 0.2413677, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), 4.669159, tolerance = 1e-6)
})

testthat::test_that("ANCOVA: Levene's test uses the residuals of the model with the covariate", {
    # GIVEN three groups with a covariate
    # WHEN Levene's test is requested
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", homo = TRUE)

    # THEN it matches SPSS's Levene's test for the same model
    #   Reference: UNIANOVA score BY group WITH cov /PRINT=HOMOGENEITY in SPSS 31
    testthat::expect_equal(cellValue(r$assump$homo, 1, "F"), 1.969724, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df1"), 2)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df2"), 9)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "p"), 0.1951958, tolerance = 1e-6)
})

# Output shape

testthat::test_that("ANCOVA: the covariates come after the factors", {
    # GIVEN three groups with a covariate
    # WHEN the ANCOVA is run with the default model
    r <- jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov")

    # THEN the rows are group, cov and the residuals
    testthat::expect_equal(r$main$asDF$name, c("group", "cov", "Residuals"))
})

testthat::test_that("ANCOVA: doesn't depend on or change the global contrasts option", {
    # GIVEN an unbalanced two-factor design
    data <- data.frame(
        y = c(3, 5, 4, 6, 8, 7, 9, 6, 5, 7, 10, 12, 11),
        f = factor(c("a", "a", "a", "b", "b", "b", "c", "c", "a", "b", "c", "c", "c")),
        g = factor(c("u", "v", "u", "v", "u", "v", "u", "v", "v", "u", "u", "v", "u"))
    )
    run <- function() {
        r <- jmv::ancova(
            data = data, dep = "y", factors = c("f", "g"), ss = "3",
            contrasts = list(list(var = "f", type = "deviation"), list(var = "g", type = "none"))
        )
        list(r$main$asDF, r$contrasts[[1]]$asDF)
    }

    # WHEN it runs with the default and with treatment global contrasts
    default <- run()
    old <- options(contrasts = c("contr.treatment", "contr.poly"), digits = 5)
    on.exit(options(old))
    treatment <- run()

    # THEN the results are the same
    testthat::expect_equal(treatment, default)

    # AND the options are left as they were
    testthat::expect_equal(getOption("contrasts"), c("contr.treatment", "contr.poly"))
    testthat::expect_equal(getOption("digits"), 5)
})

testthat::test_that("ANCOVA: leaves the emmeans options as they were", {
    # GIVEN no emmeans options set
    old <- options(emmeans = NULL)
    on.exit(options(old))

    # WHEN post hoc tests and marginal means are run
    jmv::ancova(withCov, dep = "score", factors = "group", covs = "cov", postHoc = ~group, emMeans = ~group, emmTables = TRUE)

    # THEN the emmeans options are still unset
    testthat::expect_null(getOption("emmeans"))
})

# Data handling

testthat::test_that("ANCOVA: rows missing the covariate are left out", {
    # GIVEN three groups with a covariate, plus a row missing its covariate
    data <- rbind(withCov, data.frame(score = 20, group = factor("c"), cov = NA))

    # WHEN the ANCOVA is run
    r <- jmv::ancova(data, dep = "score", factors = "group", covs = "cov")

    # THEN the residual df is still 12 - 4 = 8
    testthat::expect_equal(cellValue(r$main, "", "df"), 8)
})

testthat::test_that("ANCOVA: names with spaces, symbols and other scripts", {
    # GIVEN three groups with a covariate, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- withCov
    names(data) <- c("my scöre~ツ", "the gröup: a+b", "cov-1 / 月")
    levels(data[[2]]) <- c("a 月", "b (月)", "c, ш")

    # WHEN the ANCOVA is run with post hoc tests and marginal means, as are
    # the data with plain names
    run <- function(data) {
        n <- names(data)
        jmv::ancova(
            data, dep = n[1], factors = n[2], covs = n[3], postHoc = list(n[2]),
            emMeans = list(n[2]), emmTables = TRUE
        )
    }
    r <- run(data)
    plain <- run(withCov)

    # THEN the terms are named after the variables
    testthat::expect_equal(r$main$asDF$name, c("the gröup: a+b", "cov-1 / 月", "Residuals"))

    # AND the results are those with plain names
    testthat::expect_equal(r$main$asDF$F, plain$main$asDF$F)
    testthat::expect_equal(r$postHoc[[1]]$asDF$t, plain$postHoc[[1]]$asDF$t)
    testthat::expect_equal(r$emm[[1]]$emmTable$asDF$mean, plain$emm[[1]]$emmTable$asDF$mean)
})

# Rejections and notices

testthat::test_that("ANCOVA: rejects a covariate with infinite values", {
    # GIVEN a covariate with an infinite value
    data <- withCov
    data$cov[2] <- Inf

    # WHEN the ANCOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ancova(data, dep = "score", factors = "group", covs = "cov"),
        "Argument 'covs' specifies column 'cov' which contains (and must not) infinite values",
        fixed = TRUE
    )
})

testthat::test_that("ANCOVA: note when a covariate is constant", {
    # GIVEN a covariate that is 4 in every row, so the same as the intercept
    data <- withCov
    data$cov <- 4

    # WHEN the ANCOVA is run
    r <- suppressMessages(jmv::ancova(data, dep = "score", factors = "group", covs = "cov"))

    # THEN the table has a note about the singular fit
    testthat::expect_equal(
        r$main$notes$singular$note,
        "Singular fit encountered; one or more predictor variables are a linear combination of other predictor variables."
    )
})
