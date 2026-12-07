# still written for testthat's 2nd edition
testthat::local_edition(2)

testthat::context('ancova')

testthat::test_that('All basic options in the ancova work (sunny)', {
    df <- data.frame(
        `dep 1` = c(0, 4, 19, 5, 9, 15, 1, 4, 19, 10, 13, 7, 5, 12, 2, 23, 6, 13),
        `factor 1` = rep(letters[1:3], each=6),
        `factor 2` = rep(LETTERS[1:2], length.out=18),
        `cov 1` = c(8, 51, 2, 74, 1, 91, 5, 25, 1, 59, 5, 32, 7, 9, 2, 54, 21, 12),
        check.names = FALSE,
        stringsAsFactors = TRUE
    )

    r <- jmv::ancova(
        df,
        dep='dep 1',
        factors=c('factor 1', 'factor 2'),
        covs='cov 1',
        modelTest = TRUE,
        effectSize = c('eta', 'partEta', 'omega')
    )

    # Test main anova table
    mainTable <- r$main$asDF
    testthat::expect_equal(
        c('Overall model', 'factor 1', 'factor 2', 'cov 1', 'factor 1:factor 2', 'Residuals'),
        mainTable[['name']]
    )
    testthat::expect_equal(
        c(347.001, 62.06, 39.788, 108.723, 317.25, 414.61), mainTable[['ss']], tolerance = 1e-3
    )
    testthat::expect_equal(c(6, 2, 1, 1, 2, 11), mainTable[['df']])
    testthat::expect_equal(
        c(57.833, 31.03, 39.788, 108.723, 158.625, 37.692), mainTable[['ms']], tolerance = 1e-3
    )
    testthat::expect_equal(
        c(1.534, 0.823, 1.056, 2.885, 4.208, NA), mainTable[['F']], tolerance = 1e-3
    )
    testthat::expect_equal(
        c(0.255, 0.464, 0.326, 0.118, 0.044, NA), mainTable[['p']], tolerance = 1e-3
    )
    testthat::expect_equal(
        c(NA, 0.066, 0.042, 0.115, 0.337, NA), mainTable[['etaSq']], tolerance = 1e-3
    )
    testthat::expect_equal(
        c(NA, 0.13, 0.088, 0.208, 0.433, NA), mainTable[['etaSqP']], tolerance = 1e-3
    )
    testthat::expect_equal(
        c(NA, -0.014, 0.002, 0.072, 0.247, NA), mainTable[['omegaSq']], tolerance = 1e-3
    )
})

testthat::test_that("ancova doesn't depend on or change the global contrasts option", {
    # GIVEN an unbalanced two-factor design
    df <- data.frame(
        y = c(3, 5, 4, 6, 8, 7, 9, 6, 5, 7, 10, 12, 11),
        f = factor(c("a", "a", "a", "b", "b", "b", "c", "c", "a", "b", "c", "c", "c")),
        g = factor(c("u", "v", "u", "v", "u", "v", "u", "v", "v", "u", "u", "v", "u"))
    )
    run <- function() {
        r <- jmv::ancova(
            data=df, dep="y", factors=c("f", "g"), ss="3",
            contrasts=list(list(var="f", type="deviation"), list(var="g", type="none"))
        )
        list(r$main$asDF, r$contrasts[[1]]$asDF)
    }

    # WHEN it runs with the default and with treatment global contrasts
    default <- run()
    old <- options(contrasts=c("contr.treatment", "contr.poly"), digits=5)
    on.exit(options(old))
    treatment <- run()

    # THEN the results are the same, and the options are left as they were
    testthat::expect_equal(treatment, default)
    testthat::expect_equal(getOption("contrasts"), c("contr.treatment", "contr.poly"))
    testthat::expect_equal(getOption("digits"), 5)
})

testthat::test_that("ancova leaves the emmeans options as they were", {
    # GIVEN no emmeans options set
    old <- options(emmeans=NULL)
    on.exit(options(old))

    # WHEN running post hoc tests and marginal means
    jmv::ancova(
        data=ToothGrowth, dep="len", factors="supp",
        postHoc=~supp, emMeans=~supp, emmTables=TRUE
    )

    # THEN the emmeans options are still unset
    testthat::expect_null(getOption("emmeans"))
})
