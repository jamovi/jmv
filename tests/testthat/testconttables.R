# A 2 x 2 table of counts, N = 38:
#         A   B
#    a   12   5   (17)
#    b    7  14   (21)
#       (19) (19)
twoByTwo <- data.frame(
    r = factor(c("a", "a", "b", "b")),
    c = factor(c("A", "B", "A", "B")),
    n = c(12, 5, 7, 14)
)

# A 3 x 3 table of counts, N = 48, with 455 concordant and 89 discordant
# pairs:
#         1   2   3
#    1   10   5   2
#    2    4   8   6
#    3    1   3   9
threeByThree <- data.frame(
    r = factor(rep(1:3, each = 3)),
    c = factor(rep(1:3, times = 3)),
    n = c(10, 5, 2, 4, 8, 6, 1, 3, 9)
)

# Contingency table

testthat::test_that("contTables: observed counts with row and column totals", {
    # GIVEN the 2 x 2 table as counts
    # WHEN the contingency table is requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n")
    freqs <- r$freqs$asDF

    # THEN it has the counts and their totals
    testthat::expect_equal(freqs$r, c("a", "b", "Total"))
    testthat::expect_equal(freqs[["1[count]"]], c(12, 7, 19))
    testthat::expect_equal(freqs[["2[count]"]], c(5, 14, 19))
    testthat::expect_equal(freqs[[".total[count]"]], c(17, 21, 38))
})

testthat::test_that("contTables: one row per case gives the same counts", {
    # GIVEN the 2 x 2 table with one row per case
    data <- twoByTwo[rep(1:4, twoByTwo$n), c("r", "c")]

    # WHEN the contingency table is requested without counts
    r <- jmv::contTables(data, rows = "r", cols = "c")

    # THEN the cells are counted
    testthat::expect_equal(r$freqs$asDF[["1[count]"]], c(12, 7, 19))
    testthat::expect_equal(r$freqs$asDF[["2[count]"]], c(5, 14, 19))
})

testthat::test_that("contTables: weights count as cases", {
    # GIVEN the 4 cells of the 2 x 2 table weighted by their counts
    data <- twoByTwo[c("r", "c")]
    attr(data, "jmv-weights") <- twoByTwo$n

    # WHEN the contingency table is requested
    r <- jmv::contTables(data, rows = "r", cols = "c")

    # THEN the cells hold the weights
    testthat::expect_equal(r$freqs$asDF[["1[count]"]], c(12, 7, 19))
    testthat::expect_equal(r$freqs$asDF[["2[count]"]], c(5, 14, 19))
})

testthat::test_that("contTables: expected counts and percentages", {
    # GIVEN the 2 x 2 table
    # WHEN expected counts and the row, column and total % are requested
    r <- jmv::contTables(
        twoByTwo, rows = "r", cols = "c", counts = "n",
        exp = TRUE, pcRow = TRUE, pcCol = TRUE, pcTot = TRUE
    )
    freqs <- r$freqs$asDF

    # THEN expected counts are row total x column total / N, and the %
    # divide by the row, column and grand totals
    #   Reference: CROSSTABS /CELLS=EXPECTED ROW COLUMN TOTAL in SPSS 31
    testthat::expect_equal(freqs[["1[expected]"]], c(8.5, 10.5, 19))
    testthat::expect_equal(freqs[["2[expected]"]], c(8.5, 10.5, 19))
    testthat::expect_equal(freqs[["1[pcRow]"]], c(12 / 17, 7 / 21, 19 / 38))
    testthat::expect_equal(freqs[["1[pcCol]"]], c(12 / 19, 7 / 19, 1))
    testthat::expect_equal(freqs[["1[pcTot]"]], c(12, 7, 19) / 38)
    testthat::expect_equal(freqs[[".total[pcCol]"]], c(17, 21, 38) / 38)
})

testthat::test_that("contTables: layers split the table, with a total over the layers", {
    # GIVEN the 2 x 2 table as layer x, and 3, 6, 8, 2 as layer y
    data <- rbind(
        cbind(twoByTwo, L = "x"),
        data.frame(r = twoByTwo$r, c = twoByTwo$c, n = c(3, 6, 8, 2), L = "y")
    )
    data$L <- factor(data$L)

    # WHEN the table is layered by L
    r <- jmv::contTables(data, rows = "r", cols = "c", layers = "L", counts = "n")
    freqs <- r$freqs$asDF
    chiSq <- r$chiSq$asDF

    # THEN each layer has its own table, and the last sums them
    testthat::expect_equal(freqs$L, rep(c("x", "y", "Total"), each = 3))
    testthat::expect_equal(freqs[["1[count]"]], c(12, 7, 19, 3, 8, 11, 15, 15, 30))
    testthat::expect_equal(freqs[["2[count]"]], c(5, 14, 19, 6, 2, 8, 11, 16, 27))

    # AND each layer has its own χ²; for y, with expected counts
    # 9 x 11 / 19 = 5.2105, 3.7895, 5.7895 and 4.2105, it is 4.231818
    testthat::expect_equal(chiSq[["value[chiSq]"]], c(5.2156863, 4.2318182, 0.4911084), tolerance = 1e-6)
})

# Tests of association

testthat::test_that("contTables: χ², continuity correction and likelihood ratio", {
    # GIVEN the 2 x 2 table
    # WHEN the χ² tests are requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", chiSqCorr = TRUE, likeRat = TRUE)
    table <- r$chiSq

    # THEN they match SPSS's
    #   Reference: CROSSTABS /STATISTICS=CHISQ in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "value[chiSq]"), 5.2156863, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df[chiSq]"), 1)
    testthat::expect_equal(cellValue(table, 1, "p[chiSq]"), 0.02238401, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "value[chiSqCorr]"), 3.8319328, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "p[chiSqCorr]"), 0.05028492, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "value[likeRat]"), 5.3484757, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "p[likeRat]"), 0.0207404, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "value[N]"), 38)
})

testthat::test_that("contTables: χ² and likelihood ratio on a 3 x 3 table", {
    # GIVEN the 3 x 3 table
    # WHEN the χ² tests are requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", likeRat = TRUE)
    table <- r$chiSq

    # THEN they have 4 df
    #   Reference: CROSSTABS /STATISTICS=CHISQ in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "value[chiSq]"), 14.973661, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "df[chiSq]"), 4)
    testthat::expect_equal(cellValue(table, 1, "p[chiSq]"), 0.004756159, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "value[likeRat]"), 15.193297, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "p[likeRat]"), 0.004316648, tolerance = 1e-6)
})

testthat::test_that("contTables: Fisher's exact test", {
    # GIVEN the 2 x 2 and 3 x 3 tables
    # WHEN Fisher's exact test is requested
    r2 <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", fisher = TRUE)
    r3 <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", fisher = TRUE)

    # THEN its p is the exact two-sided p
    #   Reference: CROSSTABS /STATISTICS=CHISQ in SPSS 31 (2 x 2);
    #   fisher.test() in R 4.6.0 (3 x 3)
    testthat::expect_equal(cellValue(r2$chiSq, 1, "p[fisher]"), 0.04885311, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r3$chiSq, 1, "p[fisher]"), 0.006724285, tolerance = 1e-6)
})

testthat::test_that("contTables: z test for the difference in 2 proportions", {
    # GIVEN the 2 x 2 table
    # WHEN the z test is requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", zProp = TRUE)

    # THEN z is the square root of χ², 5.215686, with the same p
    testthat::expect_equal(cellValue(r$chiSq, 1, "value[zProp]"), sqrt(5.2156863), tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$chiSq, 1, "p[zProp]"), 0.02238401, tolerance = 1e-6)
})

testthat::test_that("contTables: one-sided z and Fisher's tests", {
    # GIVEN the 2 x 2 table, where a has the larger proportion in A
    # WHEN a > b, and then a < b, is tested
    greater <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", zProp = TRUE, fisher = TRUE, hypothesis = "oneGreater")
    less <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", zProp = TRUE, fisher = TRUE, hypothesis = "twoGreater")

    # THEN the p values are one-sided: z = 2.283788 gives 0.01119 and
    # 0.98881; Fisher's gives 0.02443 (one-sided p in SPSS 31) and 0.99593
    testthat::expect_equal(cellValue(greater$chiSq, 1, "p[zProp]"), pnorm(-2.283788), tolerance = 1e-6)
    testthat::expect_equal(cellValue(greater$chiSq, 1, "p[fisher]"), 0.02442656, tolerance = 1e-6)
    testthat::expect_equal(cellValue(less$chiSq, 1, "p[zProp]"), pnorm(2.283788), tolerance = 1e-6)
    testthat::expect_equal(cellValue(less$chiSq, 1, "p[fisher]"), 0.9959309, tolerance = 1e-6)

    # AND a footnote states the hypothesis
    testthat::expect_true("Hₐ: r P(a) > P(b)" %in% greater$chiSq$footnotes)
})

testthat::test_that("contTables: z test needs a 2 x 2 table", {
    # GIVEN the 3 x 3 table
    # WHEN the z test is requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", zProp = TRUE)

    # THEN a footnote says it needs a 2 x 2 table
    testthat::expect_true("z test only available for 2x2 tables" %in% r$chiSq$footnotes)
})

# Comparative measures

testthat::test_that("contTables: difference in proportions and relative risk comparing rows", {
    # GIVEN the 2 x 2 table: A is 12 / 17 of a and 7 / 21 of b
    # WHEN the difference in proportions and relative risk are requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", diffProp = TRUE, relRisk = TRUE)
    table <- r$odds

    # THEN the difference is 12/17 - 7/21 = 0.372549, with the Wald CI
    #   SE sqrt(12/17 x 5/17 / 17 + 7/21 x 14/21 / 21) = 0.150981
    se <- sqrt(12 / 17 * 5 / 17 / 17 + 7 / 21 * 14 / 21 / 21)
    testthat::expect_equal(cellValue(table, 1, "v[dp]"), 12 / 17 - 7 / 21)
    testthat::expect_equal(cellValue(table, 1, "cil[dp]"), 12 / 17 - 7 / 21 - qnorm(0.975) * se)
    testthat::expect_equal(cellValue(table, 1, "ciu[dp]"), 12 / 17 - 7 / 21 + qnorm(0.975) * se)

    # AND the relative risk is (12/17) / (7/21) = 2.117647
    #   Reference: CROSSTABS /STATISTICS=RISK (cohort c = A) in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "v[rr]"), 2.1176471, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "cil[rr]"), 1.0747281, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "ciu[rr]"), 4.1726172, tolerance = 1e-6)

    # AND a footnote says rows are compared
    testthat::expect_true("Rows compared" %in% table$footnotes)
})

testthat::test_that("contTables: difference in proportions and relative risk comparing columns", {
    # GIVEN the 2 x 2 table: a is 12 / 19 of A and 5 / 19 of B
    # WHEN columns are compared
    r <- jmv::contTables(
        twoByTwo, rows = "r", cols = "c", counts = "n", diffProp = TRUE,
        relRisk = TRUE, compare = "columns"
    )
    table <- r$odds

    # THEN the difference is 12/19 - 5/19 and the relative risk 12 / 5
    testthat::expect_equal(cellValue(table, 1, "v[dp]"), 7 / 19)
    testthat::expect_equal(cellValue(table, 1, "v[rr]"), 2.4)
    testthat::expect_true("Columns compared" %in% table$footnotes)
})

testthat::test_that("contTables: odds ratio and log odds ratio", {
    # GIVEN the 2 x 2 table
    # WHEN the odds ratio and log odds ratio are requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", odds = TRUE, logOdds = TRUE)
    table <- r$odds

    # THEN the odds ratio is 12 x 14 / (5 x 7) = 4.8, with Woolf's CI
    #   Reference: CROSSTABS /STATISTICS=RISK in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "v[o]"), 4.8)
    testthat::expect_equal(cellValue(table, 1, "cil[o]"), 1.2044413, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "ciu[o]"), 19.129201, tolerance = 1e-6)

    # AND the log odds ratio and its CI are their logs
    testthat::expect_equal(cellValue(table, 1, "v[lo]"), log(4.8))
    testthat::expect_equal(cellValue(table, 1, "cil[lo]"), log(1.2044413), tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "ciu[lo]"), log(19.129201), tolerance = 1e-6)
})

testthat::test_that("contTables: odds ratio adds 0.5 to each cell when one is 0", {
    # GIVEN the 2 x 2 table with 0 instead of 5 in a B
    data <- twoByTwo
    data$n <- c(12, 0, 7, 14)

    # WHEN the odds ratio is requested
    r <- jmv::contTables(data, rows = "r", cols = "c", counts = "n", odds = TRUE, logOdds = TRUE)
    table <- r$odds

    # THEN it is 12.5 x 14.5 / (0.5 x 7.5) = 48.33, with the log SE
    # sqrt(1/12.5 + 1/0.5 + 1/7.5 + 1/14.5)
    se <- sqrt(1 / 12.5 + 1 / 0.5 + 1 / 7.5 + 1 / 14.5)
    testthat::expect_equal(cellValue(table, 1, "v[o]"), 12.5 * 14.5 / (0.5 * 7.5))
    testthat::expect_equal(cellValue(table, 1, "cil[lo]"), log(48 + 1 / 3) - qnorm(0.975) * se)

    # AND a footnote says so
    testthat::expect_true("Haldane-Anscombe correction applied" %in% table$footnotes)
})

testthat::test_that("contTables: comparative measures need a 2 x 2 table", {
    # GIVEN the 3 x 3 table
    # WHEN the odds ratio is requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", odds = TRUE)

    # THEN it is empty, with a footnote
    testthat::expect_true(is.na(cellValue(r$odds, 1, "v[o]")))
    testthat::expect_equal(r$odds$footnotes, "Available for 2x2 tables only")
})

# Nominal and ordinal measures

testthat::test_that("contTables: contingency coefficient, phi and Cramér's V", {
    # GIVEN the 2 x 2 and 3 x 3 tables
    # WHEN the nominal measures are requested
    r2 <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", contCoef = TRUE, phiCra = TRUE)
    r3 <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", contCoef = TRUE, phiCra = TRUE)

    # THEN they match SPSS's, and V differs from phi beyond 2 x 2
    #   Reference: CROSSTABS /STATISTICS=CC PHI in SPSS 31
    testthat::expect_equal(cellValue(r2$nom, 1, "v[cont]"), 0.34740417, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r2$nom, 1, "v[phi]"), 0.37047929, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r2$nom, 1, "v[cra]"), 0.37047929, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r3$nom, 1, "v[cont]"), 0.48762339, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r3$nom, 1, "v[cra]"), 0.39493751, tolerance = 1e-6)
})

testthat::test_that("contTables: gamma", {
    # GIVEN the 3 x 3 table
    # WHEN gamma is requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", gamma = TRUE)
    table <- r$gamma

    # THEN gamma is (455 - 89) / (455 + 89), with SPSS's asymptotic SE and
    # gamma -/+ 1.96 x SE as the CI
    #   Reference: CROSSTABS /STATISTICS=GAMMA in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "gamma"), (455 - 89) / (455 + 89))
    testthat::expect_equal(cellValue(table, 1, "se"), 0.12545745, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "cil"), 366 / 544 - qnorm(0.975) * 0.12545745, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "ciu"), 366 / 544 + qnorm(0.975) * 0.12545745, tolerance = 1e-6)
})

testthat::test_that("contTables: gamma CI at 90%", {
    # GIVEN a 2 x 2 table with gamma = 0.6 and asymptotic SE = 0.1753
    data <- data.frame(r = factor(c("a", "a", "b", "b")), c = factor(c("A", "B", "A", "B")), n = c(20, 10, 10, 20))

    # WHEN gamma is requested with a 90% CI
    r <- jmv::contTables(data, rows = "r", cols = "c", counts = "n", gamma = TRUE, ciWidth = 90)

    # THEN the limits are 0.6 -/+ 1.645 x 0.1753
    testthat::expect_equal(cellValue(r$gamma, 1, "gamma"), 0.6)
    testthat::expect_equal(cellValue(r$gamma, 1, "cil"), 0.312, tolerance = 1e-3)
    testthat::expect_equal(cellValue(r$gamma, 1, "ciu"), 0.888, tolerance = 1e-3)
})

testthat::test_that("contTables: gamma CI is capped at 1", {
    # GIVEN the 2 x 2 table, with gamma 0.655 and SE 0.201
    # WHEN gamma is requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", gamma = TRUE)

    # THEN the upper limit, 0.655 + 1.96 x 0.201 = 1.05, is shown as 1
    #   Reference: CROSSTABS /STATISTICS=GAMMA in SPSS 31
    testthat::expect_equal(cellValue(r$gamma, 1, "gamma"), 0.65517241, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$gamma, 1, "se"), 0.20130926, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$gamma, 1, "ciu"), 1)
})

testthat::test_that("contTables: Kendall's tau-b", {
    # GIVEN the 3 x 3 table
    # WHEN Kendall's tau-b is requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", taub = TRUE)
    table <- r$taub

    # THEN tau-b matches SPSS's, and its test uses the tie-corrected variance
    # of S, as in SciPy (SPSS tests it with its asymptotic SE instead)
    #   Reference: CROSSTABS /STATISTICS=BTAU in SPSS 31 (tau-b);
    #   scipy.stats.kendalltau(method="asymptotic") in SciPy 1.18.1 (z, p)
    testthat::expect_equal(cellValue(table, 1, "taub"), 0.47906128, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "t"), 3.68841, tolerance = 1e-5)
    testthat::expect_equal(cellValue(table, 1, "p"), 0.00022565981, tolerance = 1e-6)
})

testthat::test_that("contTables: Mantel-Haenszel test for trend", {
    # GIVEN the 2 x 2 table
    # WHEN the test for trend is requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", mh = TRUE)

    # THEN it is (N - 1) r², 37 x 0.3704793² = 5.078431, on 1 df
    #   Reference: Linear-by-Linear Association in CROSSTABS in SPSS 31
    testthat::expect_equal(cellValue(r$mh, 1, "chi2"), 5.0784314, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$mh, 1, "df"), 1)
    testthat::expect_equal(cellValue(r$mh, 1, "p"), 0.02422528, tolerance = 1e-6)
})

testthat::test_that("contTables: Mantel-Haenszel test needs a variable with two levels", {
    # GIVEN the 3 x 3 table
    # WHEN the test for trend is requested
    r <- jmv::contTables(threeByThree, rows = "r", cols = "c", counts = "n", mh = TRUE)

    # THEN it is empty, with a footnote
    testthat::expect_true(is.nan(cellValue(r$mh, 1, "chi2")))
    testthat::expect_equal(r$mh$footnotes, "At least one variable must have two levels")
})

# Residuals

testthat::test_that("contTables: residuals", {
    # GIVEN the 3 x 3 table, where cell 1, 1 has 10 observed and
    # 17 x 15 / 48 = 5.3125 expected
    # WHEN the residuals are requested
    r <- jmv::contTables(
        threeByThree, rows = "r", cols = "c", counts = "n",
        resU = TRUE, resP = TRUE, resS = TRUE, resA = TRUE
    )
    table <- r$postHoc$asDF

    # THEN they are unstandardized O - E, Pearson (O - E) / sqrt(E), and
    # standardized (SPSS's adjusted)
    #   Reference: CROSSTABS /CELLS=RESID SRESID ASRESID in SPSS 31
    testthat::expect_equal(table[["1[resU]"]], c(4.6875, -1.625, -3.0625))
    testthat::expect_equal(table[["1[resP]"]], c(2.0337230, -0.6851602, -1.5194255), tolerance = 1e-6)
    testthat::expect_equal(table[["1[resS]"]], c(3.0520752, -1.0452393, -2.1459997), tolerance = 1e-6)
    testthat::expect_equal(table[["3[resS]"]], c(-2.5372737, -0.2337712, 2.9853281), tolerance = 1e-6)

    # AND the deviance residual is sign(O - E) sqrt(2 (O log(O / E) - (O - E)))
    testthat::expect_equal(table[["1[resA]"]][1], sqrt(2 * (10 * log(10 / 5.3125) - 4.6875)))
})

testthat::test_that("contTables: residuals of a layered table", {
    # GIVEN a 3 x 2 table of counts in two layers
    data <- data.frame(
        r = factor(rep(c("A", "B", "C"), 4)),
        c = factor(rep(c("1", "1", "1", "2", "2", "2"), 2)),
        L = factor(rep(c("I", "II"), each = 6)),
        n = c(8, 17, 3, 3, 0, 9, 14, 6, 12, 5, 9, 11)
    )

    # WHEN the residuals are requested
    r <- jmv::contTables(data, rows = "r", cols = "c", layers = "L", counts = "n", resU = TRUE)
    table <- r$postHoc$asDF

    # THEN each layer has its own: in layer I, cell A 1 has 8 observed and
    # 11 x 28 / 40 = 7.7 expected
    testthat::expect_equal(table[["1[resU]"]][1], 8 - 11 * 28 / 40)
})

testthat::test_that("contTables: names with spaces, symbols and other scripts", {
    # GIVEN the 2 x 2 table, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- twoByTwo
    names(data) <- c("the gröup: a+b", "y^2 * ш", "n ツ")
    levels(data[[1]]) <- c("a 月", "b (月)")
    levels(data[[2]]) <- c("A 'ш'", "B, ш")

    # WHEN the table is requested with χ² and the odds ratio
    r <- jmv::contTables(data, rows = "the gröup: a+b", cols = "y^2 * ш", counts = "n ツ", odds = TRUE)

    # THEN the rows are named after the levels, with their counts
    testthat::expect_equal(r$freqs$asDF[["the gröup: a+b"]], c("a 月", "b (月)", "Total"))
    testthat::expect_equal(r$freqs$asDF[["1[count]"]], c(12, 7, 19))

    # AND χ² and the odds ratio are those of the table
    testthat::expect_equal(cellValue(r$chiSq, 1, "value[chiSq]"), 5.2156863, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$odds, 1, "v[o]"), 4.8)
})

# Rejections

testthat::test_that("contTables: rejects a row variable with one level", {
    # GIVEN a row variable with only level a
    data <- data.frame(r = factor(c("a", "a", "a")), c = factor(c("A", "B", "A")))

    # WHEN the table is requested
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTables(data, rows = "r", cols = "c"),
        "Row variable 'r' contains fewer than 2 levels"
    )
})

testthat::test_that("contTables: rejects a column variable with one level", {
    # GIVEN a column variable with only level A
    data <- data.frame(r = factor(c("a", "b", "a")), c = factor(c("A", "A", "A")))

    # WHEN the table is requested
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTables(data, rows = "r", cols = "c"),
        "Column variable 'c' contains fewer than 2 levels"
    )
})

testthat::test_that("contTables: rejects negative counts", {
    # GIVEN the 2 x 2 table with a count of -5
    data <- twoByTwo
    data$n[2] <- -5

    # WHEN the table is requested
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTables(data, rows = "r", cols = "c", counts = "n"),
        "Counts may not be negative"
    )
})

testthat::test_that("contTables: rejects infinite counts", {
    # GIVEN the 2 x 2 table with an infinite count
    data <- twoByTwo
    data$n[3] <- Inf

    # WHEN the table is requested
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTables(data, rows = "r", cols = "c", counts = "n"),
        "Counts may not be infinite"
    )
})

testthat::test_that("contTables: rejects missing counts", {
    # GIVEN the 2 x 2 table with a missing count
    data <- twoByTwo
    data$n[4] <- NA

    # WHEN the table is requested
    # THEN it is rejected
    testthat::expect_error(
        jmv::contTables(data, rows = "r", cols = "c", counts = "n"),
        "Counts may not contain missing values"
    )
})

# Syntax

testthat::test_that("contTables: generated syntax has an empty formula LHS without counts", {
    # GIVEN a contingency table with rows and columns but no counts variable
    data <- data.frame(dose = factor(c("a", "b", "a", "b")), supp = factor(c("x", "y", "x", "y")))

    # WHEN running the analysis
    results <- jmv::contTables(data = data, rows = "dose", cols = "supp")

    # THEN the generated syntax has an empty formula left-hand side rather
    # than a .COUNTS placeholder
    testthat::expect_match(results$analysis$asSource(), "formula = ~ dose:supp", fixed = TRUE)
})

testthat::test_that("contTables: generated syntax uses the counts variable as formula LHS", {
    # GIVEN a contingency table with a counts variable
    data <- data.frame(dose = factor(c("a", "b", "a", "b")), supp = factor(c("x", "y", "x", "y")), freq = c(1, 2, 3, 4))

    # WHEN running the analysis
    results <- jmv::contTables(data = data, rows = "dose", cols = "supp", counts = "freq")

    # THEN the counts variable appears as the formula's left-hand side
    testthat::expect_match(results$analysis$asSource(), "formula = freq ~ dose:supp", fixed = TRUE)
})

# Plots

testthat::test_that("contTables: bar plot", {
    # GIVEN the 2 x 2 table
    # WHEN a bar plot is requested
    r <- jmv::contTables(twoByTwo, rows = "r", cols = "c", counts = "n", barplot = TRUE)

    # THEN it renders
    expectRenders(r$barplot)
})

testthat::test_that("contTables: bar plot with spaces in variable names", {
    # GIVEN variables called 'su pp' and 'do se'
    data <- ToothGrowth
    data$dose <- factor(data$dose)
    names(data) <- c("len", "su pp", "do se")

    # WHEN a bar plot is requested
    r <- jmv::contTables(data, rows = "su pp", cols = "do se", barplot = TRUE)

    # THEN it renders
    expectRenders(r$barplot)
})
