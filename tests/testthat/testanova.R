# Three groups of unequal size, used throughout this file:
#   a: 2, 4, 6             n 3, mean 4,  sum of squares 8
#   b: 5, 6, 8, 9          n 4, mean 7,  sum of squares 10
#   c: 7, 9, 10, 11, 13    n 5, mean 10, sum of squares 20
#   grand mean 90 / 12 = 7.5
#   between SS 3 * 3.5^2 + 4 * 0.5^2 + 5 * 2.5^2 = 69 on 2 df, MS 34.5
#   within SS 8 + 10 + 20 = 38 on 9 df, MS 38 / 9 = 4.222222
threeGroups <- data.frame(
    score = c(2, 4, 6, 5, 6, 8, 9, 7, 9, 10, 11, 13),
    group = factor(rep(c("a", "b", "c"), c(3, 4, 5)))
)

# A 2 x 2 design with unequal cell sizes, so the types of sums of squares
# differ, used for the two-way tests:
#   a1 b1: 1, 3        n 2, mean 2
#   a1 b2: 4, 5, 6     n 3, mean 5
#   a2 b1: 5, 6, 7     n 3, mean 6
#   a2 b2: 9 to 12     n 4, mean 10.5
#   residual SS 2 + 2 + 2 + 5 = 11 on 8 df, total SS 122.9167
twoWay <- data.frame(
    score = c(1, 3, 4, 5, 6, 5, 6, 7, 9, 10, 11, 12),
    a = factor(rep(c("a1", "a2"), c(5, 7))),
    b = factor(c("b1", "b1", "b2", "b2", "b2", "b1", "b1", "b1", "b2", "b2", "b2", "b2"))
)

# Statistics

testthat::test_that("ANOVA: sums of squares, F and p", {
    # GIVEN three groups of three, four and five
    # WHEN a one-way ANOVA is run
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group")

    # THEN the group row has the between-groups SS, df and MS
    testthat::expect_equal(cellValue(r$main, "group", "ss"), 69, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "group", "df"), 2)
    testthat::expect_equal(cellValue(r$main, "group", "ms"), 34.5, tolerance = 1e-6)

    # AND the residuals row has the within-groups SS, df and MS
    testthat::expect_equal(cellValue(r$main, "", "ss"), 38, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, "", "df"), 9)
    testthat::expect_equal(cellValue(r$main, "", "ms"), 4.222222, tolerance = 1e-6)

    # AND F is the ratio of the two MS
    #   F = 34.5 / (38 / 9) = 8.171053
    testthat::expect_equal(cellValue(r$main, "group", "F"), 8.171053, tolerance = 1e-6)

    # AND p is the upper tail of F on 2 and 9 df
    #   Reference: pf(8.171053, 2, 9, lower.tail = FALSE) in R 4.6.0
    testthat::expect_equal(cellValue(r$main, "group", "p"), 0.0094798, tolerance = 1e-6)
})

testthat::test_that("ANOVA: type 1 sums of squares", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the ANOVA uses type 1 sums of squares
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), ss = "1")

    # THEN each term's SS is added in order: a, then b, then a:b
    #   Reference: UNIANOVA score BY a b /METHOD=SSTYPE(1) /DESIGN=a b a*b in SPSS 31
    testthat::expect_equal(cellValue(r$main, 1, "ss"), 66.40238, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 2, "ss"), 43.92605, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 3, "ss"), 1.588235, tolerance = 1e-6)
})

testthat::test_that("ANOVA: type 2 sums of squares", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the ANOVA uses type 2 sums of squares
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), ss = "2")

    # THEN each main effect is adjusted for the other, but not for a:b
    #   Reference: UNIANOVA score BY a b /METHOD=SSTYPE(2) /DESIGN=a b a*b in SPSS 31
    testthat::expect_equal(cellValue(r$main, 1, "ss"), 69.46891, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 2, "ss"), 43.92605, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 3, "ss"), 1.588235, tolerance = 1e-6)
})

testthat::test_that("ANOVA: type 3 sums of squares", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the ANOVA uses type 3 sums of squares (the default)
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"))

    # THEN each term is adjusted for all the others
    #   Reference: UNIANOVA score BY a b /METHOD=SSTYPE(3) /DESIGN=a b a*b in SPSS 31
    testthat::expect_equal(cellValue(r$main, 1, "ss"), 63.70588, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 2, "ss"), 39.70588, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 3, "ss"), 1.588235, tolerance = 1e-6)

    # AND the residuals are the same for every type: 11 on 8 df
    testthat::expect_equal(cellValue(r$main, 4, "ss"), 11, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 4, "df"), 8)
})

testthat::test_that("ANOVA: eta squared and omega squared", {
    # GIVEN three groups of three, four and five
    # WHEN eta squared and omega squared are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", effectSize = c("eta", "omega"))

    # THEN eta squared is the between SS over the total SS
    #   eta squared = 69 / (69 + 38) = 0.6448598
    testthat::expect_equal(cellValue(r$main, "group", "etaSq"), 0.6448598, tolerance = 1e-6)

    # AND omega squared corrects it for the error variance
    #   omega squared = (69 - 2 * 38/9) / (107 + 38/9) = 0.5444555
    testthat::expect_equal(cellValue(r$main, "group", "omegaSq"), 0.5444555, tolerance = 1e-6)
})

testthat::test_that("ANOVA: eta squared divides by the sum of the table's SS", {
    # GIVEN a 2 x 2 design with unequal cell sizes, where the type 3 sums of
    # squares (63.70588, 39.70588, 1.588235 and 11) add up to 116, not the
    # total SS of 122.9167
    # WHEN eta squared and omega squared are requested
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), effectSize = c("eta", "omega"))

    # THEN eta squared for a divides by the sum of the table's SS, as JASP,
    # effectsize and pingouin do (SAS divides by the total SS instead)
    #   63.70588 / 116 = 0.5491886
    #   Reference: eta_squared(car::Anova(lm(score ~ a * b), type = 3),
    #   partial = FALSE) in effectsize 1.0.3, and pingouin.anova(ss_type = 3,
    #   effsize = "n2") in pingouin 0.7.0
    testthat::expect_equal(cellValue(r$main, 1, "etaSq"), 0.5491886, tolerance = 1e-6)

    # AND so does omega squared
    #   (63.70588 - 1 * 11/8) / (116 + 11/8) = 0.5310405
    #   Reference: omega_squared(..., partial = FALSE) in effectsize 1.0.3
    testthat::expect_equal(cellValue(r$main, 1, "omegaSq"), 0.5310405, tolerance = 1e-6)
})

testthat::test_that("ANOVA: partial eta squared", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN partial eta squared is requested
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), effectSize = "partEta")

    # THEN each term's SS is divided by itself plus the residual SS
    #   a:   63.70588 / (63.70588 + 11) = 0.8527559
    #   b:   39.70588 / (39.70588 + 11) = 0.7830626
    #   a:b: 1.588235 / (1.588235 + 11) = 0.1261682
    #   Reference: UNIANOVA score BY a b /PRINT=ETASQ /DESIGN=a b a*b in SPSS 31
    testthat::expect_equal(cellValue(r$main, 1, "etaSqP"), 0.8527559, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 2, "etaSqP"), 0.7830626, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, 3, "etaSqP"), 0.1261682, tolerance = 1e-6)
})

testthat::test_that("ANOVA: overall model test", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the overall model test is requested
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), modelTest = TRUE)

    # THEN its SS is the total SS minus the residual SS, on 3 df
    #   SS = 122.9167 - 11 = 111.9167
    #   Reference: UNIANOVA score BY a b /DESIGN=a b a*b (Corrected Model) in SPSS 31
    testthat::expect_equal(cellValue(r$main, ".", "ss"), 111.9167, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$main, ".", "df"), 3)

    # AND F is its MS over the residual MS
    #   F = (111.9167 / 3) / (11 / 8) = 27.13131
    testthat::expect_equal(cellValue(r$main, ".", "F"), 27.13131, tolerance = 1e-6)
})

testthat::test_that("ANOVA: the overall model test is the same for every type of sums of squares", {
    # GIVEN a 2 x 2 design with unequal cell sizes, where the rows add up to
    # 111.9167 with type 1, 114.9832 with type 2 and 105 with type 3
    # WHEN the overall model test is requested with each type
    r1 <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), modelTest = TRUE, ss = "1")
    r2 <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), modelTest = TRUE, ss = "2")
    r3 <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), modelTest = TRUE, ss = "3")

    # THEN its SS is always the total SS minus the residual SS
    #   SS = 122.9167 - 11 = 111.9167
    testthat::expect_equal(cellValue(r1$main, ".", "ss"), 111.9167, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r2$main, ".", "ss"), 111.9167, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r3$main, ".", "ss"), 111.9167, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Levene's test", {
    # GIVEN three groups of three, four and five
    # WHEN Levene's test is requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", homo = TRUE)

    # THEN F is the ANOVA F of the absolute residuals
    #   a: 2, 0, 2 (mean 4/3); b: 2, 1, 1, 2 (mean 1.5); c: 3, 1, 0, 1, 3 (mean 1.6)
    #   between SS 0.1333333 on 2 df, within SS 10.86667 on 9 df
    #   F = (0.1333333 / 2) / (10.86667 / 9) = 0.05521472
    testthat::expect_equal(cellValue(r$assump$homo, 1, "F"), 0.05521472, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df1"), 2)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df2"), 9)

    # AND p matches SPSS's Levene's test based on the mean
    #   Reference: UNIANOVA score BY group /PRINT=HOMOGENEITY in SPSS 31
    testthat::expect_equal(cellValue(r$assump$homo, 1, "p"), 0.9465999, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Levene's test compares every cell of a two-way design", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN Levene's test is requested
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), homo = TRUE)

    # THEN F is the one-way ANOVA F of the absolute residuals over the 4 cells
    #   a1 b1: 1, 1 (mean 1); a1 b2: 1, 0, 1 (mean 2/3); a2 b1: 1, 0, 1 (mean 2/3)
    #   a2 b2: 1.5, 0.5, 0.5, 1.5 (mean 1)
    #   between SS 1/3 on 3 df, within SS 2/3 + 2/3 + 1 = 7/3 on 8 df
    #   F = (1/3 / 3) / (7/3 / 8) = 0.3809524
    testthat::expect_equal(cellValue(r$assump$homo, 1, "F"), 0.3809524, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df1"), 3)
    testthat::expect_equal(cellValue(r$assump$homo, 1, "df2"), 8)
})

testthat::test_that("ANOVA: Shapiro-Wilk test of the residuals", {
    # GIVEN three groups of three, four and five
    # WHEN the normality test is requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", norm = TRUE)

    # THEN it tests the residuals from each group's mean
    #   Reference: shapiro.test(c(-2, 0, 2, -2, -1, 1, 2, -3, -1, 0, 1, 3)) in R 4.6.0
    testthat::expect_equal(cellValue(r$assump$norm, 1, "s[sw]"), 0.9650165, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$assump$norm, 1, "p[sw]"), 0.852287, tolerance = 1e-6)
})

testthat::test_that("ANOVA: deviation contrasts", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN deviation contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "deviation")))

    # THEN each level but the first is compared to the mean of the means, 7
    #   b: 7 - 7 = 0; c: 10 - 7 = 3
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=DEVIATION(1) in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), 0, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), 3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "se"), 0.8481401, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "se"), 0.8055875, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "p"), 0.004741290, tolerance = 1e-6)
})

testthat::test_that("ANOVA: simple contrasts", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN simple contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "simple")))

    # THEN each level is compared to the first
    #   b - a = 3; c - a = 6
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=SIMPLE(1) in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), 3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), 6, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "se"), 1.569383, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "p"), 0.003118158, tolerance = 1e-6)
})

testthat::test_that("ANOVA: simple contrasts against the last level", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN simple contrasts against the last level are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "simple_k")))

    # THEN each level is compared to the last
    #   a - c = -6; b - c = -3
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=SIMPLE in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), -6, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), -3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "se"), 1.378405, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "p"), 0.05750812, tolerance = 1e-6)
})

testthat::test_that("ANOVA: difference contrasts", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN difference contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "difference")))

    # THEN each level is compared to the mean of the levels before it
    #   b - a = 3; c - (4 + 7) / 2 = 4.5
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=DIFFERENCE in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), 3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), 4.5, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "se"), 1.208381, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "p"), 0.004741290, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Helmert contrasts", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN Helmert contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "helmert")))

    # THEN each level is compared to the mean of the levels after it
    #   a - (7 + 10) / 2 = -4.5; b - c = -3
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=HELMERT in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), -4.5, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), -3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "se"), 1.372009, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "p"), 0.009531355, tolerance = 1e-6)
})

testthat::test_that("ANOVA: repeated contrasts", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN repeated contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "repeated")))

    # THEN each level is compared to the next
    #   a - b = -3; b - c = -3
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=REPEATED in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "est"), -3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 2, "est"), -3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "se"), 1.569383, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], 1, "p"), 0.08823828, tolerance = 1e-6)
})

testthat::test_that("ANOVA: polynomial contrasts", {
    # GIVEN three groups with means 4, 7 and 10, rising evenly
    # WHEN polynomial contrasts are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", contrasts = list(list(var = "group", type = "polynomial")))

    # THEN the linear contrast uses the orthonormal weights -1, 0, 1 over sqrt(2)
    #   (10 - 4) / sqrt(2) = 4.242641
    #   Reference: UNIANOVA score BY group /CONTRAST(group)=POLYNOMIAL in SPSS 31
    testthat::expect_equal(cellValue(r$contrasts[[1]], "linear", "est"), 4.242641, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], "linear", "se"), 1.061097, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$contrasts[[1]], "linear", "p"), 0.003118158, tolerance = 1e-6)

    # AND the quadratic contrast is 0, as the means lie on a line
    testthat::expect_equal(cellValue(r$contrasts[[1]], "quadratic", "est"), 0, tolerance = 1e-6)
})

testthat::test_that("ANOVA: post hoc differences without correction", {
    # GIVEN three groups with means 4, 7 and 10
    # WHEN post hoc tests without correction are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocCorr = "none")

    # THEN a - b is -3, with se sqrt(38/9 * (1/3 + 1/4)) = 1.569383
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "md"), -3, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "se"), 1.569383, tolerance = 1e-6)

    # AND t is md / se on the residual df
    #   t = -3 / 1.569383 = -1.911579
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "t"), -1.911579, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "df"), 9)

    # AND p is two-sided
    #   Reference: 2 * pt(-1.911579, 9) in R 4.6.0
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pnone"), 0.08823828, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Tukey post hoc p", {
    # GIVEN three groups of three, four and five
    # WHEN Tukey post hoc tests are requested (the default)
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group)

    # THEN p follows the Tukey-Kramer test
    #   Reference: UNIANOVA score BY group /POSTHOC=group(TUKEY) in SPSS 31
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "ptukey"), 0.1908643, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 2, "ptukey"), 0.007880875, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 3, "ptukey"), 0.1290901, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Scheffe post hoc p", {
    # GIVEN three groups of three, four and five
    # WHEN Scheffe post hoc tests are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocCorr = "scheffe")

    # THEN p follows Scheffe's test
    #   Reference: UNIANOVA score BY group /POSTHOC=group(SCHEFFE) in SPSS 31
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pscheffe"), 0.2157969, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 2, "pscheffe"), 0.01010160, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 3, "pscheffe"), 0.1491421, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Bonferroni post hoc p", {
    # GIVEN three groups of three, four and five
    # WHEN Bonferroni post hoc tests are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocCorr = "bonf")

    # THEN p is the uncorrected p times the 3 comparisons
    #   3 * 0.08823828 = 0.2647148
    #   3 * 0.003118158 = 0.009354474
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pbonferroni"), 0.2647148, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 2, "pbonferroni"), 0.009354474, tolerance = 1e-6)
})

testthat::test_that("ANOVA: Holm post hoc p", {
    # GIVEN three groups of three, four and five
    # WHEN Holm post hoc tests are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocCorr = "holm")

    # THEN the uncorrected p's, smallest first, are multiplied by 3, 2 and 1,
    # and never fall below the one before
    #   a - c: 3 * 0.003118158 = 0.009354474
    #   b - c: 2 * 0.05750812  = 0.1150162
    #   a - b: 1 * 0.08823828, raised to 0.1150162
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "pholm"), 0.1150162, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 2, "pholm"), 0.009354474, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 3, "pholm"), 0.1150162, tolerance = 1e-6)
})

testthat::test_that("ANOVA: post hoc Cohen's d and its confidence interval", {
    # GIVEN three groups of three, four and five
    # WHEN Cohen's d and its 95% CI are requested for the post hoc tests
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocES = "d", postHocEsCi = TRUE)

    # THEN d is the difference over the residual SD
    #   d = -3 / sqrt(38/9) = -1.459993
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "d"), -1.459993, tolerance = 1e-6)

    # AND its CI allows for the uncertainty in the SD on 9 df
    #   se(d) = sqrt((1.569383 / sqrt(38/9))^2 + 1.459993^2 / (2 * 9)) = 0.8377081
    #   d +/- qt(0.975, 9) * 0.8377081
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "dlower"), -3.355020, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "dupper"), 0.4350339, tolerance = 1e-6)
})

testthat::test_that("ANOVA: post hoc Cohen's d confidence interval at another width", {
    # GIVEN three groups of three, four and five
    # WHEN Cohen's d and its 90% CI are requested for the post hoc tests
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", postHoc = ~group, postHocES = "d", postHocEsCi = TRUE, postHocEsCiWidth = 90)

    # THEN the CI is d +/- qt(0.95, 9) * 0.8377081
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "dlower"), -2.995606, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "dupper"), 0.07562024, tolerance = 1e-6)
})

testthat::test_that("ANOVA: estimated marginal means", {
    # GIVEN three groups of three, four and five
    # WHEN the marginal means of group are requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", emMeans = ~group, emmTables = TRUE)
    table <- r$emm[[1]]$emmTable

    # THEN each is the group's mean, with se sqrt(38/9 / n)
    #   a: 4, sqrt(38/9 / 3) = 1.186342
    testthat::expect_equal(cellValue(table, 1, "mean"), 4, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "se"), 1.186342, tolerance = 1e-6)

    # AND the CI is the mean +/- qt(0.975, 9) * se
    #   Reference: UNIANOVA score BY group /EMMEANS=TABLES(group) in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "lower"), 1.316308, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "upper"), 6.683692, tolerance = 1e-6)
})

testthat::test_that("ANOVA: estimated marginal means at another CI width", {
    # GIVEN three groups of three, four and five
    # WHEN the marginal means of group are requested with a 90% CI
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", emMeans = ~group, emmTables = TRUE, ciWidthEmm = 90)

    # THEN the CI is 4 +/- qt(0.95, 9) * 1.186342
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "lower"), 1.825301, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "upper"), 6.174699, tolerance = 1e-6)
})

testthat::test_that("ANOVA: marginal means weigh each cell equally by default", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the marginal means of a are requested
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), emMeans = ~a, emmTables = TRUE)

    # THEN each is the mean of its cell means
    #   a1: (2 + 5) / 2 = 3.5; a2: (6 + 10.5) / 2 = 8.25
    #   Reference: UNIANOVA score BY a b /EMMEANS=TABLES(a) in SPSS 31
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "mean"), 3.5, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 2, "mean"), 8.25, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "se"), 0.5352180, tolerance = 1e-6)
})

testthat::test_that("ANOVA: marginal means weighted by cell size", {
    # GIVEN a 2 x 2 design with unequal cell sizes
    # WHEN the marginal means of a are requested, weighted by cell size
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), emMeans = ~a, emmTables = TRUE, emmWeights = FALSE)

    # THEN each is the mean of its observations
    #   a1: (1 + 3 + 4 + 5 + 6) / 5 = 3.8; a2: 60 / 7 = 8.571429
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "mean"), 3.8, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 2, "mean"), 8.571429, tolerance = 1e-6)

    # AND its se is sqrt(11/8 / 5) = 0.5244044
    testthat::expect_equal(cellValue(r$emm[[1]]$emmTable, 1, "se"), 0.5244044, tolerance = 1e-6)
})

# Output shape

testthat::test_that("ANOVA: one row per model term, then the residuals", {
    # GIVEN a 2 x 2 design
    # WHEN the full factorial model is run
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"))

    # THEN the rows are a, b, a:b and the residuals
    testthat::expect_equal(r$main$asDF$name, c("a", "b", "a:b", "Residuals"))
})

testthat::test_that("ANOVA: only the model terms chosen", {
    # GIVEN a 2 x 2 design
    # WHEN the model has the main effects only
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), modelTerms = list("a", "b"))

    # THEN there is no a:b row
    testthat::expect_equal(r$main$asDF$name, c("a", "b", "Residuals"))
})

testthat::test_that("ANOVA: a formula gives the same results as dep and factors", {
    # GIVEN a 2 x 2 design
    # WHEN the model is given as a formula, and as dep and factors
    r <- jmv::ANOVA(formula = score ~ a + b + a:b, data = twoWay)
    plain <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"))

    # THEN the tables are the same
    testthat::expect_equal(r$main$asDF, plain$main$asDF)
})

testthat::test_that("ANOVA: post hoc tests for an interaction compare every pair of cells", {
    # GIVEN a 2 x 2 design
    # WHEN post hoc tests are requested for a:b
    r <- jmv::ANOVA(twoWay, dep = "score", factors = c("a", "b"), postHoc = list(c("a", "b")))

    # THEN there are 4 * 3 / 2 = 6 comparisons
    testthat::expect_equal(nrow(r$postHoc[[1]]$asDF), 6)
})

testthat::test_that("ANOVA: post hoc t, Cohen's d and its CI follow the direction of reversed comparisons", {
    # GIVEN a 2 x 2 design with cell means a1:b1 = 2, a1:b2 = 8, a2:b1 = 5, a2:b2 = 3
    # and a residual SD of 1
    data <- data.frame(
        a = factor(rep(c("a1", "a2"), each = 6)),
        b = factor(rep(rep(c("b1", "b2"), each = 3), 2)),
        y = c(1, 3, 2, 8, 7, 9, 5, 4, 6, 3, 2, 4)
    )

    # WHEN Cohen's d and its CI are requested for the post hoc tests on the
    # interaction
    r <- jmv::ANOVA(
        data, dep = "y", factors = c("a", "b"), postHoc = list(c("a", "b")),
        postHocES = "d", postHocEsCi = TRUE
    )

    # THEN the comparison shown as a1:b2 - a2:b1 has md 8 - 5 = 3 and d = 3 / 1
    table <- r$postHoc[[1]]$asDF
    row <- table[table$a1 == "a1" & table$b1 == "b2" & table$a2 == "a2" & table$b2 == "b1", ]
    testthat::expect_equal(row$md, 3)
    testthat::expect_equal(row$d, 3)

    # AND t has the same sign
    #   t = 3 / sqrt(1 * (1/3 + 1/3)) = 3.674235
    testthat::expect_equal(row$t, 3.674235, tolerance = 1e-6)

    # AND the CI is around 3, with its lower limit first
    #   se(d) = sqrt(2/3 + 3^2 / (2 * 8)) = 1.108678
    #   3 +/- qt(0.975, 8) * 1.108678
    testthat::expect_equal(row$dlower, 0.4433842, tolerance = 1e-6)
    testthat::expect_equal(row$dupper, 5.556616, tolerance = 1e-6)
})

# Data handling

testthat::test_that("ANOVA: rows missing the dependent variable or a factor are left out", {
    # GIVEN three groups plus a row missing its score and a row missing its group
    data <- rbind(threeGroups, data.frame(score = c(NA, 20), group = factor(c("a", NA))))

    # WHEN the ANOVA is run
    r <- jmv::ANOVA(data, dep = "score", factors = "group")

    # THEN the residual df is still 12 - 3 = 9
    testthat::expect_equal(cellValue(r$main, "", "df"), 9)
})

testthat::test_that("ANOVA: the order of the factor's levels orders the post hoc comparisons", {
    # GIVEN three groups, with c as the first level
    data <- threeGroups
    data$group <- factor(data$group, levels = c("c", "b", "a"))

    # WHEN post hoc tests are requested
    r <- jmv::ANOVA(data, dep = "score", factors = "group", postHoc = ~group)

    # THEN the first comparison is c - b = 10 - 7 = 3
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "group1"), "c")
    testthat::expect_equal(cellValue(r$postHoc[[1]], 1, "md"), 3, tolerance = 1e-6)
})

testthat::test_that("ANOVA: names with spaces, symbols and other scripts", {
    # GIVEN the 2 x 2 design, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- twoWay
    names(data) <- c("my scöre~ツ", "the gröup: a+b", "y^2 * ш")
    levels(data[[2]]) <- c("a1 月", "a2 (月)")
    levels(data[[3]]) <- c("b1 'ш'", "b2, ш")

    # WHEN the ANOVA is run with post hoc tests, contrasts and marginal
    # means, as is the design with plain names
    run <- function(data) {
        n <- names(data)
        jmv::ANOVA(
            data, dep = n[1], factors = n[2:3], postHoc = list(n[2:3]),
            contrasts = list(list(var = n[2], type = "simple")),
            emMeans = list(n[2:3]), emmTables = TRUE
        )
    }
    r <- run(data)
    plain <- run(twoWay)

    # THEN the terms are named after the variables
    testthat::expect_equal(
        r$main$asDF$name,
        c("the gröup: a+b", "y^2 * ш", "the gröup: a+b:y^2 * ш", "Residuals")
    )

    # AND the results are those with plain names
    testthat::expect_equal(r$main$asDF$F, plain$main$asDF$F)
    testthat::expect_equal(r$contrasts[[1]]$asDF$est, plain$contrasts[[1]]$asDF$est)
    testthat::expect_equal(r$postHoc[[1]]$asDF$t, plain$postHoc[[1]]$asDF$t)
    testthat::expect_equal(r$emm[[1]]$emmTable$asDF$mean, plain$emm[[1]]$emmTable$asDF$mean)

    # AND the marginal means are labelled with the original level names
    table <- r$emm[[1]]$emmTable
    labels <- function(var) sapply(1:4, function(i) cellValue(table, i, var))
    testthat::expect_equal(labels("the gröup: a+b"), c("a1 月", "a2 (月)", "a1 月", "a2 (月)"))
    testthat::expect_equal(labels("y^2 * ш"), c("b1 'ш'", "b1 'ш'", "b2, ш", "b2, ш"))
})

testthat::test_that("ANOVA: a backslash in a name", {
    # GIVEN three groups, in variables with backslashes in their names
    data <- threeGroups
    names(data) <- c("my\\score", "the\\group")

    # WHEN the ANOVA is run
    r <- jmv::ANOVA(data, dep = "my\\score", factors = "the\\group")

    # THEN F is the same as with plain names
    testthat::expect_equal(cellValue(r$main, "the\\group", "F"), 8.171053, tolerance = 1e-6)
})

# Rejections and notices

testthat::test_that("ANOVA: rejects a model that fits perfectly", {
    # GIVEN a factor with a level for every row
    data <- data.frame(score = c(90, 87, 75, 60, 35, 50, 65, 70), group = factor(1:8))

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(jmv::ANOVA(data, dep = "score", factors = "group"), "perfect fit")
})

testthat::test_that("ANOVA: rejects a dependent variable with one value", {
    # GIVEN a score that is always 1
    data <- data.frame(score = rep(1, 7), group = factor(c(1, 2, 1, 2, 1, 2, 1)))

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ANOVA(data, dep = "score", factors = "group"),
        "Dependent variable 'score' contains only one unique value",
        fixed = TRUE
    )
})

testthat::test_that("ANOVA: rejects data with no complete rows", {
    # GIVEN a factor that is always missing
    data <- data.frame(score = 1:7, group = factor(rep(NA, 7)))

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ANOVA(data, dep = "score", factors = "group"),
        "The dataset contains 0 rows",
        fixed = TRUE
    )
})

testthat::test_that("ANOVA: rejects infinite values", {
    # GIVEN a score with an infinite value
    data <- data.frame(score = c(1:6, Inf), group = factor(rep(1:2, length.out = 7)))

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ANOVA(data, dep = "score", factors = "group"),
        "Dependent variable 'score' contains infinite values",
        fixed = TRUE
    )
})

testthat::test_that("ANOVA: rejects a factor with one level", {
    # GIVEN a factor whose rows are all a
    data <- data.frame(score = c(1, 2, 3), group = factor(c("a", "a", "a")))

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ANOVA(data, dep = "score", factors = "group"),
        "Factor 'group' contains only a single level",
        fixed = TRUE
    )
})

testthat::test_that("ANOVA: rejects a factor with an empty level", {
    # GIVEN three groups, where no row is in b
    data <- threeGroups[threeGroups$group != "b", ]

    # WHEN the ANOVA is run
    # THEN it is rejected
    testthat::expect_error(
        jmv::ANOVA(data, dep = "score", factors = "group"),
        "Factor 'group' contains levels with no observations: 'b'",
        fixed = TRUE
    )
})

testthat::test_that("ANOVA: post hoc tests with an empty interaction cell", {
    # GIVEN a 2 x 2 design where cell a2:b2 has no observations, with cell
    # means a1:b1 = 2 and a2:b1 = 5 and a residual SD of 1
    data <- data.frame(
        a = factor(c("a1", "a1", "a1", "a2", "a2", "a2", "a1", "a1", "a1"), levels = c("a1", "a2")),
        b = factor(c("b1", "b1", "b1", "b1", "b1", "b1", "b2", "b2", "b2"), levels = c("b1", "b2")),
        y = c(1, 3, 2, 5, 4, 6, 8, 7, 9)
    )

    # WHEN post hoc tests with Cohen's d are requested on the interaction
    r <- jmv::ANOVA(data, dep = "y", factors = c("a", "b"), postHoc = list(c("a", "b")), postHocES = "d")

    # THEN the estimable comparison a1:b1 - a2:b1 has md -3 and d = -3 / 1
    table <- r$postHoc[[1]]$asDF
    row <- table[table$a1 == "a1" & table$b1 == "b1" & table$a2 == "a2" & table$b2 == "b1", ]
    testthat::expect_equal(row$md, -3)
    testthat::expect_equal(row$d, -3)
})

# Plots

testthat::test_that("ANOVA: draws the marginal means plot", {
    # GIVEN three groups
    # WHEN the marginal means plot of group is requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", emMeans = ~group)

    # THEN it renders
    expectRenders(r$emm[[1]]$emmPlot)
})

testthat::test_that("ANOVA: draws the Q-Q plot", {
    # GIVEN three groups
    # WHEN the Q-Q plot is requested
    r <- jmv::ANOVA(threeGroups, dep = "score", factors = "group", qq = TRUE)

    # THEN it renders
    expectRenders(r$assump$qq)
})
