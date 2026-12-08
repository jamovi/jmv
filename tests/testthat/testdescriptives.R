# Twelve cases of x, one missing, used throughout this file:
#   sorted: 2.5, 3, 3.5, 4, 4, 4, 5.5, 6, 7, 9.5, 11 (n = 11, sum 60)
#   group a: 2.5, 4, 4, 5.5, 3.5          (n 5, mean 3.9)
#   group b: 7, 3, 9.5, 6, 4, 11, missing (n 6, mean 6.75)
descData <- data.frame(
    x = c(2.5, 4, 4, 5.5, 7, 3, 9.5, 6, 4, 11, NA, 3.5),
    g = factor(c("a", "a", "a", "a", "b", "b", "b", "b", "b", "b", "b", "a"))
)

# Statistics

testthat::test_that("descriptives: N, missing, mean, median, sum, minimum and maximum", {
    # GIVEN 11 values and a missing one
    # WHEN the descriptives are requested with the sum and range
    r <- jmv::descriptives(descData, vars = "x", sum = TRUE, range = TRUE)
    table <- r$descriptives

    # THEN they are counted and summarised by hand
    #   mean 60 / 11 = 5.454545; median the 6th sorted value, 4
    testthat::expect_equal(cellValue(table, 1, "x[n]"), 11)
    testthat::expect_equal(cellValue(table, 1, "x[missing]"), 1)
    testthat::expect_equal(cellValue(table, 1, "x[mean]"), 60 / 11)
    testthat::expect_equal(cellValue(table, 1, "x[median]"), 4)
    testthat::expect_equal(cellValue(table, 1, "x[sum]"), 60)
    testthat::expect_equal(cellValue(table, 1, "x[min]"), 2.5)
    testthat::expect_equal(cellValue(table, 1, "x[max]"), 11)
    testthat::expect_equal(cellValue(table, 1, "x[range]"), 8.5)
})

testthat::test_that("descriptives: SD, variance and SE of the mean", {
    # GIVEN 11 values and a missing one
    # WHEN the SD, variance and SE are requested
    r <- jmv::descriptives(descData, vars = "x", variance = TRUE, se = TRUE)
    table <- r$descriptives

    # THEN they divide by n - 1
    #   Reference: FREQUENCIES x /STATISTICS=ALL in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "x[sd]"), 2.7336290, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "x[variance]"), 7.4727273, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "x[se]"), 0.8242201, tolerance = 1e-6)
})

testthat::test_that("descriptives: CI of the mean at 95% and 90%", {
    # GIVEN 11 values and a missing one
    # WHEN the CI of the mean is requested at 95% and 90%
    r95 <- jmv::descriptives(descData, vars = "x", ci = TRUE)
    r90 <- jmv::descriptives(descData, vars = "x", ci = TRUE, ciWidth = 90)

    # THEN it uses t on 10 df
    #   Reference: EXAMINE x /CINTERVAL 95 and 90 in SPSS 31
    testthat::expect_equal(cellValue(r95$descriptives, 1, "x[ciLower]"), 3.6180685, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r95$descriptives, 1, "x[ciUpper]"), 7.2910224, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r90$descriptives, 1, "x[ciLower]"), 3.9606785, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r90$descriptives, 1, "x[ciUpper]"), 6.9484124, tolerance = 1e-6)

    # AND a note says so
    testthat::expect_match(r95$descriptives$notes$ci$note, "t-distribution with N - 1 degrees of freedom")
})

testthat::test_that("descriptives: skewness and kurtosis with their SEs", {
    # GIVEN 11 values and a missing one
    # WHEN skewness and kurtosis are requested
    r <- jmv::descriptives(descData, vars = "x", skew = TRUE, kurt = TRUE)
    table <- r$descriptives

    # THEN they match SPSS's
    #   Reference: FREQUENCIES x /STATISTICS=ALL in SPSS 31
    testthat::expect_equal(cellValue(table, 1, "x[skew]"), 1.0968118, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "x[seSkew]"), 0.6606875, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "x[kurt]"), 0.2978186, tolerance = 1e-6)
    testthat::expect_equal(cellValue(table, 1, "x[seKurt]"), 1.2794158, tolerance = 1e-6)
})

testthat::test_that("descriptives: skewness and kurtosis are empty with too few cases", {
    # GIVEN 2 cases, too few for skewness, and 3 cases, too few for kurtosis
    two <- data.frame(x = c(1, 4))
    three <- data.frame(x = c(1, 4, 6))

    # WHEN skewness and kurtosis are requested
    # THEN no warning is given
    testthat::expect_no_warning(r2 <- jmv::descriptives(two, vars = "x", skew = TRUE, kurt = TRUE))
    r3 <- jmv::descriptives(three, vars = "x", skew = TRUE, kurt = TRUE)

    # AND the statistics that need more cases are empty, not infinite
    #   Reference: FREQUENCIES /STATISTICS=SKEWNESS SESKEW KURTOSIS SEKURT in SPSS 31
    testthat::expect_true(is.nan(cellValue(r2$descriptives, 1, "x[skew]")))
    testthat::expect_true(is.nan(cellValue(r2$descriptives, 1, "x[seSkew]")))
    testthat::expect_true(is.nan(cellValue(r3$descriptives, 1, "x[kurt]")))
    testthat::expect_true(is.nan(cellValue(r3$descriptives, 1, "x[seKurt]")))

    # BUT the skewness of 3 cases is shown
    testthat::expect_equal(cellValue(r3$descriptives, 1, "x[seSkew]"), 1.2247449, tolerance = 1e-6)
})

testthat::test_that("descriptives: Shapiro-Wilk test", {
    # GIVEN 11 values and a missing one
    # WHEN the Shapiro-Wilk test is requested
    r <- jmv::descriptives(descData, vars = "x", sw = TRUE)

    # THEN it matches SPSS's
    #   Reference: EXAMINE x /PLOT NPPLOT in SPSS 31
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[sww]"), 0.8773908, tolerance = 1e-6)
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[sw]"), 0.09638986, tolerance = 1e-6)
})

testthat::test_that("descriptives: mode", {
    # GIVEN 11 values, of which 4 occurs three times
    # WHEN the mode is requested
    r <- jmv::descriptives(descData, vars = "x", mode = TRUE)

    # THEN it is 4, with no footnote
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[mode]"), 4)
    testthat::expect_length(r$descriptives$footnotes, 0)
})

testthat::test_that("descriptives: the first of several modes, with a footnote", {
    # GIVEN 1, 1, 2, 2, 3, where 1 and 2 both occur twice
    data <- data.frame(x = c(1, 1, 2, 2, 3))

    # WHEN the mode is requested
    r <- jmv::descriptives(data, vars = "x", mode = TRUE)

    # THEN the first, 1, is shown, and a footnote says there are more
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[mode]"), 1)
    testthat::expect_equal(r$descriptives$footnotes, "More than one mode exists, only the first is reported")
})

testthat::test_that("descriptives: quartiles and IQR", {
    # GIVEN 11 values and a missing one
    # WHEN the quartiles and IQR are requested
    r <- jmv::descriptives(descData, vars = "x", pcEqGr = TRUE, iqr = TRUE)
    table <- r$descriptives

    # THEN they interpolate between the sorted values at 1 + p * 10, as R's
    # default quantile (type 7); SPSS's own definition gives an IQR of 3.5
    #   25th: position 3.5, between 3.5 and 4 = 3.75
    #   75th: position 8.5, between 6 and 7   = 6.5
    testthat::expect_equal(cellValue(table, 1, "x[quant1]"), 3.75)
    testthat::expect_equal(cellValue(table, 1, "x[quant2]"), 4)
    testthat::expect_equal(cellValue(table, 1, "x[quant3]"), 6.5)
    testthat::expect_equal(cellValue(table, 1, "x[iqr]"), 2.75)
})

testthat::test_that("descriptives: chosen percentiles", {
    # GIVEN 11 values and a missing one
    # WHEN the 10th and 90th percentiles are requested
    r <- jmv::descriptives(descData, vars = "x", pc = TRUE, pcValues = "10,90")
    table <- r$descriptives

    # THEN they are the 2nd and 10th sorted values, at positions 1 + p * 10
    testthat::expect_equal(cellValue(table, 1, "x[perc1]"), 3)
    testthat::expect_equal(cellValue(table, 1, "x[perc2]"), 9.5)
})

testthat::test_that("descriptives: split by a grouping variable", {
    # GIVEN groups a and b
    # WHEN the descriptives are split by g
    r <- jmv::descriptives(descData, vars = "x", splitBy = "g")
    table <- r$descriptives

    # THEN each group has its own columns
    #   a: n 5, mean 19.5 / 5 = 3.9; b: n 6 and 1 missing, mean 40.5 / 6 = 6.75
    testthat::expect_equal(cellValue(table, 1, "x[na]"), 5)
    testthat::expect_equal(cellValue(table, 1, "x[meana]"), 3.9)
    testthat::expect_equal(cellValue(table, 1, "x[sda]"), sqrt(4.7 / 4))
    testthat::expect_equal(cellValue(table, 1, "x[nb]"), 6)
    testthat::expect_equal(cellValue(table, 1, "x[missingb]"), 1)
    testthat::expect_equal(cellValue(table, 1, "x[meanb]"), 6.75)
})

testthat::test_that("descriptives: split by two grouping variables", {
    # GIVEN groups a and b, crossed with h
    data <- descData
    data$h <- factor(c("p", "q", "p", "q", "p", "q", "p", "q", "p", "q", "p", "q"))

    # WHEN the descriptives are split by g and h
    r <- jmv::descriptives(data, vars = "x", splitBy = c("g", "h"))
    table <- r$descriptives

    # THEN each combination has its own columns
    #   a p: 2.5, 4 (mean 3.25); b q: 3, 6, 11 (mean 6.666667)
    testthat::expect_equal(cellValue(table, 1, "x[nap]"), 2)
    testthat::expect_equal(cellValue(table, 1, "x[meanap]"), 3.25)
    testthat::expect_equal(cellValue(table, 1, "x[meanbq]"), 20 / 3)
})

# Output shape

testthat::test_that("descriptives: the transposed table has a row per variable and group", {
    # GIVEN groups a and b
    # WHEN the descriptives are split by g and shown as rows
    r <- jmv::descriptives(descData, vars = "x", splitBy = "g", desc = "rows")
    table <- r$descriptivesT

    # THEN there is a row for each group
    testthat::expect_equal(table$asDF$g, c("a", "b"))
    testthat::expect_equal(cellValue(table, 1, "mean"), 3.9)
    testthat::expect_equal(cellValue(table, 2, "n"), 6)
    testthat::expect_equal(cellValue(table, 2, "missing"), 1)
})

testthat::test_that("descriptives: the transposed table split by two grouping variables", {
    # GIVEN groups a and b, crossed with h
    data <- descData
    data$h <- factor(c("p", "q", "p", "q", "p", "q", "p", "q", "p", "q", "p", "q"))

    # WHEN the descriptives are split by g and h and shown as rows
    r <- jmv::descriptives(data, vars = "x", splitBy = c("g", "h"), desc = "rows")

    # THEN there is a row for each combination, a p first
    testthat::expect_equal(r$descriptivesT$asDF$n, c(2, 3, 3, 3))
    testthat::expect_equal(cellValue(r$descriptivesT, 1, "mean"), 3.25)
})

# Frequencies

testthat::test_that("descriptives: frequency table", {
    # GIVEN a factor with 2 a, 1 b and 3 c
    data <- data.frame(f = factor(c("a", "c", "a", "b", "c", "c")))

    # WHEN its frequencies are requested
    r <- jmv::descriptives(data, vars = "f", freq = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN each level has its count, % and cumulative %
    testthat::expect_equal(freq$f, c("a", "b", "c"))
    testthat::expect_equal(freq$counts, c(2, 1, 3))
    testthat::expect_equal(freq$pc, c(2, 1, 3) / 6)
    testthat::expect_equal(freq$cumpc, c(2, 3, 6) / 6)
})

testthat::test_that("descriptives: frequency table split by a grouping variable", {
    # GIVEN a factor f split by g
    data <- data.frame(
        f = factor(c("a", "c", "a", "b", "c", "c", "b")),
        g = factor(c("x", "x", "y", "y", "y", "x", "x"))
    )

    # WHEN its frequencies are requested
    r <- jmv::descriptives(data, vars = "f", splitBy = "g", freq = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN there is a row per level and group, with % of all 7 cases
    testthat::expect_equal(freq$f, rep(c("a", "b", "c"), each = 2))
    testthat::expect_equal(freq$g, rep(c("x", "y"), times = 3))
    testthat::expect_equal(freq$counts, c(1, 1, 1, 1, 2, 1))
    testthat::expect_equal(freq$pc, c(1, 1, 1, 1, 2, 1) / 7)
    testthat::expect_equal(freq$cumpc, c(1, 2, 3, 4, 6, 7) / 7)
})

testthat::test_that("descriptives: frequency table total row", {
    # GIVEN a factor with 2 a, 1 b and 3 c
    data <- data.frame(f = factor(c("a", "a", "b", "c", "c", "c")))

    # WHEN its frequencies are requested with a total
    r <- jmv::descriptives(data, vars = "f", freq = TRUE, freqTotal = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN the last row is the total, without a cumulative %
    testthat::expect_equal(freq$f, c("a", "b", "c", "Total"))
    testthat::expect_equal(freq$counts, c(2, 1, 3, 6))
    testthat::expect_equal(freq$pc, c(2, 1, 3, 6) / 6)
    testthat::expect_equal(freq$cumpc, c(2, 3, 6, NA) / 6)
})

testthat::test_that("descriptives: frequency table group totals", {
    # GIVEN a factor split by two grouping variables
    data <- data.frame(
        f = factor(c("a", "a", "b", "b", "b", "a")),
        g1 = factor(c("x", "y", "x", "y", "x", "x")),
        g2 = factor(c("p", "p", "q", "q", "p", "q"))
    )

    # WHEN its frequencies are requested with totals and group totals
    r <- jmv::descriptives(
        data, vars = "f", splitBy = c("g1", "g2"), freq = TRUE,
        freqTotal = TRUE, freqGroupTotals = TRUE
    )
    freq <- r$frequencies[[1]]$asDF

    # THEN each level has a total over the groups, and the last rows total
    # the groups over the levels
    testthat::expect_equal(freq$f, rep(c("a", "b", "Total"), each = 5))
    testthat::expect_equal(freq$g1, rep(c("x", "x", "y", "y", "Total"), times = 3))
    testthat::expect_equal(freq$g2, rep(c("p", "q", "p", "q", "Total"), times = 3))
    testthat::expect_equal(freq$counts, c(1, 1, 1, 0, 3, 1, 1, 0, 1, 3, 2, 2, 1, 1, 6))
    testthat::expect_equal(freq$pc, c(1, 1, 1, 0, 3, 1, 1, 0, 1, 3, 2, 2, 1, 1, 6) / 6)
    testthat::expect_equal(freq$cumpc, c(1, 2, 3, 3, NA, 4, 5, 5, 6, NA, NA, NA, NA, NA, NA) / 6)
})

testthat::test_that("descriptives: frequency table group totals need a split", {
    # GIVEN a factor with 1 a and 2 b and no grouping variable
    data <- data.frame(f = factor(c("a", "b", "b")))

    # WHEN group totals are requested
    r <- jmv::descriptives(data, vars = "f", freq = TRUE, freqGroupTotals = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN the table has the levels only
    testthat::expect_equal(freq$f, c("a", "b"))
    testthat::expect_equal(freq$counts, c(1, 2))
})

testthat::test_that("descriptives: frequency table percentage columns can be hidden", {
    # GIVEN a factor
    data <- data.frame(f = factor(c("a", "b", "b")))

    # WHEN the cumulative %, or the %, is turned off
    noCum <- jmv::descriptives(data, vars = "f", freq = TRUE, freqCumPc = FALSE)
    noPc <- jmv::descriptives(data, vars = "f", freq = TRUE, freqPc = FALSE)

    # THEN that column is left out
    testthat::expect_equal(names(noCum$frequencies[[1]]$asDF), c("f", "counts", "pc"))
    testthat::expect_equal(names(noPc$frequencies[[1]]$asDF), c("f", "counts", "cumpc"))
})

testthat::test_that("descriptives: frequency table of an empty data set", {
    # GIVEN a factor and a grouping variable with levels but no cases
    data <- data.frame(
        f = factor(levels = letters[1:3]),
        g = factor(levels = LETTERS[1:3])
    )

    # WHEN the frequencies are requested
    r <- jmv::descriptives(data, vars = "f", splitBy = "g", freq = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN every level and group has a row with zeros
    testthat::expect_equal(freq[[1]], rep(letters[1:3], each = 3))
    testthat::expect_equal(freq[[2]], rep(LETTERS[1:3], times = 3))
    testthat::expect_equal(freq$counts, rep(0, 9))
    testthat::expect_equal(freq$pc, rep(0, 9))
    testthat::expect_equal(freq$cumpc, rep(0, 9))
})

testthat::test_that("descriptives: frequency table totals of an empty data set", {
    # GIVEN a factor and a grouping variable with levels but no cases
    data <- data.frame(
        f = factor(levels = letters[1:2]),
        g = factor(levels = LETTERS[1:2])
    )

    # WHEN totals and group totals are requested
    r <- jmv::descriptives(data, vars = "f", splitBy = "g", freq = TRUE, freqTotal = TRUE, freqGroupTotals = TRUE)
    freq <- r$frequencies[[1]]$asDF

    # THEN they are zero too
    testthat::expect_equal(freq$counts, rep(0, 9))
    testthat::expect_equal(freq$pc, rep(0, 9))
})

testthat::test_that("descriptives: frequency counts with weights", {
    params <- list(
        list(weights = NULL, counts = c(1, 1, 1, 1, 1), type = "integer", info = "No weights"),
        list(weights = c(1, 2, 3, 4, 5), counts = c(1, 2, 3, 4, 5), type = "integer", info = "Integer weights"),
        list(weights = c(0.5, 1, 1.5, 2, 2.5), counts = c(0.5, 1, 1.5, 2, 2.5), type = "number", info = "Non-integer weights")
    )
    for (param in params) {
        # GIVEN a factor with one case per level, weighted
        data <- data.frame(f = factor(LETTERS[1:5]))
        attr(data, "jmv-weights") <- param$weights

        # WHEN its frequencies are requested
        r <- jmv::descriptives(data, vars = "f", freq = TRUE)

        # THEN each count is its case's weight
        testthat::expect_equal(r$frequencies[[1]]$asDF$counts, param$counts, info = param$info)

        # AND counts show decimals only for non-integer weights
        testthat::expect_equal(r$frequencies[[1]]$getColumn("counts")$type, param$type, info = param$info)
    }
})

# Extreme values

testthat::test_that("descriptives: extreme values", {
    # GIVEN 11 values and a missing one
    # WHEN the 3 highest and lowest values are requested
    r <- jmv::descriptives(descData, vars = "x", extreme = TRUE, extremeN = 3)
    table <- r$extremeValues[[1]]$asDF

    # THEN the highest come first (rows 10, 7, 5), then the lowest (rows 1, 6, 12)
    testthat::expect_equal(table$row, c("10", "7", "5", "1", "6", "12"))
    testthat::expect_equal(table$value, c(11, 9.5, 7, 2.5, 3, 3.5))
})

testthat::test_that("descriptives: extreme values of a nominal variable are empty", {
    # GIVEN a nominal factor
    data <- data.frame(f = factor(c("a", "c", "b", "a")))

    # WHEN its extreme values are requested
    r <- jmv::descriptives(data, vars = "f", extreme = TRUE, extremeN = 2)

    # THEN the table is empty
    testthat::expect_true(all(is.na(r$extremeValues[[1]]$asDF)))
})

testthat::test_that("descriptives: note when there are fewer cases than extreme values requested", {
    # GIVEN 3 values
    data <- data.frame(x = c(1.1, 2.3, 3.1))

    # WHEN 5 extreme values are requested
    r <- jmv::descriptives(data, vars = "x", extreme = TRUE, extremeN = 5)
    e <- r$extremeValues[[1]]

    # THEN a note says so
    testthat::expect_match(
        e$notes$insufficientData$note,
        "Number of requested extreme values is higher than the number of rows in the data."
    )

    # AND the rows beyond the data are empty
    testthat::expect_equal(e$asDF$row, c("3", "2", "1", NA, NA, "1", "2", "3", NA, NA))
    testthat::expect_equal(e$asDF$value, c(3.1, 2.3, 1.1, NA, NA, 1.1, 2.3, 3.1, NA, NA))
})

# Weights

testthat::test_that("descriptives: weights act as frequency weights", {
    params <- list(
        list(
            weights = NULL,
            expected = list(n = 10, mean = 3, median = 3, sum = 30, sd = 1.491, variance = 2.222, iqr = 2, quants = c(2, 3, 4)),
            info = "No weights"
        ),
        list(
            weights = rep(1:2, 5),
            expected = list(n = 15, mean = 3, median = 3, sum = 45, sd = 1.464, variance = 2.143, iqr = 2, quants = c(2, 3, 4)),
            info = "Integer weights"
        ),
        list(
            weights = c(0.3, 0.5, 0.6, 0.9, 1, 1.2, 1.4, 1.6, 1.8, 2),
            expected = list(n = 11.3, mean = 3.664, median = 4, sum = 41.4, sd = 1.32, variance = 1.74, iqr = 2, quants = c(3, 4, 5)),
            info = "Non-integer weights"
        )
    )
    for (param in params) {
        # GIVEN 1 to 5, each twice, with weights
        data <- data.frame(x = rep(1:5, each = 2))
        attr(data, "jmv-weights") <- param$weights

        # WHEN the descriptives are requested
        r <- jmv::descriptives(
            data, vars = "x", desc = "rows", sum = TRUE, variance = TRUE,
            range = TRUE, iqr = TRUE, pcEqGr = TRUE
        )
        t <- r$descriptivesT$asDF

        # THEN each case counts as many times as its weight
        testthat::expect_equal(t$n, param$expected$n, info = param$info)
        testthat::expect_equal(t$mean, param$expected$mean, tolerance = 1e-3, info = param$info)
        testthat::expect_equal(t$median, param$expected$median, info = param$info)
        testthat::expect_equal(t$sum, param$expected$sum, info = param$info)
        testthat::expect_equal(t$sd, param$expected$sd, tolerance = 1e-3, info = param$info)
        testthat::expect_equal(t$variance, param$expected$variance, tolerance = 1e-3, info = param$info)
        testthat::expect_equal(c(t$min, t$max, t$range), c(1, 5, 4), info = param$info)
        testthat::expect_equal(t$iqr, param$expected$iqr, tolerance = 1e-3, info = param$info)
        testthat::expect_equal(as.numeric(t[grep("quant", names(t))]), param$expected$quants, tolerance = 1e-3, info = param$info)
    }
})

testthat::test_that("descriptives: weights with a grouping variable", {
    # GIVEN 1 to 5 twice, in groups A and B by turns, weighted 1 and 2 by turns,
    # so A holds 1, 3, 5, 2, 4 once and B holds them twice
    data <- data.frame(group = rep(LETTERS[1:2], length.out = 10), x = rep(1:5, 2))
    attr(data, "jmv-weights") <- rep(1:2, 5)

    # WHEN the descriptives are split by group
    r <- jmv::descriptives(
        data, vars = "x", splitBy = "group", desc = "rows", sum = TRUE,
        variance = TRUE, range = TRUE, iqr = TRUE, pcEqGr = TRUE
    )
    t <- r$descriptivesT$asDF

    # THEN each group is weighted separately
    testthat::expect_equal(t$n, c(5, 10))
    testthat::expect_equal(t$mean, c(3, 3))
    testthat::expect_equal(t$sum, c(15, 30))
    testthat::expect_equal(t$variance, c(2.5, 20 / 9))
    testthat::expect_equal(t$iqr, c(2, 2))
})

testthat::test_that("descriptives: weighted median is the median of the data repeated by the weights", {
    # GIVEN the values 1 to 4 with weights 3, 1, 1, 1, i.e. the data 1 1 1 2 3 4
    data <- data.frame(x = 1:4)
    attr(data, "jmv-weights") <- c(3, 1, 1, 1)

    # WHEN the median is calculated
    r <- jmv::descriptives(data, vars = "x", median = TRUE)

    # THEN it is the median of that data: (1 + 2) / 2
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[median]"), 1.5)
})

testthat::test_that("descriptives: weighted quantiles treat the weights as frequencies", {
    # GIVEN the values 1 to 5 with weights 1, 2, 0, 3, 4, i.e. the data
    # 1 2 2 4 4 4 5 5 5 5 (the zero-weighted 3 drops out)
    x <- 1:5
    weights <- c(1, 2, 0, 3, 4)

    # WHEN the weighted quantiles are computed
    q <- jmv:::wtdQuantile(x, weights, probs = c(0, .25, .5, .75, 1))

    # THEN they are the ordinary quantiles of the expanded data
    testthat::expect_equal(q, unname(quantile(c(1, 2, 2, 4, 4, 4, 5, 5, 5, 5), c(0, .25, .5, .75, 1))))
    testthat::expect_equal(q, c(1, 2.5, 4, 5, 5))
})

testthat::test_that("descriptives: note on statistics that don't support weights", {
    # GIVEN data weighted by a variable called w
    data <- descData
    attr(data, "jmv-weights") <- rep(1, 12)
    attr(data, "jmv-weights-name") <- "w"

    # WHEN a statistic that ignores weights is requested
    r <- jmv::descriptives(data, vars = "x", desc = "rows", sw = TRUE)

    # THEN a note says so
    testthat::expect_equal(r$descriptivesT$notes$weighted$note, "Not all statistics support weighted data yet.")
})

# Data handling

testthat::test_that("descriptives: a factor with only missing values", {
    # GIVEN a factor with 10 missing values
    data <- data.frame(x = factor(rep(NA, 10)))

    # WHEN its descriptives and frequencies are requested
    r <- jmv::descriptives(data, "x", freq = TRUE)

    # THEN N is 0 and all 10 are missing
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[n]"), 0)
    testthat::expect_equal(cellValue(r$descriptives, 1, "x[missing]"), 10)
})

testthat::test_that("descriptives: a nominal variable with numeric values gets a histogram", {
    # GIVEN a factor whose levels are the numbers 1 to 4
    data <- data.frame(f = factor(c(1, 3, 2, 4, 2, 3, 3)))
    attr(data$f, "values") <- 1:4

    # WHEN a histogram is requested
    r <- jmv::descriptives(data, "f", hist = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]][["hist"]])
})

testthat::test_that("descriptives: names with spaces, symbols and other scripts", {
    # GIVEN x in groups a and b, with spaces, symbols and non-Latin
    # letters in the variable and level names
    data <- descData
    names(data) <- c("my scöre~ツ", "the gröup: a+b")
    levels(data[[2]]) <- c("a 月", "b, ш")

    # WHEN x is split by the group, and the group's frequencies are requested
    r <- jmv::descriptives(data, vars = "my scöre~ツ", splitBy = "the gröup: a+b", desc = "rows")
    freq <- jmv::descriptives(data, vars = "the gröup: a+b", freq = TRUE)

    # THEN each group is named after its level, with its statistics
    testthat::expect_equal(r$descriptivesT$asDF[["the gröup: a+b"]], c("a 月", "b, ш"))
    testthat::expect_equal(r$descriptivesT$asDF$mean, c(3.9, 6.75))

    # AND the frequency table counts the levels
    testthat::expect_equal(freq$frequencies[[1]]$asDF[["the gröup: a+b"]], c("a 月", "b, ш"))
    testthat::expect_equal(freq$frequencies[[1]]$asDF$counts, c(5, 7))
})

# Rejections

testthat::test_that("descriptives: rejects a split by variable without data", {
    # GIVEN a grouping variable with only missing values
    data <- data.frame(x = 1:10, g = factor(rep(NA, 10)))

    # WHEN the descriptives are split by it
    # THEN it is rejected
    testthat::expect_error(
        jmv::descriptives(formula = x ~ g, data = data),
        "The 'split by' variable 'g' contains no data."
    )
})

testthat::test_that("descriptives: rejects negative weights, naming the weights variable", {
    # GIVEN weights from a variable called 'w' with one negative value
    data <- data.frame(x = c(1, 2, 3, 4))
    attr(data, "jmv-weights") <- c(1, 1, -1, 1)
    attr(data, "jmv-weights-name") <- "w"

    # WHEN running descriptives
    # THEN the error names the weights variable once
    testthat::expect_error(
        jmv::descriptives(data, vars = "x"),
        "^'w' contains negative values. Negative weights are not permitted.$"
    )
})

# Plots

testthat::test_that("descriptives: histogram and density", {
    # GIVEN 11 values and a missing one
    # WHEN a histogram with a density is requested
    r <- jmv::descriptives(descData, vars = "x", hist = TRUE, dens = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]][["hist"]])
})

testthat::test_that("descriptives: box, violin and data plot", {
    # GIVEN 11 values and a missing one, in two groups
    # WHEN a box plot with a violin and the data is requested
    r <- jmv::descriptives(descData, vars = "x", splitBy = "g", box = TRUE, violin = TRUE, dot = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]][["box"]])
})

testthat::test_that("descriptives: bar plot", {
    # GIVEN a factor
    data <- data.frame(f = factor(c("a", "c", "a", "b", "c", "c")))

    # WHEN a bar plot is requested
    r <- jmv::descriptives(data, vars = "f", bar = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]][["bar"]])
})

testthat::test_that("descriptives: Q-Q plot", {
    # GIVEN 11 values and a missing one
    # WHEN a Q-Q plot is requested
    r <- jmv::descriptives(descData, vars = "x", qq = TRUE)

    # THEN it renders
    expectRenders(r$plots[[1]][["qq"]])
})
