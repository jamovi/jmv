testthat::context('corrmatrix')

testthat::test_that('All options in the corrMatrix work (sunny)', {
    df <- data.frame(
        `var 1` = c(8, 51, 2, 74, 1, 91, 5, 25, 1, 59, 5, 32, 7),
        `var 2` = c(2, NA, NaN, 3, -1, -2, 1, 1, -2, 2, -2, -3, 3),
        `var 3` = c(0, 4, 19, 5, 9, 15, 1, 4, 19, 10, 13, 7, 5),
        check.names = FALSE
    )

    r <- jmv::corrMatrix(
        data = df,
        vars = c("var 1", "var 2","var 3"),
        spearman = TRUE,
        kendall = TRUE,
        n = TRUE,
        ci = TRUE
    )

    # Test correlation table
    corTable <- r$matrix

    # Test Pearson's r
    testthat::expect_equal(
        0.0834, as.numeric(corTable$getCell(rowKey="var 2", "var 1[r]")$value), tolerance = 1e-5
    )
    testthat::expect_equal(
        -0.0247, as.numeric(corTable$getCell(rowKey="var 3", "var 1[r]")$value), tolerance = 1e-4
    )
    testthat::expect_equal(
        -0.647, as.numeric(corTable$getCell(rowKey="var 3", "var 2[r]")$value), tolerance = 1e-3
    )

    # Test Pearson's r degrees of freedom
    testthat::expect_equal(9, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rdf]")$value))
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rdf]")$value))
    testthat::expect_equal(9, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rdf]")$value))

    # Test Pearson's r p-value
    testthat::expect_equal(
        0.807, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rp]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.936, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rp]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.0315, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rp]")$value), tolerance = 1e-4
    )

    # Test Pearson's r confidence interval upper limit
    testthat::expect_equal(
        0.651, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rciu]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.534, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rciu]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.0766, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rciu]")$value), tolerance = 1e-4
    )

    # Test Pearson's r confidence interval lower limit
    testthat::expect_equal(
        -0.544, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rcil]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.568, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rcil]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.898, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rcil]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho
    testthat::expect_equal(
        0.193, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rho]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.225, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rho]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.569, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rho]")$value), tolerance = 1e-3
    )

    # Test Spearman's rho degrees of freedom
    testthat::expect_equal(9, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rhodf]")$value))
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rhodf]")$value))
    testthat::expect_equal(9, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rhodf]")$value))

    # Test Spearman's rho p-value
    testthat::expect_equal(
        0.570, as.numeric(corTable$getCell(rowKey="var 2", "var 1[rhop]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.459, as.numeric(corTable$getCell(rowKey="var 3", "var 1[rhop]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.0674, as.numeric(corTable$getCell(rowKey="var 3", "var 2[rhop]")$value), tolerance = 1e-4
    )

    # Test Kendall's tau
    testthat::expect_equal(
        0.177, as.numeric(corTable$getCell(rowKey="var 2", "var 1[tau]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.119, as.numeric(corTable$getCell(rowKey="var 3", "var 1[tau]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        -0.408, as.numeric(corTable$getCell(rowKey="var 3", "var 2[tau]")$value), tolerance = 1e-3
    )

    # Test Kendall's tau p-value
    testthat::expect_equal(
        0.472, as.numeric(corTable$getCell(rowKey="var 2", "var 1[taup]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.579, as.numeric(corTable$getCell(rowKey="var 3", "var 1[taup]")$value), tolerance = 1e-3
    )
    testthat::expect_equal(
        0.0942, as.numeric(corTable$getCell(rowKey="var 3", "var 2[taup]")$value), tolerance = 1e-4
    )

    # Test N
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 2", "var 1[n]")$value))
    testthat::expect_equal(13, as.numeric(corTable$getCell(rowKey="var 3", "var 1[n]")$value))
    testthat::expect_equal(11, as.numeric(corTable$getCell(rowKey="var 3", "var 2[n]")$value))
})

testthat::test_that('corrMatrix does not error on NaN p-values with flagging enabled', {
    # GIVEN a variable paired with a constant column (zero variance), which
    # makes cor.test return an NA p-value
    df <- data.frame(
        `var 1` = c(8, 51, 2, 74, 1, 91, 5, 25, 1, 59, 5, 32, 7),
        `constant` = rep(3, 13),
        check.names = FALSE
    )

    # WHEN we run a correlation with significance flagging enabled
    # THEN the analysis should not error (the flag logic used to do
    # `if (p < .001)` on NA and crash with "missing value where TRUE/FALSE needed")
    testthat::expect_error(
        r <- jmv::corrMatrix(
            data = df,
            vars = c("var 1", "constant"),
            pearson = TRUE,
            spearman = TRUE,
            kendall = TRUE,
            flag = TRUE
        ),
        regexp = NA
    )

    # AND the degenerate correlation should be reported as a missing value
    corTable <- r$matrix
    testthat::expect_true(is.na(as.numeric(corTable$getCell(rowKey="constant", "var 1[rho]")$value)))
})

testthat::test_that("correlation matrix plot shows the scatter plots, names, densities and correlations", {
    # GIVEN three variables
    data <- list(
        a = c(1, 2, 3, 4, 5, 6),
        b = c(2, 1, 4, 3, 6, 5),
        c = c(6, 4, 5, 2, 3, 1)
    )
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot is drawn with densities and correlations
    p <- jmv:::plotCorrMatrix(data, density=TRUE, stats=TRUE, ggtheme=theme$ggtheme[[1]], theme=theme$theme)

    # THEN it builds, with a 3 x 3 grid of panels
    testthat::expect_silent(built <- ggplot2::ggplot_build(p))
    testthat::expect_equal(nrow(built$layout$layout), 9)

    # AND the names are on the diagonal, and the upper panels show the
    # correlations with their stars
    labels <- function(geom) unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText") && ! is.null(l$data$label) && identical(l$aes_params$fontface, geom)) l$data$label)))
    testthat::expect_equal(labels("bold"), c("a", "b", "c"))
    r <- cor(as.data.frame(data))
    testthat::expect_equal(
        sub("[*]+$", "", labels(NULL)),
        sprintf("%.2f", c(r["a", "b"], r["a", "c"], r["b", "c"]))
    )
})

testthat::test_that("correlation matrix plot grows with the number of variables", {
    # GIVEN four variables
    data <- data.frame(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3), c = c(4, 2, 3, 1), d = c(1, 3, 2, 4))

    # WHEN the analysis is set up with the plot
    o <- jmv:::corrMatrixOptions$new(vars=names(data), plots=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    image <- analysis$results$plot$.__enclos_env__$private

    # THEN its 4 x 4 panels take 100 px each, plus a fixed 50 x 30 px for
    # the axis labels
    testthat::expect_equal(
        c(image$.widthM, image$.heightM, image$.widthB, image$.heightB),
        c(400, 400, 50, 30)
    )
})

testthat::test_that("scatter plots draw cases at the same place once, with their count", {
    # GIVEN six cases at four places
    x <- c(1, 1, 2, 3, 3, 3)
    y <- c(2, 2, 3, 3, 5, 5)

    # WHEN the scatter plot is summarised
    s <- jmv:::summariseScatter(x, y)

    # THEN there are four points with counts 2, 1, 1 and 2
    points <- s$points[order(s$points$x, s$points$y), ]
    testthat::expect_equal(points$n, c(2, 1, 1, 2))

    # AND the regression line is fitted to all six cases
    b <- coef(lm(y ~ x))
    testthat::expect_equal(c(s$line$y, s$line$yend), unname(b[1] + b[2] * c(1, 3)))
})

testthat::test_that("scatter plots with many distinct points are binned", {
    # GIVEN 2000 cases at 2000 distinct places
    x <- seq_len(2000)
    y <- rev(seq_len(2000))

    # WHEN the scatter plot is summarised
    s <- jmv:::summariseScatter(x, y, maxPoints=1000, nBins=25)

    # THEN it is binned on the diagonal: 25 bins of 80 cases
    testthat::expect_null(s$points)
    testthat::expect_equal(nrow(s$bins), 25)
    testthat::expect_equal(s$bins$n, rep(80, 25))
})
