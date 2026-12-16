# still written for testthat's 2nd edition
testthat::local_edition(2)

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

testthat::test_that("correlation matrix plot shows the scatter plots, densities and correlations", {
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

    # AND the upper panels show Pearson's r with its stars
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))
    r <- cor(as.data.frame(data))
    testthat::expect_equal(
        sub("[*]+$", "", labels),
        sprintf("r = %.2f", c(r["a", "b"], r["a", "c"], r["b", "c"]))
    )
})

testthat::test_that("correlation matrix plot shows each correlation that is asked for", {
    # GIVEN two variables
    data <- list(a = c(1, 2, 3, 4, 5, 6), b = c(2, 1, 4, 3, 6, 5))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot is drawn with Spearman's and Kendall's correlations
    p <- jmv:::plotCorrMatrix(data, methods=c("spearman", "kendall"), stats=TRUE,
                              ggtheme=theme$ggtheme[[1]], theme=theme$theme)

    # THEN the upper panel shows both, one per line, each named by its symbol
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))
    testthat::expect_equal(
        gsub("[*]+", "", labels),
        sprintf("\u03c1 = %.2f\n\u03c4 = %.2f",
                cor(data$a, data$b, method="spearman"), cor(data$a, data$b, method="kendall"))
    )
})

testthat::test_that("correlation matrix plot shows the correlations it's given", {
    # GIVEN two variables, and correlations already computed for them
    data <- list(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    given <- list(pearson = c(r = .5, p = .004), kendall = c(r = -.25, p = .2))
    correlation <- function(row, col, method) given[[method]]

    # WHEN the plot is drawn with them
    p <- jmv:::plotCorrMatrix(data, methods=c("pearson", "kendall"), stats=TRUE, correlation=correlation,
                              ggtheme=theme$ggtheme[[1]], theme=theme$theme)

    # THEN it shows those, rather than computing its own
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))
    testthat::expect_equal(labels, "r = 0.50**\n\u03c4 = -0.25")
})

testthat::test_that("correlation matrix plot shows the same correlations as the table", {
    # GIVEN three variables
    data <- data.frame(a = 1:10, b = c(2, 1, 4, 3, 7, 2, 5, 9, 3, 6), c = c(5, 3, 8, 1, 9, 2, 10, 4, 7, 6))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the analysis runs with all three correlations, one-tailed
    o <- jmv:::corrMatrixOptions$new(vars=names(data), pearson=TRUE, spearman=TRUE, kendall=TRUE,
                                     hypothesis="pos", plots=TRUE, plotStats=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    analysis$run()
    p <- analysis$.__enclos_env__$private$.plot(analysis$results$plot, theme$ggtheme, theme$theme)
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))

    # THEN each upper panel shows the table's values and stars
    matrix <- analysis$results$matrix
    expected <- function(row, col) {
        line <- function(symbol, key) {
            r <- matrix$getCell(rowKey=row, paste0(col, "[", key, "]"))$value
            p <- matrix$getCell(rowKey=row, paste0(col, "[", key, "p]"))$value
            stars <- if (p < .001) "***" else if (p < .01) "**" else if (p < .05) "*" else ""
            paste0(symbol, " = ", sprintf("%.2f", r), stars)
        }
        paste(line("r", "r"), line("\u03c1", "rho"), line("\u03c4", "tau"), sep="\n")
    }
    testthat::expect_equal(labels, c(expected("b", "a"), expected("c", "a"), expected("c", "b")))
})

testthat::test_that("correlation matrix plot leaves out Pearson's r for a text variable", {
    # GIVEN a number and a text ordinal, which has ranks but no values
    data <- data.frame(
        a = c(1, 3, 2, 5, 4, 6),
        t = factor(c("low", "mid", "low", "high", "mid", "high"), levels=c("low", "mid", "high"), ordered=TRUE)
    )
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot is drawn with Pearson's r and Spearman's rho, and densities
    o <- jmv:::corrMatrixOptions$new(vars=names(data), pearson=TRUE, spearman=TRUE,
                                     plots=TRUE, plotStats=TRUE, plotDens=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    analysis$run()
    p <- analysis$.__enclos_env__$private$.plot(analysis$results$plot, theme$ggtheme, theme$theme)
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))

    # THEN Pearson's r is a dash, as in the table, while rho is the table's
    rho <- analysis$results$matrix$getCell(rowKey="t", "a[rho]")$value
    testthat::expect_equal(gsub("[*]+", "", labels), paste0("r = \u2014\n\u03c1 = ", sprintf("%.2f", rho)))

    # AND the plot draws without errors or warnings
    testthat::expect_silent(ggplot2::ggplot_build(p))
})

testthat::test_that("correlation matrix plot shows Pearson's r when no correlation is ticked", {
    # GIVEN two variables
    data <- data.frame(a = 1:10, b = c(2, 1, 4, 3, 7, 2, 5, 9, 3, 6))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot shows the correlations, with none ticked for the table
    o <- jmv:::corrMatrixOptions$new(vars=names(data), pearson=FALSE, plots=TRUE, plotStats=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    analysis$run()
    p <- analysis$.__enclos_env__$private$.plot(analysis$results$plot, theme$ggtheme, theme$theme)
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))

    # THEN it shows Pearson's r, computed for the plot
    r <- stats::cor(data$a, data$b)
    testthat::expect_equal(sub("[*]+$", "", labels), paste0("r = ", sprintf("%.2f", r)))
})

testthat::test_that("correlation matrix plot writes correlations with the decimal symbol", {
    # GIVEN a decimal comma, as jamovi sets it for some languages
    old <- options(OutDec=",")
    on.exit(options(old))
    data <- data.frame(a = 1:10, b = 1:10)
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    correlation <- function(row, col, method) c(r=-0.5, p=0.2)

    # WHEN the plot is drawn
    p <- jmv:::plotCorrMatrix(data, stats=TRUE, correlation=correlation,
                              ggtheme=theme$ggtheme[[1]], theme=theme$theme)
    labels <- unname(unlist(lapply(p$layers, function(l)
        if (inherits(l$geom, "GeomText")) l$data$label)))

    # THEN the correlation has a comma, as in the table
    testthat::expect_equal(labels, "r = -0,50")
})

testthat::test_that("correlation matrix plot stars follow the hypothesis", {
    # GIVEN r = .55 for 10 cases: p = .099 two-sided, and .049 one-sided
    # for a positive correlation
    data <- list(a = 1:10, b = c(2, 1, 4, 3, 7, 2, 5, 9, 3, 6))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    label <- function(alternative) {
        p <- jmv:::plotCorrMatrix(data, stats=TRUE, alternative=alternative,
                                  ggtheme=theme$ggtheme[[1]], theme=theme$theme)
        unname(unlist(lapply(p$layers, function(l) if (inherits(l$geom, "GeomText")) l$data$label)))
    }

    # WHEN the plot is drawn for each hypothesis
    # THEN only the one-sided test for a positive correlation gets a star
    testthat::expect_equal(label("two.sided"), "r = 0.55")
    testthat::expect_equal(label("greater"), "r = 0.55*")
    testthat::expect_equal(label("less"), "r = 0.55")
})

testthat::test_that("correlation matrix plot explains the stars, and for which hypothesis", {
    # GIVEN four variables, so the caption breaks only between its parts
    data <- data.frame(a = 1:10, b = c(2, 1, 4, 3, 7, 2, 5, 9, 3, 6), c = 10:1, d = c(3, 1, 2, 5, 4, 7, 6, 9, 8, 10))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    caption <- function(...) {
        o <- jmv:::corrMatrixOptions$new(vars=names(data), plots=TRUE, ...)
        analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
        analysis$init()
        analysis$run()
        p <- analysis$.__enclos_env__$private$.plot(analysis$results$plot, theme$ggtheme, theme$theme)
        # (as one line; the line breaks are tested on their own)
        if (is.null(p$labels$caption)) NULL else gsub("\n", "; ", p$labels$caption)
    }

    # WHEN the plot is drawn with and without the correlations
    # THEN a caption gives the p values of the stars, as the table's notes do
    testthat::expect_equal(caption(plotStats=TRUE), "* p < .05, ** p < .01, *** p < .001")
    testthat::expect_equal(
        caption(plotStats=TRUE, hypothesis="pos"),
        "* p < .05, ** p < .01, *** p < .001, one-tailed; H\u2090 is positive correlation"
    )
    testthat::expect_equal(
        caption(plotStats=TRUE, hypothesis="neg"),
        "* p < .05, ** p < .01, *** p < .001, one-tailed; H\u2090 is negative correlation"
    )

    # AND without the correlations there are no stars to explain
    testthat::expect_null(caption(plotStats=FALSE))
})

testthat::test_that("correlation matrix plot wraps the caption to fit a narrow plot", {
    # GIVEN three variables, so a plot about 360 px wide: too narrow for
    # the whole caption on one line
    data <- data.frame(a = 1:10, b = c(2, 1, 4, 3, 7, 2, 5, 9, 3, 6), c = 10:1)
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot is drawn with a one-tailed hypothesis
    o <- jmv:::corrMatrixOptions$new(vars=names(data), plots=TRUE, plotStats=TRUE, hypothesis="pos")
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    analysis$run()
    image <- analysis$results$plot
    p <- analysis$.__enclos_env__$private$.plot(image, theme$ggtheme, theme$theme)

    # THEN the caption is split over two lines: the stars, and the hypothesis
    testthat::expect_equal(
        strsplit(p$labels$caption, "\n")[[1]],
        c("* p < .05, ** p < .01, *** p < .001, one-tailed", "H\u2090 is positive correlation")
    )

    # AND the image has 17 px more below for the second line
    testthat::expect_equal(image$.__enclos_env__$private$.heightB, 102)
})

testthat::test_that("correlation matrix plot sizes its text as the theme does", {
    # GIVEN two variables and the default theme
    data <- list(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    ggtheme <- theme$ggtheme[[1]]

    # WHEN the plot is drawn with the correlations
    p <- jmv:::plotCorrMatrix(data, stats=TRUE, caption="*", ggtheme=ggtheme, theme=theme$theme)
    size <- function(element, theme) ggplot2::calc_element(element, theme)$size

    # THEN the names are the size of axis titles, the correlations of axis
    # text, and the caption of the theme's captions
    built <- ggplot2::ggplot_build(p)$plot$theme
    testthat::expect_equal(size("strip.text.x.bottom", built), size("axis.title.x", ggtheme))
    testthat::expect_equal(size("strip.text.y.left", built), size("axis.title.y", ggtheme))
    text <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)[[1]]
    testthat::expect_equal(text$aes_params$size * ggplot2::.pt, size("axis.text.x", ggtheme))
    testthat::expect_equal(size("plot.caption", built), size("plot.caption", ggtheme))
})

testthat::test_that("correlation matrix plot shortens names that don't fit their panel", {
    # GIVEN a short name, a long one and one of several words
    data <- list(Openness = c(1, 2, 3, 4), Conscientiousness = c(2, 1, 4, 3), `tooth length in mm` = c(4, 2, 3, 1))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")
    labels <- function(size) {
        p <- jmv:::plotCorrMatrix(data, panelWidth=size, panelHeight=size, ggtheme=theme$ggtheme[[1]], theme=theme$theme)
        p$facet$params$labeller(data.frame(col=names(data)))[[1]]
    }

    # WHEN the panels are 100 px wide
    # THEN the short name stays, the long one is cut short with an
    # ellipsis, and the one of several words wraps onto two lines
    shortened <- labels(100)
    testthat::expect_equal(shortened[1], "Openness")
    testthat::expect_match(shortened[2], "^Conscienti.*\u2026$")
    testthat::expect_lt(nchar(shortened[2]), nchar("Conscientiousness"))
    testthat::expect_equal(shortened[3], "tooth length\nin mm")

    # AND with panels twice as wide, every name fits on one line
    testthat::expect_equal(labels(200), names(data))
})

testthat::test_that("correlation matrix plot fits row names to the panels' height", {
    # GIVEN a long name
    data <- list(Openness = c(1, 2, 3, 4), Conscientiousness = c(2, 1, 4, 3))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the panels are wide but low
    p <- jmv:::plotCorrMatrix(data, panelWidth=200, panelHeight=100, ggtheme=theme$ggtheme[[1]], theme=theme$theme)
    labeller <- p$facet$params$labeller

    # THEN along the bottom it fits, but up the side it's cut short
    testthat::expect_equal(labeller(data.frame(col="Conscientiousness"))[[1]], "Conscientiousness")
    testthat::expect_match(labeller(data.frame(row="Conscientiousness"))[[1]], "\u2026$")
})

testthat::test_that("correlation matrix plot names the rows and columns instead of showing axis values", {
    # GIVEN three variables
    data <- list(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3), c = c(4, 2, 3, 1))
    theme <- jmvcore:::getGlobalTheme("default", "jmv")

    # WHEN the plot is drawn
    p <- jmv:::plotCorrMatrix(data, ggtheme=theme$ggtheme[[1]], theme=theme$theme)
    gt <- ggplot2::ggplotGrob(p)

    # THEN the names label the columns at the bottom and the rows on the left
    strips <- gt$layout[grepl("^strip", gt$layout$name), ]
    testthat::expect_true(all(grepl("^strip-(b|l)-", strips$name)))
    testthat::expect_equal(sum(grepl("^strip-b-", strips$name)), 3)
    testthat::expect_equal(sum(grepl("^strip-l-", strips$name)), 3)

    # AND the axes show no values
    testthat::expect_s3_class(ggplot2::calc_element("axis.text.x", p$theme), "element_blank")
    testthat::expect_s3_class(ggplot2::calc_element("axis.text.y", p$theme), "element_blank")
})

testthat::test_that("correlation matrix plot grows with the number of variables", {
    # GIVEN four variables
    data <- data.frame(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3), c = c(4, 2, 3, 1), d = c(1, 3, 2, 4))

    # WHEN the analysis is set up with the plot
    o <- jmv:::corrMatrixOptions$new(vars=names(data), plots=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    image <- analysis$results$plot$.__enclos_env__$private

    # THEN its 4 x 4 panels take 100 px each, plus a fixed 60 px to the
    # left and below for the names
    testthat::expect_equal(
        c(image$.widthM, image$.heightM, image$.widthB, image$.heightB),
        c(400, 400, 60, 60)
    )
})

testthat::test_that("correlation matrix plot leaves room below for the caption", {
    # GIVEN four variables
    data <- data.frame(a = c(1, 2, 3, 4), b = c(2, 1, 4, 3), c = c(4, 2, 3, 1), d = c(1, 3, 2, 4))

    # WHEN the analysis is set up with the plot and its correlations
    o <- jmv:::corrMatrixOptions$new(vars=names(data), plots=TRUE, plotStats=TRUE)
    analysis <- jmv:::corrMatrixClass$new(options=o, data=data)
    analysis$init()
    image <- analysis$results$plot$.__enclos_env__$private

    # THEN there are 25 px more below, for the caption
    testthat::expect_equal(image$.heightB, 85)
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

testthat::test_that("scatter plots of values in a small range are binned as finely", {
    # GIVEN 2000 cases at 2000 distinct places between 0 and 1
    x <- seq_len(2000) / 2000
    y <- rev(x)

    # WHEN the scatter plot is summarised
    s <- jmv:::summariseScatter(x, y, maxPoints=1000, nBins=25)

    # THEN it is binned on the diagonal as for a wide range: 25 bins of 80 cases
    testthat::expect_equal(nrow(s$bins), 25)
    testthat::expect_equal(s$bins$n, rep(80, 25))
})

testthat::test_that("scatter plots of a constant variable get bins one unit wide", {
    # GIVEN 2000 distinct values of x, all with the same y
    x <- seq_len(2000)
    y <- rep(3, 2000)

    # WHEN the scatter plot is summarised
    s <- jmv:::summariseScatter(x, y, maxPoints=1000, nBins=25)

    # THEN the bins span one unit of y, centred on it
    testthat::expect_equal(unique(s$bins$h), 1)
    testthat::expect_equal(unique(s$bins$y), 3)
})
