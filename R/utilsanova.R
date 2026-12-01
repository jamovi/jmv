#' Set a warning notice for singularity in the design matrix
#'
#' @param self The analysis object
#' @keywords internal
setSingularityWarning = function(self) {
    message <- paste(
        .("Model fit issue detected!"),
        .("It appears that your model has a 'singularity' problem. This usually means that the model is having trouble distinguishing between certain effects because some variables are too closely related or there isn't enough data to estimate all the effects reliably. To resolve this, consider simplifying the model by removing some of the effects or checking if your data might have redundant or highly correlated variables.")
    )

    setAnalysisNotice(
        self, message, name="singularityWarning", type=jmvcore::NoticeType$STRONG_WARNING
    )
}

#' Reject the analysis if factors contain levels without observations
#'
#' @param self        The analysis object (for translation)
#' @param data        The data the analysis is run on
#' @param factorNames The names of the factors to check
#' @keywords internal
rejectEmptyLevels = function(self, data, factorNames) {
    for (factorName in factorNames) {
        counts <- table(data[[factorName]])
        emptyLevels <- names(counts)[counts == 0]

        if (length(emptyLevels) > 0) {
            jmvcore::reject(
                .("Factor '{factorName}' contains levels with no observations: {levels}. This can happen when all observations of a level are excluded by filters or removed due to missing values. To run the analysis, remove these unused levels from the factor."),
                code=exceptions$dataError,
                factorName=factorName,
                levels=paste0("'", emptyLevels, "'", collapse=', ')
            )
        }
    }
}

#' Create contrast labels (for AN(C)OVA and rmANOVA)
#'
#' @param levels character vector with the (names of the) factor levels
#' @param type   the type of contrast
#' @param self   the analysis object (for translation)
#' @keywords internal
contrastLabels = function(levels, type, self) {
    nLevels <- length(levels)
    labels <- list()

    if (length(levels) <= 1) {

        # do nothing

    } else if (type == 'simple') {

        for (i in seq_len(nLevels-1))
            labels[[i]] <- paste(levels[i+1], '-', levels[1])

    } else if (type == 'simple_k') {

        for (i in seq_len(nLevels-1))
            labels[[i]] <- paste(levels[i], '-', levels[nLevels])

    } else if (type == 'deviation') {

        all <- paste(levels, collapse=', ')
        for (i in seq_len(nLevels-1))
            labels[[i]] <- paste(levels[i+1], '-', all)

    } else if (type == 'difference') {

        for (i in seq_len(nLevels-1)) {
            rhs <- paste0(levels[1:i], collapse=', ')
            labels[[i]] <- paste(levels[i + 1], '-', rhs)
        }

    } else if (type == 'helmert') {

        for (i in seq_len(nLevels-1)) {
            rhs <- paste(levels[(i+1):nLevels], collapse=', ')
            labels[[i]] <- paste(levels[i], '-', rhs)
        }

    } else if (type == 'repeated') {

        for (i in seq_len(nLevels-1))
            labels[[i]] <- paste(levels[i], '-', levels[i+1])

    } else if (type == 'polynomial') {

        # adapted / shortened to match poly.emmc
        names <- c(.("linear"), .("quadratic"), .("cubic"), .("quartic"))

        for (i in seq_len(nLevels-1)) {
            if (i <= length(names)) {
                labels[[i]] <- names[i]
            } else {
                labels[[i]] <- jmvcore::format(.("degree {n}"), n=i)
            }
        }
    }

    labels
}
