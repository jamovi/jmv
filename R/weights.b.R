
weightsClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "weightsClass",
    inherit = weightsBase,
    private = list(
        .init = function() {
            if (is.null(self$options$weights)) {
                self$results$text$setContent(.('Data is unweighted'))
            } else {
                self$results$text$setContent(jmvcore::format(
                    .('Data is weighted by the variable {var}'),
                    var=paste0('<em>', self$options$weights, '</em>')
                ))
            }
            self$setStatus('complete')
        })
)
