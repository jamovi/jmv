#' @importFrom jmvcore .

exceptions = list(
    "attributeError" = "attributeError",
    "indexError" = "indexError",
    "keyError" = "keyError",
    "modelError" = "modelError",
    "nameError" = "nameError",
    "valueError" = "valueError",
    "dataError" = "dataError"
)

cfaErrors = list(
    list(
        originalMessage = paste0(
            'invalid object for slot "fx.group" in class "Fit": got class "NULL", should be or',
            ' extend class "numeric"'
        ),
        message = "Model did not converge",
        class = exceptions$modelError
    ),
    list(
        originalMessage = 'fit measures not available if model did not converge',
        message = "Model did not converge",
        class = exceptions$modelError
    )
)
