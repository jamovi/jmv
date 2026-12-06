# Helpers for reading analysis results in tests; they only use the public
# results objects.

# The value of one cell of a results table, without names. `row` is a row
# key (a string) or a row number.
cellValue <- function(table, row, col) {
    cell <- if (is.character(row))
        table$getCell(rowKey = row, col)
    else
        table$getCell(rowNo = row, col)
    unname(cell$value)
}
