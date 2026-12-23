
context('wire')

# the table built without wire.R, cell by cell
packedByObjects <- function(table) {
    pb <- RProtoBuf_new(jamovi.coms.ResultsTable)
    for (column in table$columns)
        pb$add('columns', column$asProtoBuf())
    RProtoBuf::serialize(pb, NULL)
}

packedByWire <- function(table) {
    columns <- lapply(table$columns, function(column) wireBytes(1, column$asWire()))
    raw <- as.raw(unlist(columns))
    RProtoBuf::serialize(RProtoBuf_read(jamovi.coms.ResultsTable, raw), NULL)
}

exampleTable <- function(values) {
    table <- Table$new()
    table$addColumn(name='a', title='Zażółć gęślą jaźń', superTitle='Średnia',
        type='text', format='zto,pvalue', combineBelow=TRUE)
    table$addColumn(name='b', title='', type='number', visible=FALSE)
    for (i in seq_along(values))
        table$addRow(rowKey=i, values=list(a=values[[i]], b=i / 3))
    table
}

test_that('tables written in the wire format equal those built from objects', {
    skip_if_not_installed('RProtoBuf')
    initProtoBuf()

    values <- list(
        0, -0.0, 1.5, -1e300, Inf, -Inf, NaN, NA_real_,
        0L, 1L, 127L, 128L, 300L, 2147483647L, -1L, -128L, -2147483647L, NA_integer_,
        '', 'x', 'łódź 😀', strrep('ą', 100), strrep('x', 20000), NA_character_,
        NA, TRUE)

    table <- exampleTable(values)
    setInCell <- function(row, field, value) {
        cell <- table$getCell(rowNo=row, col='b')
        cell[[field]] <- value
    }
    setInCell(1, 'value', factor('f'))
    setInCell(2, 'value', character())
    setInCell(3, 'value', c(1, 2))
    setInCell(4, 'value', NULL)
    setInCell(5, 'sortKey', 200)
    setInCell(6, 'sortKey', -3)
    table$addFormat(rowNo=1, col=1, Cell.BEGIN_END_GROUP)
    table$addFormat(rowNo=2, col=1, Cell.INDENTED)
    table$addFootnote(rowNo=3, col='a', 'Pierwszy przypis')
    table$addFootnote(rowNo=3, col='a', 'Drugi przypis')
    table$addSymbol(rowNo=4, col='a', '***')

    wire <- packedByWire(table)
    expect_identical(wire, packedByObjects(table))
    expect_gt(length(wire), 20000)
})

test_that('an empty table can be written in the wire format', {
    skip_if_not_installed('RProtoBuf')
    initProtoBuf()
    expect_identical(packedByWire(Table$new()), packedByObjects(Table$new()))
})

test_that('values the wire format does not handle are packed as objects', {
    skip_if_not_installed('RProtoBuf')
    initProtoBuf()

    table <- exampleTable(list('x'))
    cell <- table$getCell(rowNo=1, col='b')
    cell$sortKey <- 1.5
    expect_error(packedByWire(table))
    expect_equal(length(table$asProtoBuf()$table$columns), 2)
})
