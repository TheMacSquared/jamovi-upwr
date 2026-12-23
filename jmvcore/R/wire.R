
# LOS-stat: tables are written straight in the protobuf wire format. Building
# an RProtoBuf object per cell took most of the time of a table heavy analysis,
# and the results are packed several times for each change of an option.
# Field numbers and types come from ResultsColumn and ResultsCell in
# inst/jamovi.proto. A value outside what is handled here raises an error, and
# the caller falls back to building the objects one by one.

wireVarint <- function(n) {
    if (n >= 0 && n < 128)
        return(as.raw(n))
    if (n < 0) {
        # negative int32s are sign extended to 64 bits
        u <- n + 4294967296
        return(as.raw(c(
            u %% 128 + 128,
            (u %/% 128) %% 128 + 128,
            (u %/% 16384) %% 128 + 128,
            (u %/% 2097152) %% 128 + 128,
            u %/% 268435456 + 240,
            255, 255, 255, 255, 1)))
    }
    bytes <- numeric()
    while (n >= 128) {
        bytes <- c(bytes, n %% 128 + 128)
        n <- n %/% 128
    }
    as.raw(c(bytes, n))
}

wireTag <- function(field, type) as.raw(field * 8 + type)

wireBytes <- function(field, bytes) {
    c(wireTag(field, 2), wireVarint(length(bytes)), bytes)
}

wireInt <- function(field, value) {
    if (length(value) != 1 || ! is.numeric(value) || is.na(value) ||
            abs(value) > 2147483647 || value != trunc(value))
        stop('not an int32')
    if (value == 0)
        return(raw())
    c(wireTag(field, 0), wireVarint(value))
}

wireBool <- function(field, value) {
    if (isTRUE(value))
        c(wireTag(field, 0), as.raw(1))
    else if (isFALSE(value))
        raw()
    else
        stop('not a bool')
}

wireString <- function(field, value) {
    if (length(value) != 1 || ! is.character(value))
        stop('not a string')
    if (identical(value, ''))
        return(raw())
    wireBytes(field, charToRaw(value))
}

wireStrings <- function(field, values) {
    if (length(values) == 0)
        return(raw())
    if ( ! is.character(values))
        stop('not strings')
    unlist(lapply(values, function(value) wireBytes(field, charToRaw(value))))
}

WIRE_DOUBLE <- as.raw(0x11)
WIRE_MISSING <- as.raw(c(0x20, 0))
WIRE_NOT_A_NUMBER <- as.raw(c(0x20, 1))

# the same choices as in Cell$asProtoBuf()
wireCell <- function(cell) {
    v <- cell$value

    if (length(v) != 1)
        bytes <- WIRE_MISSING
    else if (inherits(v, "numeric"))
        bytes <- c(WIRE_DOUBLE, writeBin(as.double(v), raw(), endian='little'))
    else if (is.na(v))
        bytes <- if (is.nan(v)) c(WIRE_DOUBLE, writeBin(NaN, raw(), endian='little')) else WIRE_MISSING
    else if (inherits(v, "integer"))
        bytes <- c(wireTag(1, 0), wireVarint(as.integer(v)))
    else if (inherits(v, "character"))
        bytes <- wireBytes(3, charToRaw(v))
    else
        bytes <- WIRE_NOT_A_NUMBER

    # most cells have none of these
    format <- cell$format
    footnotes <- cell$footnotes
    symbols <- cell$symbols
    sortKey <- cell$sortKey

    if ( ! identical(format, 0))
        bytes <- c(bytes, wireInt(5, format))
    if (length(footnotes) > 0)
        bytes <- c(bytes, wireStrings(6, footnotes))
    if (length(symbols) > 0)
        bytes <- c(bytes, wireStrings(7, symbols))
    if ( ! identical(sortKey, 0))
        bytes <- c(bytes, wireInt(8, sortKey))

    bytes
}
