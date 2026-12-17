"rsunpack" <-
function(x, n, k, nwords) {
    # A packed word with only bit 31 set has R's NA_integer_ bit
    # pattern. Pass it unchanged so BTEST sees all 32 bits.
    out <- .Fortran(unpack,
                    as.integer(x),
                    as.integer(nwords),
                    mat = integer(n * k),
                    as.integer(n),
                    as.integer(k),
                    NAOK = TRUE)
    matrix(out$mat, nrow = n)
}
