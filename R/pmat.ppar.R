pmat.ppar <- function(object) {
    keep <- !object$theta.table$Interpolated
    p <- plist.internal(object, object$theta.table[keep, 1L])
    ans <- do.call(cbind, lapply(p, function(x) x[, -1L, drop = FALSE]))
    ans[is.na(object$X01[keep, , drop = FALSE])] <- NA_real_
    dimnames(ans) <- list(rownames(object$X.ex), sub("^beta ", "", names(object$betapar)))
    ans
}
