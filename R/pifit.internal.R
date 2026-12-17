pifit.internal <- function(object) {
    theta <- object$theta.table[!object$theta.table$Interpolated, 1L]
    moments <- lapply(plist.internal(object, theta), category_moments)
    extract <- function(name) {
        z <- do.call(cbind, lapply(moments, `[[`, name))
        z[is.na(object$X.ex)] <- NA_real_
        dimnames(z) <- dimnames(object$X.ex)
        z
    }
    list(Emat = extract("mean"), Vmat = extract("variance"), Cmat = extract("fourth"))
}

# A constant squared residual has no standardized fit statistic.
fit_z <- function(msq, qsq) {
    q <- sqrt(pmax(qsq, 0))
    q[q == 0] <- NA_real_
    (msq^(1/3) - 1) * (3/q) + q/3
}
