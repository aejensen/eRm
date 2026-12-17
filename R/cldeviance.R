cldeviance <- function(object, groups.gr = "rawscore", pi.hat) {
    y <- object$X.ex
    if (identical(groups.gr, "rawscore")) {
        group <- rowSums(y)
    } else {
        if (!is.numeric(groups.gr) || length(groups.gr) != nrow(object$X))
            stop("Group vector must have one entry per person")
        group <- groups.gr[!object$theta.table$Interpolated]
    }
    observed <- rowsum(y, group)
    expected <- rowsum(pi.hat, group)
    n <- drop(rowsum(rep(1, nrow(y)), group))
    term <- function(x, e) {
        use <- x > 0
        sum(x[use] * log(x[use]/e[use]))
    }
    value <- max(0, 2 * (term(observed, expected) + term(n - observed, n - expected)))
    # Each non-extreme score group has one fitted ability parameter.
    df <- length(observed) - ncol(object$W) - sum(object$npar)
    list(value = value, df = df,
         p.value = if (df > 0L) pchisq(value, df, lower.tail = FALSE) else NA_real_)
}
