LRtest.Rm <- function(object, splitcr = "median", se = TRUE) {
    label <- paste(deparse(substitute(splitcr)), collapse = " ")
    groups <- split_responses(object, splitcr, label)
    fits <- lapply(groups$data, groups$fit, se = se)
    full <- if (length(groups$exclude) || identical(splitcr, "all.r"))
        groups$fit(do.call(rbind, groups$data), se = FALSE) else object
    ll <- vapply(fits, function(x) x$loglik, numeric(1))
    LR <- 2 * (sum(ll) - full$loglik)
    if (LR < -1e-7) stop("Subgroup likelihood below pooled likelihood. Check convergence.")
    LR <- max(0, LR)
    df <- sum(vapply(fits, function(x) x$npar, numeric(1))) - full$npar
    result <- list(X = object$X, X.list = groups$data, model = object$model,
                   LR = LR, df = df, pvalue = pchisq(LR, df, lower.tail = FALSE),
                   likgroup = unname(ll), betalist = lapply(fits, `[[`, "betapar"),
                   etalist = lapply(fits, `[[`, "etapar"),
                   selist = lapply(fits, `[[`, "se.beta"),
                   spl.gr = groups$labels, call = match.call(), fitobj = fits)
    class(result) <- "LR"
    result
}
