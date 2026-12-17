Waldtest.Rm <- function(object, splitcr = "median") {
    label <- paste(deparse(substitute(splitcr)), collapse = " ")
    groups <- split_responses(object, splitcr, label, wald = TRUE)
    fits <- lapply(groups$data, groups$fit)
    a <- fits[[1L]]
    b <- fits[[2L]]
    z <- (a$betapar - b$betapar) / sqrt(a$se.beta^2 + b$se.beta^2)
    result <- list(coef.table = cbind("z-statistic" = z, "p-value" = 2 * pnorm(-abs(z))),
                   betapar1 = a$betapar, se.beta1 = a$se.beta,
                   betapar2 = b$betapar, se.beta2 = b$se.beta,
                   spl.gr = groups$labels, call = match.call(), it.ex = groups$exclude)
    class(result) <- "wald"
    result
}
