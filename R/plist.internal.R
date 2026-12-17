# beta is the log weight for each nonzero category. Include the reference
# category explicitly, including when a fitted probability rounds to one.
category_logprob <- function(theta, beta, h = 0:length(beta)) {
    z <- sweep(outer(theta, h), 2L, c(0, beta), "+")
    z <- z - apply(z, 1L, max)
    z - log(rowSums(exp(z)))
}

item_betas <- function(object) {
    times <- if (is.null(object$mpoints)) 1L else object$mpoints
    sizes <- item_maxima(object$X, object$model, times)
    if (length(object$betapar) != sum(sizes))
        stop("Separate item parameters are needed for each treatment group")
    unname(split(object$betapar, rep(seq_along(sizes), sizes)))
}

plist.internal <- function(object, theta) {
    lapply(item_betas(object), function(b) exp(category_logprob(theta, b)))
}

category_moments <- function(p, h = 0:(ncol(p) - 1L)) {
    mu <- drop(p %*% h)
    centered <- outer(mu, h, "-")
    list(mean = mu, variance = rowSums(p * centered^2), fourth = rowSums(p * centered^4))
}
