sim.xdim <- function(persons, items, Sigma, weightmat, seed = NULL, cutpoint = "randomized") {
    if (!is.null(seed)) set.seed(seed)
    if (!is.matrix(persons) && length(persons) == 1L) {
        if (missing(Sigma)) stop("Supply Sigma for simulated abilities")
        ndim <- nrow(Sigma)
        persons <- matrix(mvrnorm(persons, rep(0, ndim), Sigma), ncol = ndim)
    } else {
        persons <- as.matrix(persons)
        ndim <- ncol(persons)
    }
    if (length(items) == 1L) items <- rnorm(items)
    if (missing(weightmat)) {
        weightmat <- matrix(0, length(items), ndim)
        d <- sample.int(ndim, length(items), replace = TRUE)
        weightmat[cbind(seq_along(items), d)] <- 1
    }
    if (!is.matrix(weightmat) || nrow(weightmat) != length(items) || ncol(weightmat) != ndim)
        stop("Supply a weight for each item and dimension")
    p <- plogis(sweep(tcrossprod(persons, weightmat), 2L, items, "-"))
    (simulation_cutoffs(nrow(p), ncol(p), cutpoint) < p) * 1
}
