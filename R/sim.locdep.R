sim.locdep <- function(persons, items, it.cor = 0.25, seed = NULL, cutpoint = "randomized") {
    if (!is.null(seed)) set.seed(seed)
    if (length(items) == 1L) items <- rnorm(items)
    if (length(persons) == 1L) persons <- rnorm(persons)
    k <- length(items)
    if (length(it.cor) != 1L && (!is.matrix(it.cor) || any(dim(it.cor) != k)))
        stop("it.cor must be a scalar or an item-by-item matrix")
    cut <- simulation_cutoffs(length(persons), k, cutpoint)
    x <- matrix(0, length(persons), k)
    for (j in seq_len(k)) {
        logit <- persons - items[j]
        if (j %% 2L == 0L) {
            delta <- if (is.matrix(it.cor)) it.cor[j, j - 1L] else it.cor
            logit <- logit + x[, j - 1L] * delta
        }
        x[, j] <- as.numeric(cut[, j] < plogis(logit))
    }
    x
}
