simulation_cutoffs <- function(n, k, cutpoint) {
    if (identical(cutpoint, "randomized"))
        return(matrix(runif(n * k), n, k))
    if (!is.numeric(cutpoint) || length(cutpoint) != 1L ||
        !is.finite(cutpoint) || cutpoint < 0 || cutpoint > 1)
        stop("cutpoint must be a probability or 'randomized'")
    matrix(cutpoint, n, k)
}

# Draw all parameters, then responses, from a single random stream.
sim.rasch <- function(persons, items, seed = NULL, cutpoint = "randomized") {
    if (!is.null(seed)) set.seed(seed)
    if (length(items) == 1L) items <- rnorm(items)
    if (length(persons) == 1L) persons <- rnorm(persons)
    p <- plogis(outer(persons, items, "-"))
    (simulation_cutoffs(nrow(p), ncol(p), cutpoint) < p) * 1
}
