sim.2pl <- function(persons, items, discrim = 0.25, seed = NULL, cutpoint = "randomized") {
    if (!is.null(seed)) set.seed(seed)
    if (length(items) == 1L) items <- rnorm(items)
    if (length(persons) == 1L) persons <- rnorm(persons)
    if (length(discrim) == 1L) discrim <- rlnorm(length(items), sdlog = discrim)
    if (length(discrim) != length(items)) stop("Supply one discrimination per item")
    p <- plogis(sweep(outer(persons, items, "-"), 2L, discrim, "*"))
    (simulation_cutoffs(nrow(p), ncol(p), cutpoint) < p) * 1
}
