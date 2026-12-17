hoslem <- function(object, groups.hl = 10, pi.hat) {
    if (length(groups.hl) != 1L || !is.finite(groups.hl) ||
        groups.hl < 2L || groups.hl != trunc(groups.hl))
        stop("groups.hl must be an integer of at least two")
    y <- as.vector(object$X.ex)
    p <- as.vector(pi.hat)
    breaks <- unique(quantile(p, probs = seq(0, 1, length.out = groups.hl + 1L)))
    g <- if (length(breaks) > 1L)
        cut(p, breaks, include.lowest = TRUE, labels = FALSE) else rep(1L, length(p))
    counts <- rowsum(cbind(obs = y, exp = p, n = 1), g)
    expected <- counts[, "exp"]
    v <- expected * (1 - expected/counts[, "n"])
    value <- sum((counts[, "obs"] - expected)^2/v)
    df <- nrow(counts) - 2L
    list(value = value, df = if (df > 0L) df else NA_integer_,
         p.value = if (df > 0L) pchisq(value, df, lower.tail = FALSE) else NA_real_)
}
