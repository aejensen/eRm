# W is stacked by time, then treatment group, then item/category.
# Each observed (group, missingness pattern) needs its own score distribution.
cmlprep <- function(X01, mt_vek, mpoints, Groups, group.max = NULL) {
    sizes <- rep(as.integer(mt_vek), mpoints)
    group <- rep_len(Groups, nrow(X01))
    design.group <- rep(rep(seq_len(max(group)), each = sum(mt_vek)), mpoints)
    pattern <- if (anyNA(X01)) {
        apply(is.na(X01), 1L, paste0, collapse = "")
    } else rep.int(1L, nrow(X01))
    rows <- split(seq_len(nrow(X01)), interaction(group, pattern, drop = TRUE))
    item <- rep(seq_along(sizes), sizes)
    scores <- sequence(sizes)
    strata <- lapply(rows, function(i) {
        keep <- !is.na(X01[i[1L], ])
        if (!is.null(group.max))
            keep <- keep & scores <= group.max[group[i[1L]]]
        index <- which(design.group == group[i[1L]])[keep]
        x <- X01[i, keep, drop = FALSE]
        r <- drop(x %*% scores[keep])
        # Scores zero and maximum have just one possible pattern. Remove
        # their numerator and denominator together, before optimization.
        informative <- r > 0 & r < length(index)
        if (!any(informative)) return(NULL)
        x <- x[informative, , drop = FALSE]
        freq <- tabulate(1L + r[informative], nbins = length(index) + 1L)
        list(index = index, sizes = as.integer(table(item[keep])),
             counts = as.double(freq), observed = colSums(x))
    })
    strata <- Filter(Negate(is.null), strata)
    if (!length(strata)) stop("No informative scores for conditional estimation")
    strata
}
