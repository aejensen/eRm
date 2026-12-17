# Choose cut points separately for each set of observed items. Keep row
# indices throughout so that group membership stays aligned with X.
split_responses <- function(object, splitcr, label, wald = FALSE) {
    X <- object$X
    if (!object$model %in% c("RM", "PCM", "RSM"))
        stop("Subgroup tests require an RM, PCM or RSM")
    if (anyNA(splitcr)) stop("Split vector should not contain NAs")
    if (length(splitcr) == 1L) {
        r <- rowSums(X, na.rm = TRUE)
        if (identical(splitcr, "all.r") && !wald) {
            limit <- drop((!is.na(X)) %*% apply(X, 2L, max, na.rm = TRUE))
            r[r == 0 | r == limit] <- NA
            index <- split(seq_len(nrow(X)), r, drop = TRUE)
            labels <- paste("Raw Score =", names(index))
        } else {
            pattern <- apply(is.na(X), 1L, paste0, collapse = "")
            if (identical(splitcr, "median")) {
                upper <- r > ave(r, pattern, FUN = median)
                labels <- c("Raw Scores <= Median", "Raw Scores > Median")
            } else if (identical(splitcr, "mean")) {
                upper <- r >= ave(r, pattern, FUN = mean)
                labels <- c("Raw Scores < Mean", "Raw Scores >= Mean")
            } else stop("Invalid split criterion")
            index <- list(low = which(!upper), high = which(upper))
        }
    } else {
        if (length(splitcr) != nrow(X))
            stop("Mismatch between length of split vector and number of persons!")
        index <- split(seq_len(nrow(X)), splitcr, drop = TRUE)
        labels <- paste(label, names(index))
    }
    if (length(index) < 2L || any(lengths(index) == 0L))
        stop("Split must produce at least two nonempty groups")
    if (wald && length(index) != 2L) stop("Dichotomous person split required!")

    # A subgroup must support the same item parameters as the full fit.
    exclude <- which(vapply(seq_len(ncol(X)), function(j) {
        values <- unique(X[!is.na(X[, j]), j])
        if (object$model == "RSM") values <- range(values)
        any(vapply(index, function(i) !all(values %in% X[i, j]), logical(1)))
    }, logical(1)))
    if (length(exclude) >= ncol(X) - 1L)
        stop("Fewer than two items with appropriate subgroup response patterns")
    if (length(exclude)) {
        warning("Excluding items with insufficient response patterns in subgroups: ",
                paste(colnames(X)[exclude], collapse = " "), call. = FALSE)
        X <- X[, -exclude, drop = FALSE]
    }
    fit <- switch(object$model, RM = RM, PCM = PCM, RSM = RSM)
    list(data = lapply(index, function(i) X[i, , drop = FALSE]),
         labels = labels, exclude = exclude, fit = fit)
}
