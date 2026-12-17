# Category layout is shared across repeated observations of the same item.
item_maxima <- function(X, model, mpoints = 1L) {
    maxima <- apply(X, 2L, max, na.rm = TRUE)
    if (model == "LRSM") return(rep(max(maxima), ncol(X)))
    if (model == "LPCM" && mpoints > 1L)
        return(rep(apply(matrix(maxima, ncol = mpoints), 1L, max), mpoints))
    maxima
}

# Treatment coding must not depend on the session's options("contrasts").
rating_design <- function(k, m, sum0) {
    item <- rbind(rep(if (sum0) -1 else 0, k - 1L), diag(k - 1L))
    w <- kronecker(item, seq_len(m))
    if (m > 1L) w <- cbind(w, kronecker(rep(1, k), diag(m)[, -1L, drop = FALSE]))
    w
}

# Time, group, then category. A shift in difficulty contributes h times
# the shift to the log weight of category h, for every contrast.
change_design <- function(sizes, mpoints, ngroups) {
    if (mpoints == 1L) return(NULL)
    time <- rep(seq_len(mpoints), each = ngroups)
    group <- rep(seq_len(ngroups), mpoints)
    changes <- diag(mpoints)[time, -1L, drop = FALSE]
    if (ngroups > 1L)
        changes <- cbind(changes, (time > 1L) * diag(ngroups)[group, -1L, drop = FALSE])
    kronecker(changes, sequence(sizes))
}

category_indicators <- function(X, sizes) {
    do.call(cbind, lapply(seq_len(ncol(X)), function(j)
        outer(X[, j], seq_len(sizes[j]), "==") * 1))
}
