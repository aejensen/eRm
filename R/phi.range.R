"phi.range" <-
function(mat) {
    cmat <- cor(mat)
    pairs <- cmat[lower.tri(cmat)]
    if (all(is.na(pairs))) return(NA_real_)
    diff(range(pairs, na.rm = TRUE))
}
