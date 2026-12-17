library(eRm)

# Each full 32-bit block contains a row with only its top bit set.
# These words have the same representation as NA_integer_ in R.
for (k in c(31L, 32L, 33L, 63L, 64L, 65L, 95L, 96L, 97L, 127L, 128L)) {
    x <- matrix(0L, 5L, k)
    x[cbind(1:5, pmin(c(32L, 64L, 96L, 128L, 1L), k))] <- 1L
    s <- rsampler(x, rsctrl(0, 3, 1, 123))
    stopifnot(identical(rsextrmat(s), x))
    draws <- rstats(s, identity)
    stopifnot(identical(names(draws), as.character(1:4)))
    for (i in seq_along(draws)) {
        m <- draws[[i]]
        stopifnot(identical(m, rsextrmat(s, i)),
                  all(rowSums(m) == rowSums(x)), all(colSums(m) == colSums(x)))
    }
}

# Names used internally must be available to the user's statistic.
values <- rstats(s, function(m, n, k, x) m[n, k] + x, n = 1, k = 32, x = 5)
stopifnot(values[[1]] == 6)

# Only the original matrix counts towards n_tot but not n_eff.
first <- rsextrobj(s, 1, 1)
sub <- rsextrobj(s, 2, 100)
again <- rsextrobj(sub, 1, 2)
stopifnot(first$n_eff == 0, first$n_tot == 1,
          sub$n_eff == 3, sub$n_tot == 3,
          again$n_eff == 2, again$n_tot == 2,
          identical(rsextrmat(again, 1), draws[[2]]),
          identical(rsextrmat(again, 2), draws[[3]]))

for (bad in list(-1, 0, 1.5, 5, NA, Inf, c(1, 2))) {
    stopifnot(inherits(try(rsextrmat(s, bad), silent = TRUE), "try-error"))
}
for (bad in list(0, 1, 2.5, NA, c(2, 3))) {
    stopifnot(inherits(try(rsextrobj(s, 2, bad), silent = TRUE), "try-error"))
}
