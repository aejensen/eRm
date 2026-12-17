library(eRm)

sample_fixed <- function(x, seed, n_eff = 1) {
    ctr <- rsctrl(burn_in = 0, n_eff = n_eff, step = 1, seed = seed, tfixed = TRUE)
    rstats(rsampler(x, ctr), identity)
}

# After reversing the 1 -> 2 -> 3 -> 1 cycle, columns 1 and 2
# no longer form a legal pair. Reusing the old counts changes their sums.
x <- rbind(c(0, 1, 0, 0),
           c(0, 0, 1, 0),
           c(1, 0, 0, 0),
           c(0, 1, 0, 0))
draws <- sample_fixed(x, 5, 2)
stopifnot(all(draws[[2]][1:3, 1:3] == t(x[1:3, 1:3])))
for (m in draws) {
    stopifnot(all(rowSums(m) == rowSums(x)), all(colSums(m) == colSums(x)),
              all(diag(m) == 0))
}

# Both states have two eligible pairs. Reversing (2,3,4) introduces
# (1,3,4) ahead of it. The proposal probabilities are 1/3 and 1/6.
# Accept half the proposals and undo the original triple on rejection.
a <- rbind(c(0, 0, 0, 1),
           c(0, 0, 1, 0),
           c(1, 0, 0, 1),
           c(0, 1, 0, 0))
b <- a
b[2:4, 2:4] <- t(a[2:4, 2:4])
stopifnot(all(sample_fixed(a, 3)[[2]] == a),  # rejection (draw 6 of 6)
          all(sample_fixed(a, 5)[[2]] == b))  # acceptance (draw 1 of 6)

# Only a hexagon can move in a three-vertex cycle.
cycle <- x[1:3, 1:3]
stopifnot(all(sample_fixed(cycle, 1)[[2]] == t(cycle)))
