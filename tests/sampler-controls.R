library(eRm)

expect_error <- function(expr, pattern) {
    err <- tryCatch({force(expr); NULL}, error = identity)
    stopifnot(inherits(err, "error"), grepl(pattern, conditionMessage(err)))
}

for (value in list(0, -1, 8192, 1.5, NA, NULL, Inf, c(1, 2), "3"))
    expect_error(rsctrl(n_eff = value), "n_eff")
for (value in list(-1, 0.5, 2^31, NaN, -Inf, numeric(0))) {
    expect_error(rsctrl(burn_in = value), "burn_in")
    expect_error(rsctrl(step = value), "step")
    expect_error(rsctrl(seed = value), "seed")
}
expect_error(rsctrl(step = 0), "step")
expect_error(rsctrl(seed = 2^31 - 1), "seed")
expect_error(rsctrl(tfixed = NA), "tfixed")
expect_error(rsctrl(tfixed = c(TRUE, FALSE)), "tfixed")

ctr <- rsctrl(0, 3, 1, 1)
expect_error(rsampler(c(1, 0), ctr), "matrix")
expect_error(rsampler(matrix(0, 0, 2), ctr), "4096")
expect_error(rsampler(matrix(0, 4097, 2), ctr), "4096")
expect_error(rsampler(matrix(0, 2, 129), ctr), "128")
expect_error(rsampler(matrix(1, 2, 2), ctr), "Guttman")
for (value in c(-0.2, 0.5, 1.1, 2, NA, Inf))
    expect_error(rsampler(matrix(c(1, 0, value, 1), 2), ctr), "input matrix")
ctr$seed <- 0.5
expect_error(rsampler(diag(2), ctr), "seed")

# Replay a clock-seeded run with the reported positive seed.
x <- diag(3) == 1
auto <- rsampler(x, rsctrl(0, 10, 1, 0))
stopifnot(auto$seed >= 2^29 - 1, auto$seed <= 2^31 - 2,
          identical(auto$outvec, rsampler(x, rsctrl(0, 10, 1, auto$seed))$outvec))

# Burn-in discards whole blocks of 'step' transitions.
x <- rbind(diag(3), c(0, 1, 1))
seed <- 2^31 - 2
full <- rsampler(x, rsctrl(0, 10, 1, seed))
thin <- rsampler(x, rsctrl(2, 3, 2, seed))
stopifnot(identical(thin$outvec, rsampler(x, rsctrl(2, 3, 2, seed, TRUE))$outvec))
for (i in 1:3)
    stopifnot(identical(rsextrmat(thin, i + 1), rsextrmat(full, (i + 2) * 2 + 1)))
