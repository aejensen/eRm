library(eRm)
x <- as.matrix(expand.grid(rep(list(0:1), 5)))
seed <- 573L
o <- rsampler(x, rsctrl(0, 15, 5, seed))
draws <- rstats(o, identity)
pb <- vapply(draws, function(m) cor(m[, 2], rowSums(m[, 3:4])), numeric(1))
a <- NPtest(as.data.frame(x), n = 15, method = "Tpbis", idxt = 2, idxs = 3:4,
            burn_in = 0, step = 5, seed = seed)
stopifnot(max(abs(a$Tpbisvec - pb)) < 1e-12, a$prop == mean(pb[-1] <= pb[1]))
s <- rsampler(x, rsctrl(0, 1, 1, seed))
stopifnot(NPtest(s, method = "T11")$prop %in% c(0, 1))
expected <- Reduce("+", draws) / length(draws)
r <- vapply(draws, function(m) {
    C <- cor(m - expected)
    C[lower.tri(C)]
}, numeric(10))
stopifnot(all(NPtest(o, method = "Q3h")$prop == rowMeans(r[, -1] >= r[, 1])),
          all(NPtest(o, method = "Q3l")$prop == rowMeans(r[, -1] <= r[, 1])))
# With one transition there can be unchanged columns. Preserve pair positions.
stopifnot(length(suppressWarnings(NPtest(s, method = "Q3h"))$prop) == 10L)
v <- vapply(draws, function(m) var(rowSums(m[, 1:3])), numeric(1))
stopifnot(NPtest(o, method = "T2", idx = 1:3)$prop == mean(v[-1] >= v[1]),
          NPtest(o, method = "T2m", idx = 1:3)$prop == mean(v[-1] <= v[1]),
          NPtest(o, method = "T10", splitcr = "mean")$hi.n == sum(rowSums(x) >= 2.5))
