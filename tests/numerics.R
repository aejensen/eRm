library(eRm)

# Compare the native recursion to explicit sums for irregular item scales,
# varying score frequencies and trial log weights far from the optimum.
set.seed(1729)
for (i in seq_len(180)) {
    k <- sample(2:5, 1)
    m <- sample(1:4, k, replace = TRUE)
    x <- as.matrix(expand.grid(lapply(m, function(j) 0:j)))
    d <- do.call(cbind, lapply(seq_len(k), function(j)
        outer(x[, j], seq_len(m[j]), "==") * 1))
    b <- rnorm(sum(m), 0, sample(c(0.5, 8, 90, 600), 1))
    scores <- rowSums(x)
    v <- drop(d %*% b)
    f <- as.double(sample(0:500, sum(m) + 1, replace = TRUE))
    z <- numeric(length(f))
    g <- numeric(sum(m))
    for (r in 0:sum(m)) {
        rows <- scores == r
        a <- max(v[rows])
        w <- exp(v[rows] - a)
        z[1 + r] <- a + log(sum(w))
        g <- g + f[1 + r] * colSums(d[rows, , drop = FALSE] * (w/sum(w)))
    }
    moments <- .Call(eRm:::score_normalizers, m, b, f)
    stopifnot(abs(sum(f*z) - moments[1]) < 1e-7, max(abs(g - moments[-1])) < 1e-7)
}

# Compare the binary identifiability check to transitive closure on
# every loop-free directed graph on four items.
for (mask in 0:4095) {
    adj <- matrix(0, 4, 4)
    adj[row(adj) != col(adj)] <- as.integer(intToBits(mask)[1:12])
    conn <- adj > 0
    diag(conn) <- TRUE
    for (k in 1:4) conn <- conn | outer(conn[, k], conn[k, ], "&")
    group <- eRm:::component.dist(adj)$membership
    stopifnot(all(outer(group, group, "==") == (conn & t(conn))))
}

# Both estimation paths use the same signed objective and gradient.
for (fun in list(RSM, PCM)) {
    fitctrl <- "optim"
    a <- fun(rsmdat)
    fitctrl <- "nlm"
    b <- fun(rsmdat)
    stopifnot(abs(a$loglik - b$loglik) < 1e-8, max(abs(a$betapar - b$betapar)) < 1e-6)
}
