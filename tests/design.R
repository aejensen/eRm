library(eRm)
x <- as.matrix(expand.grid(rep(list(0:2), 4)))
x <- rbind(x, x[x[, 2] == x[, 3], ])
x[2, 1] <- NA
y <- x > 0
for (s in c(TRUE, FALSE)) {
    stopifnot(abs(LLTM(y, sum0 = s)$loglik - RM(y, sum0 = s)$loglik) < 1e-8,
              abs(LPCM(x, sum0 = s)$loglik - PCM(x, sum0 = s)$loglik) < 1e-8,
              abs(LRSM(x, sum0 = s)$loglik - RSM(x, sum0 = s)$loglik) < 1e-8)
}
r <- RSM(x)
old <- options(contrasts = c("contr.sum", "contr.poly"))
stopifnot(identical(r$W, RSM(x)$W))
options(old)

# Each additional treatment contrast has unit weight per score point.
g <- rep(1:3, each = nrow(x))
f <- LRSM(rbind(x, x, x), mpoints = 2, groupvec = g)
h <- rep(1:2, 2)
stopifnot(all(unname(tail(f$W[, ncol(f$W)], 4)) == h),
          all(f$W[1:20, ncol(f$W)] == 0))

# The LLRA design is padded to the largest category count. Verify the
# likelihood with independent fits of a binary and a three-category item.
a <- as.matrix(expand.grid(0:1, 0:1))
a <- a[c(1:4, 2, 2, 4, 4, 4), ]
b <- as.matrix(expand.grid(0:2, 0:2))
z <- cbind(a[, 1], b[, 1], a[, 2], b[, 2])
ll <- suppressWarnings(LLRA(z, mpoints = 2))
separate <- LLRA(a, mpoints = 2)$loglik + suppressWarnings(LLRA(b, mpoints = 2))$loglik
stopifnot(abs(ll$loglik - separate) < 1e-8)

# Public eta estimates should be valid starting values on the same scale.
for (model in c("RM", "RSM", "PCM", "LLTM", "LRSM", "LPCM")) {
    data <- if (model %in% c("RM", "LLTM")) raschdat1[, 1:5] else rsmdat
    first <- do.call(model, list(data))
    second <- do.call(model, list(data, etaStart = first$etapar))
    stopifnot(second$iter <= 1, abs(second$loglik - first$loglik) < 1e-8)
}
