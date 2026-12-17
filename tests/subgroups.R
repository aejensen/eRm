library(eRm)
x <- as.matrix(expand.grid(rep(list(0:1), 6)))
y <- x
y[, 2] <- NA
z <- rbind(y, x)[as.vector(rbind(1:64, 65:128)), ]
fit <- RM(z)
r <- rowSums(z, na.rm = TRUE)
for (kind in c("mean", "median")) {
    upper <- if (kind == "mean") r >= ifelse(is.na(z[, 2]), 2.5, 3) else r > ifelse(is.na(z[, 2]), 2.5, 3)
    a <- LRtest(fit, kind)
    w <- Waldtest(fit, kind)
    lo <- RM(z[!upper, ])
    hi <- RM(z[upper, ])
    stopifnot(isTRUE(all.equal(a$X.list[[1]], fit$X[!upper, ])),
              abs(a$LR - 2 * (lo$loglik + hi$loglik - fit$loglik)) < 1e-8,
              max(abs(w$betapar2 - hi$betapar)) < 1e-8)
}
all.r <- LRtest(fit, "all.r")
stopifnot(sum(vapply(all.r$X.list, nrow, integer(1))) == sum(r > 0 & r < rowSums(!is.na(z))))

p <- as.matrix(expand.grid(rep(list(0:2), 4)))
split <- c(1, 1, 2, 2)
stopifnot(MLoef(RSM(p), split)$df == 25 - 9 + 2*2 - 4,
          MLoef(PCM(p), split)$df == 25 - 9 - 1)
a <- suppressWarnings(stepwiseIt(RM(raschdat1), alpha = 1, maxstep = 1, verbose = FALSE))
stopifnot(a$nsteps == 1, identical(a$fit$X, a$X))
