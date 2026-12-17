library(eRm)

# Independent check by enumeration. Use the actual observed items in each
# pattern and compare the log likelihood, score and conditional covariance.
enumerate <- function(fit) {
    x <- fit$X
    m <- apply(x, 2, max, na.rm = TRUE)
    group <- if (is.null(fit$groupvec)) 1L else fit$groupvec
    times <- if (is.null(fit$mpoints)) 1L else fit$mpoints
    g <- rep_len(group, nrow(x))
    strata <- split(seq_len(nrow(x)), paste(g, apply(is.na(x), 1, paste, collapse = "")))
    ll <- 0
    score <- numeric(fit$npar)
    info <- matrix(0, fit$npar, fit$npar)
    for (ii in strata) {
        keep <- !is.na(x[ii[1], ])
        ind <- rep(rep(seq_len(max(g)), each = sum(m)/times), times)
        take <- which(ind == g[ii[1]])[rep(keep, m)]
        y <- x[ii, keep, drop = FALSE]
        patterns <- as.matrix(expand.grid(lapply(m[keep], function(j) 0:j)))
        dummy <- function(a) do.call(cbind, lapply(seq_len(ncol(a)), function(j)
            outer(a[, j], seq_len(m[keep][j]), "==") * 1))
        w <- fit$W[take, , drop = FALSE]
        design <- dummy(patterns) %*% w
        logw <- drop(dummy(patterns) %*% fit$betapar[take])
        ll <- ll + sum(dummy(y) %*% fit$betapar[take])
        score <- score + colSums(dummy(y) %*% w)
        for (r in unique(rowSums(y))) {
            n <- sum(rowSums(y) == r)
            ix <- rowSums(patterns) == r
            z <- design[ix, , drop = FALSE]
            v <- logw[ix]
            p <- exp(v - max(v))
            ll <- ll - n * (max(v) + log(sum(p)))
            p <- p/sum(p)
            mu <- colSums(z*p)
            score <- score - n*mu
            info <- info + n*(crossprod(z, z*p) - tcrossprod(mu))
        }
    }
    stopifnot(abs(fit$loglik - ll) < 1e-7, max(abs(score)) < 1e-5,
              max(abs(fit$hessian - info)) < 1e-5)
}

# Synthetic asymmetric category and item counts, including both extremes.
x <- as.matrix(expand.grid(rep(list(0:3), 4)))
x <- x[rep(seq_len(nrow(x)), 1L + (x[, 1] + x[, 2]^2 + x[, 4]) %% 4L), ]
p <- PCM(x)
r <- RSM(x)
enumerate(p)
enumerate(r)
for (s in c(TRUE, FALSE)) {
    alt <- RSM(x[, c(3, 1, 4, 2)], sum0 = s)
    enumerate(alt)
    stopifnot(abs(alt$loglik - r$loglik) < 1e-8)
}
augmented <- rbind(x, matrix(rep(c(0, 3), 100), ncol = 4))
stopifnot(abs(RSM(augmented)$loglik - r$loglik) < 1e-8)
cmp <- anova(r, p)$statistics
lr <- 2*(p$loglik - r$loglik)
stopifnot(abs(cmp$LR[2] - lr) < 1e-9, cmp$df[2] == 6L,
          abs(cmp$p[2] - pchisq(lr, 6, lower.tail = FALSE)) < 1e-12)

# Products of raw category weights overflow or underflow here.
# Independent log-sum-exp on each score stratum remains finite.
b <- c(-900, -1800, 850, 1700)
z <- as.matrix(expand.grid(0:2, 0:2))
v <- 850*z[, 2] - 900*z[, 1]
den <- tapply(v, rowSums(z), function(x) max(x) + log(sum(exp(x - max(x)))))
norms <- .Call(eRm:::score_normalizers, c(2L, 2L), b, rep(1, 5))
stopifnot(isTRUE(all.equal(norms[1], sum(den))), all(is.finite(norms)))

# A missing middle item changes the widths of the category blocks.
mixed <- as.matrix(expand.grid(0:2, 0:1, 0:3, 0:2))
miss <- mixed[mixed[, 3] >= 1, ]
miss[, 2] <- NA
enumerate(PCM(rbind(mixed, miss)))

# Cross treatment groups and missing-item patterns in an unbalanced design.
long <- as.matrix(expand.grid(0:1, 0:2, 0:1, 0:2))
part <- long[long[, 4] > 0, ]
part[, 1] <- NA
y <- rbind(long, part, long)
groups <- rep(1:2, c(nrow(long) + nrow(part), nrow(long)))
enumerate(LPCM(y, mpoints = 2, groupvec = groups))
enumerate(RM(y > 0))
enumerate(LLTM(y > 0, mpoints = 2, groupvec = groups))
rating <- as.matrix(expand.grid(rep(list(0:2), 4)))
rating <- rbind(rating, rating, rating[1:12, ])
rating[163:174, 2] <- NA
enumerate(LRSM(rating, mpoints = 2, groupvec = rep(1:2, length.out = nrow(rating))))

# An unconstrained trial step used to leave the representable range of
# products of category weights for the reference-item parameterization.
set.seed(2)
trial <- matrix(sample(0:3, 36000, replace = TRUE, prob = c(4, 3, 2, 1)), ncol = 6)
reference <- RSM(trial, sum0 = FALSE)
centered <- RSM(trial, sum0 = TRUE)
stopifnot(reference$loglik < 0, abs(reference$loglik - centered$loglik) < 1e-7)
enumerate(reference)

# A restricted fit above the unrestricted optimum must not be made
# plausible by taking the absolute value of the difference.
bad <- r
bad$loglik <- p$loglik + 1
invalid <- suppressWarnings(anova(bad, p)$statistics)
stopifnot(is.na(invalid$LR[2]), is.na(invalid$p[2]))
