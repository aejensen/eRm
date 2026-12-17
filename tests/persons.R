library(eRm)
tiny <- as.matrix(expand.grid(0:1, 0:1))
two <- RM(tiny)
pp <- suppressMessages(person.parameter(two))
stopifnot(all(dim(pmat(pp)) == c(2, 2)), max(abs(pmat(pp) - 0.5)) < 1e-10,
          abs(pp$loglik - log(0.25)) < 1e-10,
          max(abs(pp$se.theta[[1]] - sqrt(2))) < 1e-9,
          all(is.na(coef(pp, extrapolated = FALSE)) == c(TRUE, FALSE, FALSE, TRUE)))
stopifnot(all(is.finite(test_info(two, c(-1000, 0, 1000)))),
          abs(test_info(two, 0) - 0.5) < 1e-12)

# Distinct scores, nonconsecutive scores, missing responses and a pattern
# consisting only of extreme scores. Verify each estimate and its SE.
x <- as.matrix(expand.grid(0:2, 0:1, 0:3, 0:1))
x <- rbind(x, x[12:22, ], x[1, ], x[20, ])
x[4:11, 2] <- NA
x[nrow(x) - 1, 3] <- NA
x[nrow(x), 1] <- NA
model <- PCM(x)
p <- suppressMessages(person.parameter(model))
theta <- coef(p, extrapolated = FALSE)
stopifnot(identical(unname(which(is.na(theta))), p$pers.ex),
          !is.na(coef(p)[1]), is.na(coef(p)[nrow(x) - 1]))
prob <- pmat(p)
stopifnot(identical(rownames(prob), rownames(p$X.ex)),
          identical(unname(is.na(prob)), unname(is.na(p$X01[!is.na(theta), ]))))
for (i in which(!is.na(theta))) {
    mu <- info <- 0
    offset <- 0
    for (j in seq_len(ncol(x))) {
        m <- max(x[, j], na.rm = TRUE)
        if (!is.na(x[i, j])) {
            w <- exp((0:m) * theta[i] + c(0, model$betapar[offset + seq_len(m)]))
            mean.j <- sum((0:m) * w) / sum(w)
            mu <- mu + mean.j
            info <- info + sum((0:m - mean.j)^2 * w) / sum(w)
        }
        offset <- offset + m
    }
    stopifnot(abs(mu - sum(x[i, ], na.rm = TRUE)) < 1e-9,
              abs(p$theta.table[i, 2] - 1/sqrt(info)) < 1e-9)
}
stopifnot(all(is.finite(personfit(p)$p.infitMSQ)), all(is.finite(itemfit(p)$i.infitMSQ)))
th <- thresholds(model)
V <- model$W %*% solve(model$hessian) %*% t(model$W)
stopifnot(abs(th$threshpar[2] - (model$betapar[1] - model$betapar[2])) < 1e-10,
          abs(th$se.thresh[2]^2 - (V[1, 1] + V[2, 2] - 2*V[1, 2])) < 1e-10)
