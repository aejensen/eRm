# Conditional on the item estimates, each non-extreme score has a
# one-dimensional, monotone likelihood equation. Its derivative is the
# sum of the item variances, also the information for the estimate.
fit_person_scores <- function(x, scores, beta) {
    binary <- all(lengths(beta) == 1L)
    if (binary) b <- unlist(beta, use.names = FALSE)
    expected <- function(theta) {
        if (binary) return(sum(plogis(theta + b)))
        sum(vapply(beta, function(b) {
            z <- c(0, theta * seq_along(b) + b)
            w <- exp(z - max(z))
            sum(w * (0:length(b))) / sum(w)
        }, numeric(1)))
    }
    bound <- 2 * max(abs(unlist(beta))) + 40 + log(sum(lengths(beta)))
    roots <- lapply(scores, function(r)
        uniroot(function(t) expected(t) - r, c(-bound, bound), tol = 1e-11))
    theta <- vapply(roots, `[[`, numeric(1), "root")
    iterations <- sum(vapply(roots, `[[`, numeric(1), "iter"))
    loglik <- 0
    info <- numeric(length(scores))
    for (j in seq_along(beta)) {
        logp <- category_logprob(theta, beta[[j]])
        info <- info + category_moments(exp(logp))$variance
        loglik <- loglik + sum(logp[cbind(seq_along(scores), x[, j] + 1L)])
    }
    list(theta = theta, info = info, loglik = loglik, iterations = iterations)
}

person.parameter.eRm <- function(object) {
    if (!is.null(object$ngroups) && object$ngroups > 1L)
        stop("Estimation of person parameters for models with group contrasts not possible!")
    X <- object$X
    beta <- item_betas(object)
    r <- rowSums(X, na.rm = TRUE)
    maximum <- drop((!is.na(X)) %*% lengths(beta))
    extreme <- r == 0 | r == maximum
    pattern <- apply(is.na(X), 1L, paste0, collapse = "")
    groups <- split(seq_len(nrow(X)), pattern)
    groups <- Filter(function(i) any(!extreme[i]), groups)
    if (!length(groups)) stop("No non-extreme scores for person estimation")

    theta.table <- data.frame("Person Parameter" = NA_real_, Std.Error = NA_real_,
                              NAgroup = NA_integer_, Interpolated = unname(extreme),
                              row.names = rownames(X), check.names = FALSE)
    loglik <- niter <- npar <- numeric(length(groups))
    thetapar <- se.theta <- hessian <- pred.list <- vector("list", length(groups))
    for (g in seq_along(groups)) {
        rows <- groups[[g]]
        i <- rows[!extreme[rows]]
        keep <- !is.na(X[i[1L], ])
        scores <- sort(unique(r[i]))
        # Retain one response pattern per score for the collapsed logLik.
        x <- X[i[match(scores, r[i])], keep, drop = FALSE]
        fit <- fit_person_scores(x, scores, beta[keep])
        npar[g] <- length(scores)
        loglik[g] <- fit$loglik
        niter[g] <- fit$iterations
        hessian[[g]] <- diag(fit$info, nrow = length(scores))
        pos <- match(r[i], scores)
        thetapar[[g]] <- setNames(fit$theta[pos], rownames(X)[i])
        se.theta[[g]] <- setNames(1 / sqrt(fit$info[pos]), rownames(X)[i])

        # The spline is used only for the observed extremes. Keep the
        # exact solutions and omit unsupported extrapolations.
        all.scores <- sort(unique(r[rows]))
        predict.extremes <- function(y) {
            values <- y[match(all.scores, scores)]
            missing <- is.na(values)
            if (any(missing) && length(scores) >= 4L)
                values[missing] <- predict(interpSpline(scores, y), all.scores[missing])$y
            unname(values)
        }
        estimates <- predict.extremes(fit$theta)
        errors <- predict.extremes(1 / sqrt(fit$info))
        pred.list[[g]] <- list(x = all.scores, y = estimates)
        pos <- match(r[rows], all.scores)
        theta.table[rows, 1L] <- estimates[pos]
        theta.table[rows, 2L] <- errors[pos]
        theta.table[rows, 3L] <- g
    }
    if (anyNA(theta.table[[1L]]))
        message("Fewer than four distinct estimates in some groups. Extreme scores left missing.")
    names(thetapar) <- names(se.theta) <- paste0("NAgroup", seq_along(groups))
    mpoints <- if (is.null(object$mpoints)) 1L else object$mpoints
    result <- list(X = X, X01 = object$X01, X.ex = X[!extreme, , drop = FALSE],
                   W = object$W, model = object$model, loglik = loglik,
                   loglik.cml = object$loglik, npar = npar, iter = niter,
                   betapar = object$betapar, thetapar = thetapar, se.theta = se.theta,
                   theta.table = theta.table, pred.list = pred.list, hessian = hessian,
                   mpoints = mpoints, pers.ex = unname(which(extreme)),
                   gmemb = theta.table$NAgroup[!extreme])
    class(result) <- "ppar"
    result
}
