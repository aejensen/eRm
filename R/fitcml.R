# Negative conditional log likelihood. The derivative in category coordinates
# is the expected count minus the observed count, transformed by W below.
cml_objective <- function(eta, strata, W) {
    beta <- as.vector(W %*% eta)
    value <- 0
    score <- numeric(length(beta))
    for (stratum in strata) {
        i <- stratum$index
        moments <- .Call(score_normalizers, stratum$sizes, beta[i], stratum$counts)
        value <- value + (moments[1L] - sum(stratum$observed * beta[i]))
        score[i] <- score[i] + moments[-1L] - stratum$observed
    }
    if (!is.finite(value)) stop("Non-finite conditional likelihood")
    attr(value, "gradient") <- drop(crossprod(W, score))
    value
}

fitcml <- function(strata, W, st.err, etaStart) {
    cml <- function(eta) cml_objective(eta, strata, W)
    gradient <- function(eta) attr(cml(eta), "gradient")
    fitctrl <- get0("fitctrl", ifnotfound = "nlm")
    if (fitctrl == "nlm") {
        fit <- nlm(cml, etaStart, iterlim = 5000L, gradtol = 1e-7,
                   steptol = 1e-9, check.analyticals = FALSE)
        if (fit$code > 2L) warning("nlm termination code ", fit$code,
                                   ". Check convergence before inference.")
    } else if (fitctrl == "optim") {
        opt <- optim(etaStart, cml, gradient, method = "BFGS",
                     control = list(maxit = 5000L, reltol = 1e-12))
        fit <- list(estimate = opt$par, minimum = opt$value,
                    iterations = unname(opt$counts[1L]), code = opt$convergence)
        if (opt$convergence != 0L) warning("optim termination code ", opt$convergence)
    } else stop("optimizer misspecified in fitctrl")

    # nlm uses relative tolerances. With large samples the likelihood
    # can stop changing before the sufficient statistics agree. Take a
    # final Newton step only if it improves the score without worsening
    # the objective beyond floating-point noise.
    information <- function(eta) {
        optimHess(eta, cml, gradient, control = list(ndeps = rep(1e-5, length(eta))))
    }
    g <- gradient(fit$estimate)
    if (max(abs(g)) > 1e-7) {
        change <- tryCatch(solve(information(fit$estimate), g), error = function(e) NULL)
        if (!is.null(change) && max(abs(change)) < 0.1) {
            candidate <- fit$estimate - change
            val <- cml(candidate)
            if (val <= fit$minimum + 1e-12 * (1 + abs(fit$minimum)) &&
                max(abs(attr(val, "gradient"))) < max(abs(g))) {
                fit$estimate <- candidate
                fit$minimum <- as.numeric(val)
            }
        }
    }
    if (st.err) {
        fit$hessian <- information(fit$estimate)
        tryCatch(chol(fit$hessian), error = function(e)
            stop("Conditional information is not positive definite. ",
                 "Check the design and response patterns before computing standard errors."))
    }
    fit
}
