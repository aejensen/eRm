#anova.llra <- function(object, ...) UseMethod("anova.llra")

anova.llra <- function(object,...)
  {
    objets <- list(object, ...)
    isllra <- unlist(lapply(objets, function(x) "llra" %in% class(x)))

    ## checks
    if (!all(isllra)) {
        objets <- objets[isllra]
        warning("non-LLRA-model(s) removed")
    }
    samedata <- vapply(objets, function(x)
        identical(unname(x$X), unname(objets[[1L]]$X)), logical(1))
    if (!all(samedata))
        stop("models were not all fitted to the same data")

    nmodels <- length(objets)
    logliks <- as.numeric(lapply(objets, function(x) x$loglik))
    npars <- as.numeric(lapply(objets, function(x) x$npar))
    nparsS <- npars[order(npars)]
    logliksS <- logliks[order(npars)]
    lrstat <- c(NA, 2 * diff(logliksS))
    if (any(lrstat[-1L] < -1e-7))
        warning("A restricted model has higher likelihood. Check nesting and convergence.")
    lrstat[which(lrstat < -1e-7)] <- NA_real_
    lrstat <- pmax(lrstat, 0)
    dfs <- c(NA, diff(nparsS))
    ps <- ifelse(dfs > 0, pchisq(lrstat, dfs, lower.tail = FALSE), NA_real_)
    tbl <- data.frame(nparsS, logliksS, dfs, lrstat, ps)
    dimnames(tbl) <- list(1L:nmodels, c("Npar", "logLik", "df", "-2LR","Asymp.p-Value"))
    title <- "Analysis of Deviance Table\n"
    structure(tbl, heading = title, class = c("anova",
        "data.frame"))
}
