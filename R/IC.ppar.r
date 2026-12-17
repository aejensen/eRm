# Joint likelihood of the observed categories, excluding the rows
# without a finite ML ability. Avoid reconstructing p(0) as 1-sum(p).
joint_loglik <- function(object) {
  beta <- item_betas(object)
  theta <- object$theta.table[!object$theta.table$Interpolated, 1L]
  x <- object$X.ex
  sum(vapply(seq_along(beta), function(j) {
    i <- which(!is.na(x[, j]))
    if (!length(i)) return(0)
    logp <- category_logprob(theta[i], beta[[j]])
    sum(logp[cbind(seq_along(i), x[i, j] + 1L)])
  }, numeric(1)))
}

# Score probabilities conditional on which items were administered.
score_distribution <- function(object) {
  X <- object$X
  groups <- split(seq_len(nrow(X)), apply(is.na(X), 1L, paste0, collapse = ""))
  r <- rowSums(X, na.rm = TRUE)
  sizes <- lengths(item_betas(object))
  ll <- k <- 0
  for (i in groups) {
    f <- as.numeric(table(r[i]))
    ll <- ll + sum(f * log(f / length(i)))
    # Scores 0 through the maximum, subject to one sum constraint.
    k <- k + sum(sizes[!is.na(X[i[1L], ])])
  }
  list(loglik = ll, npar = k)
}

IC.ppar <- function(object)
{
  loglik.full <- joint_loglik(object)
  N.ex <- dim(object$X.ex)[1]                                #number of persons (excluded)
  npar.full <- (dim(object$W)[2])+sum(object$npar)           #number of item + person parameters
  AIC.full <- -2*loglik.full + 2*npar.full
  BIC.full <- -2*loglik.full + log(N.ex)*npar.full
  cAIC.full <- -2*loglik.full + log(N.ex)*npar.full + npar.full
  fullvec <- c(loglik.full, npar.full, AIC.full, BIC.full, cAIC.full)

  #------------ MML -----------
  N <- dim(object$X)[1]
  scores <- score_distribution(object)
  npar.mml <- ncol(object$W) + scores$npar
  lmml <- scores$loglik + object$loglik.cml
  AIC.mml <- -2*lmml + 2*npar.mml
  BIC.mml <- -2*lmml + log(N)*npar.mml
  cAIC.mml <- -2*lmml + log(N)*npar.mml + npar.mml
  mmlvec <- c(lmml, npar.mml, AIC.mml, BIC.mml, cAIC.mml)
  
  #------------- CML ---------------
  npar.cml <- dim(object$W)[2]
  lcml <- object$loglik.cml
  AIC.cml <- -2*lcml + 2*npar.cml
  BIC.cml <- -2*lcml + log(N)*npar.cml
  cAIC.cml <- -2*lcml + log(N)*npar.cml + npar.cml
  cmlvec <- c(lcml, npar.cml, AIC.cml, BIC.cml, cAIC.cml)
  
  ICtable <- rbind(fullvec, mmlvec, cmlvec)
  rownames(ICtable) <- c("joint log-lik", "marginal log-lik", "conditional log-lik")
  colnames(ICtable) <- c("value", "npar", "AIC", "BIC", "cAIC")

  result <- list(ICtable = ICtable)
  class(result) <- "ICr"
  result
}
