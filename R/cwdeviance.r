cwdeviance <- function(object, pi.hat)
{
# computes casewise deviance for objects of class ppar

  loglik.full <- joint_loglik(object)
  npar.full <- (dim(object$W)[2])+sum(object$npar)           #number of estimated item + person parameters
  npar.sat <- sum(nrow(pi.hat)*ncol(pi.hat))

  value <- -2*loglik.full
  df <- npar.sat-npar.full
  p.value <- if (df > 0) pchisq(value, df, lower.tail = FALSE) else NA_real_
  
  result <- list(value = value, df = df, p.value = p.value)
  result
}