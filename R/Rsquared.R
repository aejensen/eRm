Rsquared <- function(object, pi.hat)
{
# objects of class ppar
# computes Pearson R^2 and SS R^2 for objects of class ppar

  y <- as.vector(object$X.ex)
  pi.hat <- as.vector(pi.hat)

  R.P <- if (sd(pi.hat) > 0) cor(y, pi.hat)^2 else NA_real_                                 #Squared Pearson correlation
  R.SS <- 1-(sum((y - pi.hat)^2)/sum((y - mean(y))^2))    #SS-R^2
  
  loglik.full <- joint_loglik(object)
  loglik.0 <- sum(dbinom(y, 1L, mean(y), log = TRUE))
  R.MF <- 1 - loglik.full / loglik.0

  result <- list(R2.P = R.P, R2.SS = R.SS, R2.MF = R.MF)
  result
}