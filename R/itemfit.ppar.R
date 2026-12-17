`itemfit.ppar` <-
function(object)
# computes Chi-square based itemfit statistics
# for object of class "ppar" (from person.parameter)
{
  X <- object$X.ex
  VE <- pifit.internal(object)                  #compute expectation and variance term
  Emat <- VE$Emat
  Vmat <- VE$Vmat
  Cmat <- VE$Cmat

  st.res <- (X-Emat)/sqrt(Vmat)
  sq.res <- st.res^2                            #squared standardized residuals
  ifit <- colSums(sq.res,na.rm=TRUE)

  idf <- apply(X,2,function(x) {length(na.exclude(x))})

  i.outfitMSQ <- ifit/idf

  qsq.outfitMSQ <- (colSums(Cmat/Vmat^2, na.rm=TRUE)/idf^2) - 1/idf

  isumVmat<-colSums(Vmat, na.rm = TRUE)
  i.infitMSQ <- colSums(sq.res*Vmat, na.rm = TRUE)/isumVmat

  qsq.infitMSQ <- colSums(Cmat-Vmat^2, na.rm=TRUE)/isumVmat^2

  i.outfitZ <- fit_z(i.outfitMSQ, qsq.outfitMSQ)
  i.infitZ <- fit_z(i.infitMSQ, qsq.infitMSQ)

  ## estimate part-whole corrected item discriminations according to CTT
  R <- cor(object$X.ex, use = "pairwise.complete.obs")
  if (any(is.na(R))) {
    warning("Corrected item-test correlations cannot be computed due to NA pattern in data.\n")
    item.disc <- rep(NA_real_, ncol(X))
  } else {
    diag(R) <- smc(R)    ## Correct for item overlap by using squared multiple correlation 
    Vtc <- sum(R, na.rm = TRUE)
    item.disc <- if (isTRUE(Vtc > 0)) colSums(R)/sqrt(Vtc) else rep(NA_real_, ncol(X))
  }
  
  
  result <- list(i.fit=ifit,i.df=idf,st.res=st.res,i.outfitMSQ=i.outfitMSQ,i.infitMSQ=i.infitMSQ,
                 i.outfitZ=i.outfitZ,i.infitZ=i.infitZ, i.disc = item.disc)

  class(result) <- "ifit"
  result
}
