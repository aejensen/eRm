`datprep_LRSM` <-
function(X,W,mpoints,Groups,sum0)
{
  #TFrow <- (rowSums(X)==0)                       #el. persons with 0 rawscore
  #X <- X[!TFrow,]

  ngroups <- max(Groups)                          #number of groups
  K <- dim(X)[2]/mpoints                          #number of items
  hmax <- max(X,na.rm=TRUE)                       #highest category
  mt_vek <- rep(hmax,K)                           #number of categories - 1 for each item                  
  X01 <- category_indicators(X, rep(mt_vek, mpoints))

  if (length(W)==1) {                             #generating design matrix
    W <- rating_design(K, hmax, sum0)
    W <- cbind(kronecker(rep(1, mpoints * ngroups), W),
               change_design(mt_vek, mpoints, ngroups))
    colnames(W) <- NULL
    rownames(W) <- NULL
  }
  
  list(X=X,X01=X01,mt_vek=mt_vek,W=W)
}

