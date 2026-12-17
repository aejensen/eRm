`datprep_RSM` <-
function(X,W,sum0)
{
#... X: data matrix with response categories to be converted into 0/1 matrix  
  
  max.it <- apply(X,2,max,na.rm=TRUE)             #RSM check for equal number of categories
  if (length(table(max.it)) > 1) stop("RSM can not be computed since number of categories are not the same for each item!\n")
  
  K <- dim(X)[2]                                  #number of items
  hmax <- max(X,na.rm=TRUE)                       #highest category
  mt_vek <- rep(hmax,K)                           #vector with number of categories - 1 for each item

  X01 <- category_indicators(X, mt_vek)

  if (length(W)==1) {
    W <- rating_design(K, hmax, sum0)
    colnames(W) <- NULL
    rownames(W) <- NULL 
  }
                                                                    
  list(X=X,X01=X01,mt_vek=mt_vek,W=W)
#Output: X01      ... 0/1 response matrix of dimension N*rtot
#        mt_vek   ... vector of length K with number of categories - 1 (for each item)
#        W        ... design matrix of dimension sum(mt_vek)*((K-1)+(hmax-1))
}

