`datprep_PCM` <-
function(X,W,sum0)
{
#... X: data matrix with response categories to be converted into 0/1 matrix

  #TFrow <- (rowSums(X)==0)  #el. persons with 0/K rawscore
  #X <- X[!TFrow,]

  #converting into 0/1 matrix
  mt_vek <- apply(X,2,max,na.rm=TRUE)             #number of categories - 1 for each item
  X01 <- category_indicators(X, mt_vek)

  if (length(W)==1) {
    W1 <- diag(1,(sum(mt_vek)-1))                   #build up design matrix
    if (sum0) {
      w1 <- rep(-1,(sum(mt_vek)-1))                         #sum0 restriction
    } else {
      w1 <- rep(0,(sum(mt_vek)-1))                          #first item parameter set to 0
    }
    W <- rbind(w1,W1)                               #PCM design matrix 
    colnames(W) <- NULL
    rownames(W) <- NULL 
  }

  list(X=X,X01=X01,mt_vek=mt_vek,W=W)
#Output: X01      ... 0/1 response matrix of dimension N*rtot
#        mt_vek   ... vector of length K with number of categories - 1 (for each item)
#        W        ... design matrix of dimension sum(mt_vek)*sum(mt_vek)
}

