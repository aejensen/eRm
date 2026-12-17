`datprep_LPCM` <-
function(X,W,mpoints,Groups,sum0)
{
  #TFrow <- (rowSums(X)==0)                       #el. persons with 0 rawscore
  #X <- X[!TFrow,]

  ngroups <- max(Groups)
  K <- dim(X)[2]/mpoints                          #number of items
  mt_vek <- item_maxima(X, "LPCM", mpoints)[seq_len(K)]                   #number of categories - 1 for each item
  X01 <- category_indicators(X, rep(mt_vek, mpoints))

  if (length(W)==1) {
    W11diag <- diag(1,(sum(mt_vek)-1))                   #build up design matrix
    
    if (sum0) {
      w110 <- rep(-1,(sum(mt_vek)-1))                 #sum0 restriction
    } else {
      w110 <- rep(0,(sum(mt_vek)-1))                  #first item category parameter set to 0
    }
    
    W11 <- rbind(w110,W11diag)                               #PCM design matrix 
    W <- cbind(kronecker(rep(1, mpoints * ngroups), W11),
               change_design(mt_vek, mpoints, ngroups))
    colnames(W) <- NULL
    rownames(W) <- NULL
  }
  
   
  list(X=X,X01=X01,mt_vek=mt_vek,W=W)
}

