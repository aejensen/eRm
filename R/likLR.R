likLR <- function(X, W, mpoints, Groups, model, st.err, sum0, etaStart, group.max = NULL){

  #data preparation, design matrix generation for various models
  if (model=="RM") { Xprep <- datprep_RM(X,W,sum0)
  } else if (model=="LLTM") { Xprep <- datprep_LLTM(X,W,mpoints,Groups,sum0)
  } else if (model=="RSM") { Xprep <- datprep_RSM(X,W,sum0)
  } else if (model=="PCM") { Xprep <- datprep_PCM(X,W,sum0)
  } else if (model=="LRSM") { Xprep <- datprep_LRSM(X,W,mpoints,Groups,sum0)
  } else if (model=="LPCM")  {Xprep <- datprep_LPCM(X,W,mpoints,Groups,sum0)
  }

  if (length(etaStart) == 1L && is.na(etaStart)) etaStart <- rep(0,dim(Xprep$W)[2])       #check starting vector
  if (length(etaStart) != dim(Xprep$W)[2]) stop("Vector with starting values does not match number of parameters!") 
  ng <- max(Groups)
  if ((dim(Xprep$W)[1]) != ((dim(Xprep$X01)[2])*ng)) stop("Mismatch between number of rows (beta's) in W and number of items (categories) in X!")


  if (any(!is.finite(etaStart)) || any(!is.finite(Xprep$W)))
      stop("Starting values and design matrix must be finite")
  # RM, PCM and RSM return eta on the difficulty scale. The internal
  # linear predictor uses easiness, as do the linear extension models.
  if (model %in% c("RM", "PCM", "RSM")) etaStart <- -etaStart
  strata <- cmlprep(Xprep$X01, Xprep$mt_vek, mpoints, Groups, group.max)
  parest <- fitcml(strata, Xprep$W, st.err, etaStart)

  W1 <- Xprep$W
  #rownames(W1) <- NULL
  #colnames(W1) <- paste("eta",1:dim(W1)[2],sep="")
                           
  return(list("W" = W1, "parest" = parest, "X01" = Xprep$X01))                          #returns design matrix and results

}
