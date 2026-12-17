LLRA <- function(X, W, mpoints, groups, baseline=NULL, itmgrps=NULL,...)
{
  if(missing(mpoints)) stop("Please specify the number of time points. If there are none, you might want to try PCM() or LPCM().")
  Xprep <- llra.datprep(X,mpoints,groups,baseline)
  itmgrps <- rep(1:Xprep$nitems) 
  groupvec <- Xprep$assign.vec
  pplgrps <- length(Xprep$grp_n)
  if(missing(W)) W <- build_W(Xprep$X,length(unique(itmgrps)),mpoints,Xprep$grp_n,groupvec,itmgrps)
  # The rectangular W has zero padding for items with fewer categories.
  # These are impossible responses, not categories with log weight zero.
  limits <- vapply(get_item_cats(Xprep$X, Xprep$nitems, Xprep$grp_n), max, numeric(1))
  fit <- lpcm_fit(Xprep$X, W, mpoints, groupvec, TRUE, FALSE,
                  call = match.call(), group.max = rep(limits, each = pplgrps))
  refg <- unique(names(which(groupvec==max(groupvec))))
  out <- c(fit,"itms"=Xprep$nitems,"refGroup"=refg)
  out$call <- match.call()
  class(out) <- c("llra","Rm","eRm")
  cat("Reference group: ",refg,"\n\n")
  return(out)
}
