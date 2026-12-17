MLoef <- function(robj, splitcr="median", etaStart=NULL)
{
# performs the Martin-Loef LR-test
# robj... object of class RM
# splitcr... splitting criterion for two groups. "median" (default) and "mean"
#            split items in two groups according to the median/mean or item raw
#            scores.
#            a vector of length k (number of items) containing two different
#            elements signifying group membership of items can be supplied.
# etaStart ... list of starting values

  if(any(is.na(robj$X))) stop("Martin-Loef Test with NA currently not available\n")

  if (!robj$model %in% c("RM", "RSM", "PCM"))
    stop("MLoef requires an RM, RSM or PCM")
  if (anyNA(splitcr) || (length(splitcr) == 1L && !splitcr %in% c("mean", "median")))
    stop("Invalid item split")
  wrning <- NULL   # initialize an object for warnings

  if(length(splitcr) == 1){   # generate split-vector if "mean" or "median"
    if(splitcr == "median"){
      raw.scores <- colSums(robj$X,na.rm=T)
      numsplit <- as.numeric(raw.scores > median(raw.scores,na.rm=T))
    }
    if(splitcr=="mean"){
      raw.scores <- colSums(robj$X,na.rm=T)
      numsplit <- as.numeric(raw.scores > mean(raw.scores,na.rm=T))
    }
  } else {   # check if the submitted split-vector is appropriate
    if(length(splitcr) != ncol(robj$X)) stop("Split vector too long/short.")
#    if(length(unique(splitcr)) > 2) stop("Only two groups allowed.")
    if(length(unique(splitcr)) < 2) stop("Split vector must contain at least two groups.")
    numsplit <- splitcr
  }
  sp.groups <- unique(numsplit)
  if (length(sp.groups) < 2L) stop("Split must produce at least two groups")
  i.groups <- sapply(sp.groups, function(g){ which(numsplit == g) }, simplify=F)

  # check if any group countains less than 2 items
  if( any(unlist(lapply(i.groups, length)) < 2) ){
    stop("Each group of items must contain at least 2 items.")
  }

  # check if one group contains subject with <=1 valid responses
  if(any(unlist(lapply(i.groups, function(g){ any(rowSums(!is.na(robj$X[,g])) <= 1) })))) stop("Groups contain subjects with less than two valid responses.")

  # fitting the submodels
  subModels <- list()
  G <- length(i.groups)
  for (g in 1:G) {
    if(is.null(etaStart)) {
      ## eta0 <- rep(0,length(i.groups[[g]])-1)
      eta0 <- NA  
    } else {
      eta0 <- etaStart[[g]]
    }
    if (robj$model == "RSM") {
      subModels[[g]] <- RSM(robj$X[,i.groups[[g]]],etaStart=eta0)
    } else {
      subModels[[g]] <- PCM(robj$X[,i.groups[[g]]],etaStart=eta0)
    }
  }
  
  # The joint score distribution is a nuisance parameter in the split
  # model. Tabulate only observed combinations, including ties.
  score.term <- function(scores) {
    counts <- as.numeric(table(scores))
    sum(counts * log(counts / sum(counts)))
  }
  sub.scores <- lapply(subModels, function(x) rowSums(x$X))
  sub.term <- score.term(do.call(paste, sub.scores))
  full.term <- score.term(rowSums(robj$X))
  sub.max <- vapply(subModels, function(x) sum(apply(x$X, 2L, max)), numeric(1))
  ML.LR <- 2 * (sub.term + sum(vapply(subModels, function(x) x$loglik, numeric(1))) -
                full.term - robj$loglik)
  # Each subscale of an RSM also estimates its own category parameters.
  df <- prod(sub.max + 1) - (sum(sub.max) + 1) +
        sum(vapply(subModels, function(x) x$npar, numeric(1))) - robj$npar
  p.value <- pchisq(ML.LR, df, lower.tail = FALSE)

  result <- list(LR = ML.LR, df = df, p.value = p.value, fullModel = robj, subModels = subModels,
                 Lf = robj$loglik, Ls = lapply(subModels, `[[`, "loglik"), i.groups = i.groups,
                 splitcr = splitcr, split.vector = numsplit, warning = wrning, call = match.call())
  class(result) <- "MLoef"
  return(result)
}
