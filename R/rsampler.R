"rsampler" <-
function(inpmat,controls=rsctrl()){

   if (!inherits(controls, "RSctr"))
       stop("controls is not a control object - see help(\"rsctrl\")")
   # Controls may have been modified after creation.
   check_controls(controls)
   if (!is.matrix(inpmat)) stop("inpmat must be a binary matrix")
   n <- nrow(inpmat)
   k <- ncol(inpmat)
   ier <- 0L
   if (n < 1L || n > 4096L) ier <- ier + 1L
   if (k < 1L || k > 128L) ier <- ier + 2L
   if (ier > 0L) rserror(ier)
   # Check the original values before as.integer() can truncate them.
   if (!(is.numeric(inpmat) || is.logical(inpmat)) || anyNA(inpmat) ||
       any(inpmat != 0 & inpmat != 1))
       rserror(32L)

   burn_in <- controls$burn_in
   n_eff   <- controls$n_eff
   step  <- controls$step
   seed    <- controls$seed
   tfixed  <- controls$tfixed

   if (seed == 0) {
      # Keep the generator out of its all-zero state even at midnight.
      clock <- as.double(format(Sys.time(), "%H%M%OS3"))
      seed <- as.integer(clock * 1000 + 2^29 - 1)
   }

   n_tot <- n_eff + 1
   nwords <- (k + 31L) %/% 32L
   RET <- .Fortran(sampler,
               n=as.integer(n),
               k=as.integer(k),
               inpmat=as.integer(inpmat),
               tfixed=as.logical(tfixed),
               burn_in=as.integer(burn_in),
               n_eff=as.integer(n_eff),
               step=as.integer(step),
               seed=as.integer(seed),
               outvec=integer(n_tot * n * nwords),
               ier=0L
   )
   if (RET$ier>0) {
         rserror(RET$ier)
   } else {
         RET<-c(RET[1:8],n_tot=n_tot,RET[9:10])
         class(RET)<-"RSmpl"
         RET
   }
}

