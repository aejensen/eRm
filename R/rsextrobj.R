"rsextrobj" <-
function(RSobj,start=1,end=8192)
{
    obj.name <- deparse(substitute(RSobj))
    if (!("RSmpl" %in% class(RSobj) || "RSmplext" %in% class(RSobj))){
      err.text<-paste(obj.name," is not a sample object - see help(\"rsextrobj\")",sep ="",collapse="")
      stop(err.text)
    }

    if (!is_whole_number(start) || start < 1 || start > RSobj$n_tot)
        stop("start must be a matrix number between 1 and ", RSobj$n_tot)
    if (!is_whole_number(end) || end < start)
        stop("end must be an integer greater than or equal to start")
    end <- min(end, RSobj$n_tot)

    size <- RSobj$n * ((RSobj$k + 31L) %/% 32L)
    objnew <- RSobj
    objnew$outvec <- RSobj$outvec[((start - 1) * size + 1):(end * size)]
    objnew$n_tot <- end - start + 1
    # A previous extraction may have already dropped the input matrix.
    has_input <- start == 1 && RSobj$n_tot > RSobj$n_eff
    objnew$n_eff <- objnew$n_tot - has_input
    class(objnew) <- "RSmplext"
    objnew
}
