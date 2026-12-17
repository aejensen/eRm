"rstats" <-
function(RSobj,userfunc,...)
{
    obj.name <- deparse(substitute(RSobj))
    if (!("RSmpl" %in% class(RSobj) || "RSmplext" %in% class(RSobj))){
      err.text<-paste(obj.name," is not a sample object - see help(\"rsextrobj\")",sep ="",collapse="")
      stop(err.text)
    }

    n <- RSobj$n
    k <- RSobj$k
    nwords <- (k + 31L) %/% 32L
    size <- n * nwords
    indices <- seq_len(RSobj$n_tot)
    names(indices) <- as.character(indices)

    # Decode one matrix at a time. Only the callback receives ...,
    # so arguments named n, k, x, etc. cannot override the decoder.
    lapply(indices, function(i) {
        words <- RSobj$outvec[(i - 1L) * size + seq_len(size)]
        m <- rsunpack(words, n, k, nwords)
        userfunc(m, ...)
    })
}
