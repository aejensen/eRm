"rserror" <-
function(err)
{
    bin2int<-function(x){
      r<-vector(mode="integer",length=0)
      while(x>1){
        r<-c(x%%2,r)
        x<-floor(x/2)
      }
      r<-c(1,r)
      rev(r)
    }
    errortxt<-c("\tn must be between 1 and 4096\n",
                "\tk must be between 1 and 128\n",
                "\tn_eff must be an integer between 1 and 8191\n",
                "\tburn_in must be an integer between 0 and 2147483647\n",
                "\tstep must be an integer between 1 and 2147483647\n",
                "\tone or more entries in the input matrix are different from 1 or 0\n",
                "\tthe input matrix is of Guttman form; the sample space has only one element\n",
                "\tseed must be an integer between 0 and 2147483646\n"
                )

    if (err == 0) {
      cat("\nno error\n")
    } else {
      x <- bin2int(err)
      errstring <- paste("\n",paste(errortxt[(1:length(x))*x],sep="",collapse=""))
      stop(errstring, call.=FALSE)
    }
    invisible(err)
}

