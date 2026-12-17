`coef.ppar` <-
function(object, extrapolated = TRUE, ...) {
   x <- object$theta.table[,1]
   if(!extrapolated) x[object$theta.table$Interpolated] <- NA
   names(x) <- rownames(object$theta.table)
   x
}
