library(eRm)
set.seed(61)
b <- rnorm(4)
a <- rnorm(7)
u <- matrix(runif(28), 7, 4)
p <- plogis(outer(a, b, "-"))
stopifnot(identical(sim.rasch(7, 4, seed = 61), (u < p) * 1),
          identical(sim.locdep(7, 4, 0, seed = 61), sim.rasch(7, 4, seed = 61)),
          identical(sim.2pl(7, 4, rep(1, 4), seed = 61), sim.rasch(7, 4, seed = 61)))
a <- c(-1000, -0.1, 0.1, 1000)
b <- c(0, 0.75)
x <- sim.locdep(a, b, 1, cutpoint = 0.5)
stopifnot(all(x[, 1] == (a > 0)), all(x[, 2] == (a + x[, 1] > 0.75)),
          !anyNA(sim.rasch(a, b)), !anyNA(sim.2pl(a, b)),
          identical(sim.xdim(cbind(a, -a), b, weightmat = diag(2), cutpoint = 0.5),
                    unname(cbind(a > 0, -a > 0.75)) * 1),
          all(dim(sim.xdim(1, 4, diag(2))) == c(1L, 4L)))
