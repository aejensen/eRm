library(eRm)

x <- c(0, 0, 1, 1)
stopifnot(isTRUE(all.equal(phi.range(cbind(x, x, 1 - x)), 2)),
          phi.range(cbind(x, 1 - x)) == 0,
          is.na(phi.range(cbind(x))),
          is.na(suppressWarnings(phi.range(cbind(x, 0)))),
          suppressWarnings(phi.range(cbind(x, x, 0))) == 0)
