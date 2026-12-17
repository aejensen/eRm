library(eRm)
x <- as.matrix(expand.grid(rep(list(0:1), 5)))
x <- rbind(x, x[x[, 1] == 1, ])
a <- RM(x)
p <- person.parameter(a)
g <- gofIRT(p, groups.hl = 20, cutpoint = 1)
y <- as.vector(p$X.ex)
pr <- as.vector(pmat(p))
ll <- sum(dbinom(y, 1, pr, log = TRUE))
ll0 <- sum(dbinom(y, 1, mean(y), log = TRUE))
n <- sum(y)
rank.auc <- (sum(rank(pr)[y == 1]) - n*(n + 1)/2) / (n * sum(y == 0))
stopifnot(abs(g$R2$R2.MF - (1 - ll/ll0)) < 1e-10,
          abs(g$AUC - rank.auc) < 1e-12,
          g$classifier$sensitivity == 0, g$classifier$specificity == 1,
          is.finite(g$opt.cut), g$test.table[1, 2] == 4*5 - 4 - 4,
          g$test.table[3, 2] == 31 - 5 - 4, abs(g$test.table[4, 1] + 2*ll) < 1e-8)
tiny <- suppressMessages(person.parameter(RM(as.matrix(expand.grid(0:1, 0:1)))))
u <- gofIRT(tiny)
stopifnot(is.na(u$test.table[2, 3]), u$AUC == 0.5, is.finite(u$opt.cut))

y <- x
y[, 2] <- NA
b <- RM(rbind(x, y))
q <- suppressMessages(person.parameter(b))
ic <- IC(q)$ICtable
mass <- function(d) {
    f <- table(rowSums(d, na.rm = TRUE))
    sum(f * log(f/nrow(d)))
}
stopifnot(abs(ic[2, 1] - b$loglik - mass(x) - mass(y)) < 1e-9,
          ic[2, 2] == b$npar + 5 + 4)
