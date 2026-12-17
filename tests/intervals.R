library(eRm)
fit <- RM(raschdat1)
lr <- LRtest(fit)
pdf(NULL)
diffs <- plotDIF(lr, gamma = 0.9)$confints[[1]]
for (i in 1:2) {
    expected <- -lr$betalist[[i]] + lr$selist[[i]] %o% qnorm(c(0.05, 0.95))
    stopifnot(max(abs(diffs[[i]] - expected)) < 1e-10)
}
plotGOF(lr, conf = list(gamma = 0.9), ctrline = list(), smooline = list(gamma = 0.8))
plotICC(fit, item.subset = c(1, 3), empICC = list("raw"),
        empCI = list(gamma = 0.9), ask = FALSE)
plotjointICC(fit, item.subset = 1)
plotPWmap(fit, pmap = TRUE, personCI = list(gamma = 0.9))
dev.off()
