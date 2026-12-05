library(lmtest)
d <- data.frame(x=1:8, y=c(1,4,2,6,9,3,10,4), w=c(1,2,3,NA,1,2,3,1))
rownames(d) <- letters[1:8]
d$v <- c(1,3,2,4,3,NA,5,7)
for (v in list(NULL, ~ v)) {
  rows <- complete.cases(d[, c("y", "x", "w", all.vars(v))])
  clean <- d[rows, ]
  reference <- bptest(lm(y ~ x, clean, weights=w), v, data=clean)
  result <- bptest(y ~ x, v, data=d, weights=d$w)
  stopifnot(all.equal(result$statistic, reference$statistic))
}
