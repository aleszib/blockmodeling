library(blockmodeling)

set.seed(17)
groups <- rep(1:2, each = 6)
n <- length(groups)
means <- ifelse(outer(groups, groups, "=="), 4, 0)
net <- matrix(rnorm(n * n, mean = as.vector(means), sd = 0.6), n)
diag(net) <- 0

fit <- optRandomParC(net, k = 2, rep = 8, approaches = "hom",
                     homFun = "ss", blocks = "com")
print(clu(fit))
plot(fit)
