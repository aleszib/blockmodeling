library(StochBlock)

set.seed(2021)
groups <- rep(1:2, each = 12)
n <- length(groups)
p <- matrix(c(0.85, 0.10, 0.20, 0.85), nrow = 2)
net <- matrix(rbinom(n * n, 1, p[groups, groups]), n)
diag(net) <- 0

fit <- stochBlockORP(net, k = 2, rep = 5)
print(fit$ICL)
print(blockmodeling::clu(fit))
plot(fit)
