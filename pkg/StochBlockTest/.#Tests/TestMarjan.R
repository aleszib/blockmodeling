# Simulate four directed networks linked unit-by-unit across consecutive sets.
set.seed(2022)
n <- rep(12L, 4L)
k <- rep(3L, length(n))
modes <- rep(seq_along(n), times = n)
units <- split(seq_len(sum(n)), modes)
MlNet <- matrix(0, nrow = sum(n), ncol = sum(n))

for (i in seq_along(units)) {
    group <- rep(seq_len(k[i]), each = n[i] / k[i])
    prob <- ifelse(outer(group, group, "=="), 0.8, 0.1)
    MlNet[units[[i]], units[[i]]] <- matrix(
        rbinom(length(prob), size = 1L, prob = prob), nrow = n[i]
    )
}
diag(MlNet) <- 0
for (i in seq_len(length(units) - 1L)) {
    MlNet[units[[i + 1L]], units[[i]]] <- diag(n[i])
}

blockmodeling::plotMat(MlNet, clu = modes)
resMlKMint <- StochBlockTest::stochBlockKMint(
    M = MlNet, k = k, n = n, nCores = 1, perm = 9
)
plot(resMlKMint)
