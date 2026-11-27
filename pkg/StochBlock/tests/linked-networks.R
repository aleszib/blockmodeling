library(StochBlock)

set.seed(2021)
groups <- rep(1:2, each = 6)
n <- length(groups)
prob <- matrix(c(0.8, 0.4, 0.2, 0.8), nrow = 2)
draw_network <- function() {
    matrix(rbinom(n * n, 1, prob[groups, groups]), nrow = n)
}

first <- draw_network()
second <- draw_network()
network <- rbind(
    cbind(first, matrix(0, n, n)),
    cbind(diag(n), second)
)
sizes <- c(n, n)
k <- c(2L, 2L)

fits <- list(
    stochBlock(network, clu = list(groups, groups)),
    stochBlockORP(network, k = k, n = sizes, rep = 3, nCores = 1,
                   printRep = FALSE),
    stochBlockKMint(network, k = k, n = sizes, perm = 0, nCores = 1,
                     printRep = FALSE)
)
for (fit in fits) {
    partition <- blockmodeling::clu(fit)
    stopifnot(
        is.list(partition),
        identical(unname(lengths(partition)), sizes),
        !anyNA(unlist(partition)),
        identical(unname(vapply(partition, function(x) length(unique(x)), integer(1))), k),
        is.finite(fit$ICL),
        isTRUE(all.equal(fit$ICL, ICLStochBlock(network, partition)))
    )
}
