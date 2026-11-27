library(StochBlock)

# In one balanced Bernoulli block every tie contributes log(2) to the loss.
network <- matrix(rep(c(0, 1), 8), nrow = 4)
partition <- rep(1L, nrow(network))
equal_number <- function(actual, expected) {
    isTRUE(all.equal(actual, expected, tolerance = 1e-8))
}

loss <- length(network) * log(2)
stopifnot(
    equal_number(llStochBlock(network, partition, diagonal = "same"), loss),
    equal_number(ICLStochBlock(network, partition, diagonal = "same"),
                 -loss - log(length(network)) / 2)
)

# Each mask removes the same number of zeros and ones in its relation.
relations <- array(c(network, 1 - network), dim = c(4L, 4L, 2L))
weights <- array(1, dim = dim(relations))
weights[1:4] <- 0
weights[17:22] <- 0
observed <- colSums(matrix(weights, ncol = 2))
loss <- sum(observed) * log(2)
stopifnot(
    equal_number(llStochBlock(relations, partition, weights, diagonal = "same"), loss),
    equal_number(ICLStochBlock(relations, partition, weights, diagonal = "same"),
                 -loss - sum(log(observed)) / 2)
)
