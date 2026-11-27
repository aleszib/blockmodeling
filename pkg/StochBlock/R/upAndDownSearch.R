#' Perform Up-and-Down Search Optimization
#'
#' The \code{upAndDownSearch} function performs an up-and-down search (increasing and lowering the number of clusters) on a given dataset, starting from an initial partition and fitness value. The function assumes that the higher fitness value is better. Experimental! \code{mergeAndSplit} is an alias for \code{upAndDownSearch}. Iterations without a valid split or merge are skipped. The \code{stochBlockForUDS} is just a wrapper to \code{\link{stochBlock}} function to be used within \code{upAndDownSearch} function.
#'
#' @importFrom stats runif
#' @import blockmodeling
#'
#' @param data A data object (e.g., data frame or matrix) on which the search is performed.
#' @param initPart Initial partition or configuration to start the search from. It can be a vector for simple datasets and a list of vectors for temporal or linked networks
#' @param initFit Initial fitness value associated with the initial partition.
#' @param optimFun A function used for optimization. A function must accept a data and a initial partition and return a list with an element \code{part} holding the final partition and an element \code{fit} fitness value.
#' @param nRep Integer. The number of repetitions for the search algorithm. Defaults to 100.
#' @param minPmove Numeric. The minimum probability of moving to a new partition when the fitness does not improve. Defaults to 0.2.
#' @param pFitSumTreshMoveBest Numeric. The threshold for the sum of 1 - probabilities of moving to a new partition before reverting to the best partition. Defaults to 5.
#' @param ... Additional arguments passed to \code{optimFun}.
#' @param maxTry Integer. The maximum number of attempts to find a valid split. Defaults to 100.
#' @param minCluSize Integer. The minimum size of each of the two clusters created by a split. Defaults to 1. The cluster must be at least twice as large as the minimum cluster size to be considered for splitting.
#'
#' @return A list with the following components:
#' \describe{
#'   \item{data}{The input data.}
#'   \item{bestPart}{The best partition found.}
#'   \item{bestFit}{The fitness of the best partition.}
#'   \item{searchHistroy}{Optimizer results indexed by iteration. Skipped iterations have no results.}
#'   \item{callUsed}{The call used to invoke the function, capturing the parameters passed.}
#'   \item{initial.param}{A list of initial parameters used in the function call excluding the input data.}
#' }
#' @examples
#' # Create a synthetic network matrix
#' set.seed(2022)
#' library(blockmodeling)
#' k<-2 # number of blocks to generate
#' blockSizes<-rep(20,k)
#' IM<-matrix(c(0.8,.4,0.2,0.8), nrow=2)
#' clu<-rep(1:k, times=blockSizes)
#' n<-length(clu)
#' M<-matrix(rbinom(n*n,1,IM[clu,clu]),ncol=n, nrow=n)
#' initClu<-rep(1, times=n)
#' initFit<-ICLStochBlock(M, initClu) # Initial fitness value
#' # Using up-and-down search to optimise the partition
#' res<-upAndDownSearch(data=M,initPart=initClu, initFit=initFit, optimFun=stochBlockForUDS, nRep=10)
#' plotMat(res$data, clu=res$bestPart) # Have a look at the optimised parition
#' print(res$bestFit) # Print the final fitness value
#'
#' # Create a synthetic linked-network matrix
#' set.seed(2022)
#' library(blockmodeling)
#' IM<-matrix(c(0.9,.5,0.1,0.8), nrow=2)
#' clu<-rep(1:2, each=20) # Partition to generate
#' n<-length(clu)
#' nClu<-length(unique(clu)) # Number of clusters to generate
#' M1<-matrix(rbinom(n^2,1,IM[clu,clu]),ncol=n, nrow=n) # First network
#' M2<-matrix(rbinom(n^2,1,IM[clu,clu]),ncol=n, nrow=n) # Second network
#' M12<-diag(n) # Linking network
#' nn<-c(n,n)
#' k<-c(2,2)
#' Ml<-matrix(0, nrow=sum(nn),ncol=sum(nn))
#' Ml[1:n,1:n]<-M1
#' Ml[n+1:n,n+1:n]<-M2
#' Ml[n+1:n, 1:n]<-M12
#' plotMat(Ml) # Linked network
#' clu1<-rep(1, n)
#' clu2<-rep(2, n)
#' initClu<-list(clu1, clu2)
#' initFit<-ICLStochBlock(Ml, initClu) # Initial fitness value
#' # Using up-and-down search to optimise the partition
#' res<-upAndDownSearch(data=Ml,initPart=initClu, initFit=initFit, optimFun=stochBlockForUDS, nRep=10)
#' plotMat(res$data, clu=res$bestPart) # Have a look at the optimised parition
#' print(res$bestFit) # Print the final fitness value
#' @export
upAndDownSearch <- function(data, initPart, initFit, optimFun, nRep=100,
                            minPmove=0.2, pFitSumTreshMoveBest=5, ...,
                            maxTry=100, minCluSize=1) {
  stopifnot(length(maxTry) == 1L, is.numeric(maxTry), is.finite(maxTry),
            maxTry >= 1, maxTry == floor(maxTry),
            length(minCluSize) == 1L, is.numeric(minCluSize), is.finite(minCluSize),
            minCluSize >= 1, minCluSize == floor(minCluSize))

  callUsed <- match.call()
  formalArgs <- setdiff(names(formals()), c("data", "..."))
  initial.param <- c(mget(formalArgs, envir=environment()), list(...))

  searchHistroy <- list()
  linked <- is.list(initPart)
  bestPart <- curPart <- initPart
  bestFit <- curFit <- initFit
  pFitSum <- 0

  for (i in seq_len(nRep)) {
    cat(sprintf("Starting iteration %d/%d\n", i, nRep))
    partitions <- if (linked) curPart else list(curPart)
    sizes <- lengths(partitions)
    if (i %% 2L == 1L) {
      eligible <- which(vapply(partitions, function(partition) {
        length(partition) > 0L && any(tabulate(match(partition, unique(partition))) >= 2 * minCluSize)
      }, logical(1)))
      if (!length(eligible)) next

      split <- FALSE
      for (attempt in seq_len(maxTry)) {
        iSet <- eligible[sample.int(length(eligible), 1L, prob=sizes[eligible])]
        partition <- partitions[[iSet]]
        cluster <- partition[sample.int(length(partition), 1L)]
        units <- which(partition == cluster)
        if (length(units) < 2 * minCluSize) next

        selected <- rbinom(length(units), size=1L, prob=0.5) == 1L
        if (sum(selected) >= minCluSize && sum(!selected) >= minCluSize) {
          partition[units[selected]] <- max(partition) + 1L
          partitions[[iSet]] <- partition
          split <- TRUE
          break
        }
      }
      if (!split) next
    } else {
      clusters <- lapply(partitions, unique)
      eligible <- which(lengths(clusters) >= 2L)
      if (!length(eligible)) next

      iSet <- eligible[sample.int(length(eligible), 1L, prob=sizes[eligible])]
      partition <- partitions[[iSet]]
      toMerge <- sample(clusters[[iSet]], 2L)
      partition[partition == toMerge[2L]] <- toMerge[1L]
      partitions[[iSet]] <- encodeToZeroIndexed(partition)
    }

    newPar <- if (linked) partitions else partitions[[1L]]
    iRes<-optimFun(data, newPar, ...)
    searchHistroy[[i]]<-iRes
    cat("Number of clusters:\n")
    cat(numClust(iRes$part))
    cat(sprintf("\nNew fitness %f\n", iRes$fit))

    if(iRes$fit>curFit){
      curFit<-iRes$fit
      curPart<-iRes$part
      if(curFit>bestFit){
        cat("Fitness improved!\n")
        bestFit<-curFit
        bestPart<-curPart
        pFitSum<-0
      }
    } else{
      pFit<-exp(iRes$fit-curFit)
      p<-max(pFit, minPmove)
      if(runif(1) <= p){
        curFit<-iRes$fit
        curPart<-iRes$part
        cat("Moved to a worse solution.\n")
      }
      cat("pFit:",pFit,"\n")
      pFitSum<-pFitSum + 1 - pFit
      if(pFitSum > pFitSumTreshMoveBest && pFit!=1){
        pFitSum<-0
        curFit<-bestFit
        curPart<-bestPart
        cat("\nFitness did not improve for a while, reverting to best fitness!\n")
        cat("Number of clusters for currently best solution:\n")
        cat(numClust(bestPart))
        cat("\n")
      }

    }
    cat(sprintf("Best fitness %f\n\n", bestFit))
  }

  list(data=data, bestPart=bestPart, bestFit=bestFit, searchHistroy=searchHistroy,
       callUsed=callUsed, initial.param=initial.param)
}

#' @rdname upAndDownSearch
#' @export
mergeAndSplit <- upAndDownSearch


#' @rdname upAndDownSearch
#' @export
stochBlockForUDS<-function(data, initPart, ...){
  res<-stochBlock(M=data, clu=initPart, ...)
  return(list(part=res$clu, fit=res$ICL))
}