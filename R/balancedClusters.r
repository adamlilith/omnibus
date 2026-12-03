#' Create compact clusters of roughly equal size
#'
#' `balancedClusters()` takes as input a set of coordinates (two or more columns) and returns a vector indicating cluster membership such that clusters are as compact as possible while also having nearly the same number of members.
#'
#' `rebalanceClusters()` takes as input a distance matrix representing distances between coordinates and a vector indicating group memberships and re-assigns members to different clusters so they are still as compact as possible while ensure the number of members in each group are as equal as possible.
#'
#' @param x A `data.frame` or `matrix` with at least two columns representing coordinates.
#' @param k Numeric or integer: Number of clusters to create.
#' @param dists A square distance matrix representing distances between coordinates.
#' @param clusters A vector with group memberships, one value per set of coordinates in `x` or row/column in `x`.
#' @param maxIter Numeric or integer: Maximum number of tries for re-balancing.
#' @param ... Arguments to pass to [stats::hclust()].
#'
#' @return Both functions return a vector of cluster assignments, one value per coordinate set.
#' @examples
#'
#' coords <- data.frame(
#'   x = c(rnorm(60), rnorm(140, 5)),
#'   y = c(rnorm(120), rnorm(80, -3))
#' )
#'
#' # balanced clusters
#' groups2 <- balancedClusters(coords, k = 2)
#' groups4 <- balancedClusters(coords, k = 4)
#'
#' oldpar <- par()
#' par(mfrow = c(1, 2))
#'
#' plot(coords, col = groups2, pch = groups2, main = '2 groups')
#' plot(coords, col = groups4, pch = groups4, main = '4 groups')
#'
#' par(oldpar)
#'
#' # rebalance clusters
#' dists <- dist(coords) 
#' clusts <- hclust(dists)
#' prelim_clusts <- cutree(clusts, k = 3)
#' balanced_clusts <- rebalanceClusters(dists, clusters = prelim_clusts)
#' 
#' oldpar <- par()
#' par(mfrow = c(1, 2))
#'
#' plot(coords, col = prelim_clusts, pch = prelim_clusts, main = 'Imbalanced')
#' plot(coords, col = balanced_clusts, pch = balanced_clusts,
#'   main = 'Balanced')
#'
#' par(oldpar)
#'
#' @export
balancedClusters <- function(x, k, maxIter = 100, ...) {

    dists <- stats::dist(x)
    clust <- do.call(stats::hclust, list(d = dists, ...))
    clusters <- stats::cutree(clust, k = k)

    clusters <- rebalanceClusters(dists = dists, clusters = clusters, maxIter = maxIter)
    clusters

}

#' @describeIn balancedClusters Re-assign clusters so they are of equal size
#' @export
rebalanceClusters <- function(dists, clusters, maxIter = 100) {

    dists <- as.matrix(dists)
    nr <- nrow(dists)
    nc <- ncol(dists)

    if (nc != nr) stop('Distance matrix must be square.')
    if (length(clusters) != nr) stop('Distance matrix must have same number of rows/columns as the length of `groups`.')

    diag(dists) <- 0
    if (anyNA(dists)) stop('Distance matrix cannot contain NA values.')

    uniqueClusters <- unique(clusters)
    k <- length(uniqueClusters)
    if (k < 2L || k >= nr) return(clusters)

    # map initial memberships to 1...k
    clust <- match(clusters, uniqueClusters)
    counts <- tabulate(clust, nbins = k)

    # exact target sizes: floor(n / k) or ceiling(n / k)
    baseSize <- nr %/% k
    remainder <- nr %% k
    targetSizes <- rep(baseSize, k)
    if (remainder > 0L) {
        largestIdx <- order(counts, decreasing = TRUE)[seq_len(remainder)]
        targetSizes[largestIdx] <- baseSize + 1L
    }

    # distSums[i, c] = sum of distances from object i to all members of cluster c
    distSums <- matrix(0, nrow = nr, ncol = k)
    for (c in seq_len(k)) {
        members <- which(clust == c)
        if (length(members) > 0L) {
            distSums[, c] <- rowSums(dists[, members, drop = FALSE])
        }
    }

    # stage 1: rebalance cluster sizes greedily using exact objective change
    while (any(counts != targetSizes)) {

        surplusClusts <- which(counts > targetSizes)
        deficitClusts <- which(counts < targetSizes)

        bestGain <- Inf
        bestI <- NA_integer_
        bestTo <- NA_integer_

        for (a in surplusClusts) {

            membersA <- which(clust == a)
            nA <- counts[a]
            sumA <- sum(distSums[membersA, a])
            deltaA <- if (nA > 1L) {
                ((sumA - 2 * distSums[membersA, a]) / (nA - 1L)) - (sumA / nA)
            } else {
                rep(0, length(membersA))
            }

            for (b in deficitClusts) {

                membersB <- which(clust == b)
                nB <- counts[b]
                sumB <- sum(distSums[membersB, b])
                oldTermB <- if (nB > 0L) sumB / nB else 0
                deltaB <- ((sumB + 2 * distSums[membersA, b]) / (nB + 1L)) - oldTermB

                gains <- deltaA + deltaB
                minPos <- which.min(gains)
                if (gains[minPos] < bestGain) {
                    bestGain <- gains[minPos]
                    bestI <- membersA[minPos]
                    bestTo <- b
                }

            }
        }

        fromC <- clust[bestI]
        clust[bestI] <- bestTo
        counts[fromC] <- counts[fromC] - 1L
        counts[bestTo] <- counts[bestTo] + 1L
        distSums[, fromC] <- distSums[, fromC] - dists[, bestI]
        distSums[, bestTo] <- distSums[, bestTo] + dists[, bestI]

    }

    # stage 2: pairwise swap refinement to maximize compactness
    for (iter in seq_len(maxIter)) {

        swapped <- FALSE
        orderI <- sample.int(nr)

        for (i in orderI) {

            a <- clust[i]
            nA <- counts[a]
            candidates <- which(clust != a)
            if (length(candidates) == 0L) next

            bVec <- clust[candidates]
            nBVec <- counts[bVec]
            dIJ <- dists[i, candidates]

            deltaA <- 2 * ((distSums[candidates, a] - dIJ) - distSums[i, a]) / nA
            deltaB <- 2 * ((distSums[i, bVec] - dIJ) - distSums[cbind(candidates, bVec)]) / nBVec
            delta <- deltaA + deltaB

            minIdx <- which.min(delta)
            if (delta[minIdx] < -1e-12) {

                j <- candidates[minIdx]
                b <- clust[j]

                clust[i] <- b
                clust[j] <- a
                diffCol <- dists[, j] - dists[, i]
                distSums[, a] <- distSums[, a] + diffCol
                distSums[, b] <- distSums[, b] - diffCol
                swapped <- TRUE
            }
        }

        if (!swapped) break

    }

    uniqueClusters[clust]
}
