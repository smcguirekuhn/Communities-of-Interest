
getContinuousAssortativity <- function(precinctNetwork, precinctValues) {
  precinctValues <- as.numeric(precinctValues)
  n <- length(precinctValues)
  
  # check for incompatible dimensions and correct ----
  if (length(dim(precinctNetwork)) == 3) precinctNetwork <- precinctNetwork[1,,]
  
  # check for asymmetric matrix and correct ----
  precinctNetwork <- as.matrix(precinctNetwork)
  if (ncol(precinctNetwork) == 3 && nrow(precinctNetwork) != n) {
    el <- precinctNetwork[precinctNetwork[, 3] != 0, 1:2, drop = FALSE]
    precinctNetwork <- matrix(0, n, n)
    precinctNetwork[el] <- 1
    precinctNetwork <- pmax(precinctNetwork, t(precinctNetwork))
  }
  stopifnot(nrow(precinctNetwork) == n, ncol(precinctNetwork) == n)
  
  # assign assortativity metrics and calculate ----
  m <- sum(precinctNetwork)
  if (m == 0) return(NA)
  outDegree <- rowSums(precinctNetwork)
  inDegree  <- colSums(precinctNetwork)
  xySum <- sum(precinctValues*(precinctNetwork %*% precinctValues))
  xSum  <- sum(outDegree*precinctValues)
  ySum  <- sum(inDegree*precinctValues)
  x2Sum <- sum(outDegree*precinctValues^2)
  y2Sum <- sum(inDegree*precinctValues^2)
  num <- xySum - xSum*ySum/m
  den <- sqrt((x2Sum - xSum^2/m)*(y2Sum - ySum^2/m))
  if (is.na(den) || den == 0) return(NA)
  
  # return assortativity ----
  return(num/den)
}
