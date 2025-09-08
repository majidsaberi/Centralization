# =========================================================
# Network Centralization Measures in R
# =========================================================
#
# Author: Majid Saberi
# Affiliation: University of Michigan
# Contact: majidsa@umich.edu
#
# Date: 2025-09-08
#
# Description:
# This script implements a set of normalized measures of centralization
# based on formal definitions from the network science literature.
# The measures are implemented in R using the 'igraph' package,
# with boundary conditions handled according to the definitions
# in the cited works.
#
# ---------------------------------------------------------
# Included Measures:
# ---------------------------------------------------------
# - ABH: Assortativity-Based Hubness
# - ECD: Eigenvector Centrality Dispersion
# - NBC: Normalized Betweenness Centralization
# - NCC: Normalized Closeness Centralization
# - NDC: Normalized Degree Centralization
# - NDE: Normalized Degree Entropy
# - NDV: Normalized Degree Variance
# - NGC: Normalized Gini Coefficient
# - NHD: Normalized Degree Hubness
# - NHT: Normalized Hub Formation Tendency
# - NNC: Normalized Natural Connectivity
#
# ---------------------------------------------------------
# How to Use:
# ---------------------------------------------------------
# 1. Source this script in your R session or another script:
#    source("Centralization-Measures.R")
#
# 2. Create or load an igraph object:
#    g <- make_star(10)  # Example: star graph
#
# 3. Apply any measure:
#    NHD(g)   # Normalized Degree Hubness
#    NGC(g)   # Normalized Gini Coefficient
#
#
# ---------------------------------------------------------
# Citation:
# ---------------------------------------------------------
# If you use these implementations, please cite:
#
# Saberi M, Samin A. Evaluating global measures of network 
# centralization: axiomatic and numerical assessments. 2025.
#
# =========================================================

# Check and install 'igraph' package if not already installed
if (!requireNamespace("igraph", quietly = TRUE)) {
  install.packages("igraph")
}

# Load igraph package for network analysis
library(igraph)

# Assortativity-Based Hubness (ABH)
ABH <- function(graph) {
  # Number of nodes and edges
  n <- vcount(graph)
  m <- ecount(graph)
  
  # Special case: undefined for graphs with fewer than 2 nodes or no edges
  if (n < 2 || m == 0) {
    return(0)
  }
  
  # Degree assortativity coefficient
  asso <- assortativity_degree(graph, directed = FALSE)
  
  # Transform into hubness measure
  abh <- (1 - asso) / 2
  
  return(abh)
}

# Eigenvector Centrality Dispersion (ECD)
ECD <- function(graph, weights = NULL) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: undefined for n < 2
  if (n < 2) {
    return(0)
  }
  
  # Compute eigenvector centrality (unscaled values)
  ec <- eigen_centrality(graph, weights = weights, scale = FALSE)$vector
  
  # L2 normalization of eigenvector centrality vector
  l2_norm <- sqrt(sum(ec^2, na.rm = TRUE))
  if (l2_norm == 0 || is.na(l2_norm)) {
    return(0)
  }
  ec_l2 <- ec / l2_norm
  
  # Mean of normalized eigenvector centralities
  ecd <- mean(ec_l2, na.rm = TRUE)
  
  return(ecd)
}

# Normalized Betweenness Centralization (NBC)
NBC <- function(graph) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: betweenness centralization undefined for n < 3
  if (n < 3) {
    return(0)
  }
  
  # Compute normalized betweenness centralities
  bets <- betweenness(graph, normalized = TRUE)
  
  # Maximum betweenness
  bmax <- max(bets, na.rm = TRUE)
  
  # Numerator: sum of (bmax - betweenness of each node)
  numerator <- sum(bmax - bets, na.rm = TRUE)
  
  # Denominator: n - 1 (theoretical maximum, star graph)
  denominator <- (n - 1)
  
  # Normalized betweenness centralization
  nbc <- numerator / denominator
  
  return(nbc)
}

# Normalized Closeness Centralization (NCC)
NCC <- function(graph) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: closeness centralization undefined for n < 3
  if (n < 3) {
    return(0)
  }
  
  # Compute normalized closeness centralities
  # (use normalized = TRUE to ensure comparability across graphs)
  clos <- closeness(graph, normalized = TRUE)
  
  # Maximum closeness
  cmax <- max(clos, na.rm = TRUE)
  
  # Numerator: sum of (cmax - closeness of each node)
  numerator <- sum(cmax - clos, na.rm = TRUE)
  
  # Denominator: (n - 1)(n - 2) / (2n - 3), inverted as per formula
  denominator <- (n - 1) * (n - 2) / (2 * n - 3)
  
  # Normalized closeness centralization
  ncc <- numerator / denominator
  
  return(ncc)
}

# Normalized Degree Centralization (NDC)
NDC <- function(graph) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: for graphs with fewer than 3 nodes,
  # centralization is undefined → return 0
  if (n < 3) {
    return(0)
  }
  
  # Node degrees
  degs <- degree(graph)
  
  # Maximum and average degree
  dmax <- max(degs, na.rm = TRUE)
  davg <- mean(degs, na.rm = TRUE)
  
  # Numerator: n * (dmax - davg)
  numerator <- n * (dmax - davg)
  
  # Denominator: (n - 1)(n - 2), max possible value
  denominator <- (n - 1) * (n - 2)
  
  # Normalized degree centralization
  ndc <- numerator / denominator
  
  return(ndc)
}

# Normalized Degree Entropy (NDE)
NDE <- function(graph) {
  # Node degrees
  degs <- degree(graph)
  # Number of nodes
  n <- vcount(graph)
  # Special case: undefined for n < 2
  if (n < 2) {
    return(0)
  }
  suma <- 0
  # Compute entropy based on degree distribution
  for (i in 1:(n - 1)) {
    a <- sum(degs == i) / n
    if (a != 0)
      suma <- suma + a * log(a)
  }
  # Normalized by log(n)
  nde <- -suma / log(n)
  return(nde)
}

# Normalized Degree Variance (NDV)
NDV <- function(graph) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: variance undefined for n < 3
  if (n < 3) {
    return(0)
  }
  
  # Node degrees
  degs <- degree(graph)
  
  # Average degree
  davg <- mean(degs, na.rm = TRUE)
  
  # Numerator: population variance of degrees
  numerator <- mean((degs - davg)^2, na.rm = TRUE)
  
  # Possible max variance values
  a1 <- ((n - 1) * (n - 2)^2) / (n^2)  # star graph
  a2 <- ((2 * n^3 - 6 * n) - (4 * n - 6)^2) / (n^2)  # two-hub graph
  
  # Denominator = maximum achievable variance
  denominator <- max(a1, a2)
  
  # Normalized degree variance
  ndv <- numerator / denominator
  
  return(ndv)
}

# Normalized Gini Coefficient (NGC)
NGC <- function(graph) {
  # Number of nodes
  n <- vcount(graph)
  
  # Special case: Gini coefficient undefined for n < 3
  if (n < 3) {
    return(0)
  }
  
  # Node degrees and average degree
  degs <- degree(graph)
  deg_mu <- mean(degs, na.rm = TRUE)
  
  deg_dis <- 0
  # Sum of absolute differences between all pairs of degrees
  for (i in 1:n) {
    for (j in 1:n) {
      deg_dis <- deg_dis + abs(degs[i] - degs[j])
    }
  }
  
  # Numerator: Gini index for degree distribution
  numerator <- deg_dis / (2 * n^2 * deg_mu)
  
  # Denominator: maximum possible value (achieved in one-edge graph with isolates)
  denominator <- (n - 2) / n
  
  # Normalized Gini Coefficient
  ngc <- numerator / denominator
  
  return(ngc)
}

# Normalized Degree Hubness (NHD)
NHD <- function(graph) {
  # Number of nodes and edges
  n <- vcount(graph)
  m <- ecount(graph)
  
  # Special case: no hub dominance defined for
  # graphs with fewer than 2 nodes or no edges
  if (n < 2 || m == 0) {
    return(0)
  }
  
  # Node degrees
  degs <- degree(graph)
  
  # Hub dominance: max degree normalized by (n - 1)
  nhd <- max(degs, na.rm = TRUE) / (n - 1)
  
  return(nhd)
}

# Normalized Hub Formation Tendency (NHT)
NHT <- function(graph) {
  # Number of nodes (n) and edges (m)
  n <- vcount(graph)
  m <- ecount(graph)
  
  # Special case: if graph has fewer than 2 nodes or no edges,
  # the normalized hub tendency is defined to be 0.
  if (n < 2 || m == 0) {
    return(0)
  }
  
  # Compute node degrees
  degs <- degree(graph)
  
  # Numerator: average "squared degree" normalized by total degree
  numerator <- sum(degs^2) / sum(degs)
  
  # Denominator: (m + 1)/2 is the theoretical maximum of the numerator
  denominator <- (m + 1) / 2
  
  # Final NHT score
  nht <- numerator / denominator
  
  return(nht)
}

# Normalized Network Complexity (NNC)
NNC <- function(graph) {
  n <- vcount(graph)
  m <- ecount(graph)
  
  # Special case: edgeless graph
  if (m == 0) {
    return(0)
  }
  
  # Adjacency matrix eigenvalues
  A <- as.matrix(as_adjacency_matrix(graph))
  values <- eigen(A, only.values = TRUE)$values
  
  # λ̅(G): natural connectivity
  lambda_mu <- log(sum(exp(values)) / n)
  
  # λ_max: maximum natural connectivity (star graph)
  lambda_mu_max <- log((exp(n - 1) + (n - 1) * exp(-1)) / n)
  
  # Normalized Natural Connectivity
  nnc <- (lambda_mu_max - lambda_mu) / lambda_mu_max
  
  return(nnc)
}
