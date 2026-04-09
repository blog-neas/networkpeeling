
library(tidyverse)
library(igraph)
library(DirectedClustering)

set.seed(123)
G <- sample_gnp(50, 0.9, directed = TRUE) %>% 
  set_edge_attr("weight", value = sample(1:5, ecount(.), replace = TRUE))

result <- wGCC(G)
result$F_mean
result$F_wmean
result$F

