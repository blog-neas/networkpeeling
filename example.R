library(tidyverse)
library(igraph)
library(DirectedClustering)

source(peelingGCC)

set.seed(123)
G <- erdos.renyi.game(10, 0.3, directed = TRUE
) %>% 
  set_edge_attr("weight", value = sample(1:5, ecount(.), replace = TRUE))
result <- peelingGCC(G)


