peelingGCC <- function(g, type = "directed", attr = "weight"){
  require(igraph)
  require(DirectedClustering)
  stopifnot(class(g)=="igraph")
  
  # comment this line if you want to use weighted indicators in each slice   
  attr = NULL
  
  # step 0
  mat <- as_adjacency_matrix(g, attr = attr, sparse = FALSE)
  
  gccF <- NULL
  gccF_cycle <- NULL
  gccF_in <- NULL
  gccF_out <- NULL
  gccF_middleman <- NULL
  gccF <- c(gccF, DirectedClustering::ClustF(mat, type=type)$GlobaltotalCC)
  gccF_cycle <- c(gccF_cycle, DirectedClustering::ClustF(mat, type=type)$GlobalcycleCC)
  gccF_in <- c(gccF_in, DirectedClustering::ClustF(mat, type=type)$GlobalinCC)
  gccF_out <- c(gccF_out, DirectedClustering::ClustF(mat, type=type)$GlobaloutCC)
  gccF_middleman <- c(gccF_middleman, DirectedClustering::ClustF(mat, type=type)$GlobalmiddlemanCC)
  
  n.edges <- NULL
  n.edges <- c(n.edges, length(E(g)))
  
  nets <- NULL
  nets <- c(nets, list(g))
  
  
  while ( length(V(g)) >= 3 ){
    
    # update weights
    E(g)$weight <- E(g)$weight - 1
    # exit from while if weights are null
    if(sum(E(g)$weight) == 0) break
    
    # delete null edges
    g <- g - edge(E(g)[E(g)$weight == 0])
    
    # # delete isolated nodes
    g <- delete_vertices(g, which(igraph::degree(g)==0))   # TC_results_p2
    
    # adj mat
    mat <- as_adjacency_matrix(g, attr = attr, sparse = FALSE)
    
    # GCC indices
    gccF <- c(gccF, DirectedClustering::ClustF(mat, type=type)$GlobaltotalCC)
    gccF_cycle <- c(gccF_cycle, DirectedClustering::ClustF(mat, type=type)$GlobalcycleCC)
    gccF_in <- c(gccF_in, DirectedClustering::ClustF(mat, type=type)$GlobalinCC)
    gccF_out <- c(gccF_out, DirectedClustering::ClustF(mat, type=type)$GlobaloutCC)
    gccF_middleman <- c(gccF_middleman, DirectedClustering::ClustF(mat, type=type)$GlobalmiddlemanCC)
    n.edges <- c(n.edges, length(E(g)))
    nets <- c(nets, list(g))
  }
  
  return(list("gccF"=gccF, 
              "gccF_cycle"=gccF_cycle, 
              "gccF_in"=gccF_in, 
              "gccF_out"=gccF_out,
              "gccF_middleman"=gccF_middleman,
              "n.edges"=n.edges, 
              "nets"=nets
  ))
}

wGCC <- function(G){
  require(igraph)
  
  stopifnot(class(G)=="igraph")
  stopifnot(is_weighted(G) | !is.null(E(G)$weight))
  stopifnot(max(E(G)$weight) != 1)
  
  peel <- peelingGCC(G)
  
  wGCCF_mean <- mean(peel$gccF)
  wGCCF_wmean <- weighted.mean(peel$gccF, w = peel$n.edges)

  bmat <- get.adjacency(G,attr = NULL, sparse = FALSE)
  bGCCF <- DirectedClustering::ClustF(bmat,type="directed")$GlobaltotalCC

  return(list("F_mean" = wGCCF_mean, 
              "F_wmean" = wGCCF_wmean, 
              "F" = bGCCF,
              "step" = list("F" = peel$gccF, "n.edges" = peel$n.edges)))
}
