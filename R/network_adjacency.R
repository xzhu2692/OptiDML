#' Network adjacency matrix
#'
#' @param graph Network graph.
#'
#' @return Matrix.
#' @export

network_adjacency <- function(graph){

    as.matrix(
        igraph::as_adjacency_matrix(
            graph
        )
    )
}
