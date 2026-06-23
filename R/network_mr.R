#' Network MR
#'
#' @param edges Data frame.
#'
#' @return Graph object.
#' @export

network_mr <- function(edges){

    igraph::graph_from_data_frame(
        edges,
        directed = TRUE
    )
}
