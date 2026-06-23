#' Plot network MR graph
#'
#' @param graph Output from network_mr().
#'
#' @return Plot object or graph.
#' @export

plot_network_mr <- function(graph){

    if(!requireNamespace(
        "igraph",
        quietly = TRUE
    )){
        stop(
            "Please install igraph.",
            call. = FALSE
        )
    }

    plot(
        graph,
        vertex.size = 25,
        vertex.label.cex = 0.8,
        edge.arrow.size = 0.4,
        main = "Network MR"
    )

    invisible(graph)
}
