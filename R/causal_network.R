#' Build causal network
#'
#' @param data data
#'
#' @return graph
#' @export

causal_network <- function(data){

    edges <- data.frame(

        from=c(
            "SNP",
            "Exposure",
            "Mediator"
        ),

        to=c(
            "Exposure",
            "Mediator",
            "Outcome"
        )

    )

    igraph::graph_from_data_frame(
        edges
    )

}
