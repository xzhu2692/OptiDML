#' Build causal pathway graph
#'
#' @param data data
#'
#' @return igraph object
#' @export

pathway_graph <- function(data){

    if(!requireNamespace(
        "igraph",
        quietly=TRUE
    )){
        stop(
            "Please install igraph"
        )
    }

    edges <- data.frame(

        from=
        c(
            "Instrument",
            "Exposure"
        ),

        to=
        c(
            "Exposure",
            "Outcome"
        )
    )

    igraph::graph_from_data_frame(
        edges
    )

}
