#' Graph neural-style causal network
#'
#' Lightweight graph propagation score for causal paths.
#'
#' @param nodes Character vector of nodes.
#' @param edges Data frame with from, to, weight.
#' @param n_iter Propagation iterations.
#'
#' @return Data frame.
#' @export

gnn_causal_network <- function(nodes, edges, n_iter = 10){

    if(!all(c("from", "to") %in% names(edges))){
        stop("edges must contain from and to columns.")
    }

    if(!"weight" %in% names(edges)){
        edges$weight <- 1
    }

    score <- stats::setNames(rep(1, length(nodes)), nodes)

    for(i in seq_len(n_iter)){

        new_score <- score * 0.5

        for(j in seq_len(nrow(edges))){

            from <- edges$from[j]
            to <- edges$to[j]

            if(from %in% names(score) && to %in% names(score)){
                new_score[to] <- new_score[to] +
                    0.5 * score[from] * edges$weight[j]
            }
        }

        score <- new_score / max(new_score)
    }

    data.frame(
        node = names(score),
        causal_score = as.numeric(score),
        stringsAsFactors = FALSE
    )
}
