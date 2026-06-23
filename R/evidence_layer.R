#' Literature-aware evidence layer
#'
#' Retrieve PubMed evidence for causal interpretation.
#'
#' @param keywords Character vector.
#'
#' @return Data frame.
#' @export

evidence_layer <- function(keywords){

    out <- lapply(
        keywords,
        pubmed_evidence
    )

    do.call(rbind, out)
}
