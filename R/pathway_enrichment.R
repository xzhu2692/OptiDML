#' Pathway enrichment
#'
#' @param genes Significant genes or proteins.
#' @param pathway_list Named list of pathways.
#'
#' @return Enrichment table.
#' @export

pathway_enrichment <- function(genes, pathway_list){

    universe <- unique(unlist(pathway_list))
    genes <- unique(genes)

    res <- lapply(names(pathway_list), function(pw){

        overlap <- length(intersect(genes, pathway_list[[pw]]))

        p <- stats::phyper(
            overlap - 1,
            length(pathway_list[[pw]]),
            length(universe) - length(pathway_list[[pw]]),
            length(genes),
            lower.tail = FALSE
        )

        data.frame(
            Pathway = pw,
            Overlap = overlap,
            P = p
        )
    })

    out <- do.call(rbind, res)
    out$FDR <- stats::p.adjust(out$P, method = "BH")
    out[order(out$FDR), ]
}
