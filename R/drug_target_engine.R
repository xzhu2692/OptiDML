#' Drug target discovery engine
#'
#' @param target_table Target table with target, estimate and p.
#' @param pathway_list Optional pathway list.
#'
#' @return Drug target discovery object.
#' @export

drug_target_engine <- function(
    target_table,
    pathway_list = NULL
){

    pathway_res <- NULL

    if(!is.null(pathway_list)){
        pathway_res <- pathway_enrichment(
            genes = target_table$target,
            pathway_list = pathway_list
        )
    }

    prioritized <- target_prioritization(
        target_table,
        pathway_table = pathway_res
    )

    list(
        targets = prioritized,
        pathway = pathway_res,
        generated_at = Sys.time()
    )
}
