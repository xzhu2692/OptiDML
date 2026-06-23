#' Drug-target mapping
#'
#' Map candidate targets to drugs.
#'
#' @param target_table Target table with target column.
#' @param drug_database Drug database with drug and target columns.
#'
#' @return Drug-target mapping table.
#' @export

drug_target_mapping <- function(
    target_table,
    drug_database
){

    required_target <- "target"
    required_drug <- c("drug", "target")

    if(!required_target %in% names(target_table)){
        stop("target_table must contain target column.")
    }

    if(!all(required_drug %in% names(drug_database))){
        stop("drug_database must contain drug and target columns.")
    }

    merge(
        target_table,
        drug_database,
        by = "target",
        all.x = TRUE
    )
}
