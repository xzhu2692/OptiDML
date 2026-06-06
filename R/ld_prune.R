#' LD Pruning
#'
#' Remove duplicated SNPs
#'
#' @param data Exposure data
#'
#' @return Pruned data
#' @export

ld_prune <- function(
    data,
    r2 = 0.01,
    kb = 10000
){

    message(
        "LD pruning module will be integrated with PLINK."
    )

    data

}