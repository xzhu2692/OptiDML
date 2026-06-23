#' Pathomics DML
#'
#' Rank digital pathology features.
#'
#' @param pathology_table Data frame with slide, region, feature, value.
#'
#' @return Ranked pathology feature table.
#' @export

pathomics_dml <- function(pathology_table){

    required <- c("slide", "region", "feature", "value")

    if(!all(required %in% names(pathology_table))){
        stop("Input must contain slide, region, feature and value.")
    }

    out <- stats::aggregate(
        value ~ region + feature,
        data = pathology_table,
        FUN = mean
    )

    out$Score <- abs(out$value)

    out <- out[order(out$Score, decreasing = TRUE), ]

    rownames(out) <- NULL

    out
}
