#' Single-cell mediation scan
#'
#' @param exposure_to_celltype Data frame.
#' @param celltype_to_outcome Data frame.
#'
#' @return Ranked cell types.
#' @export

singlecell_mediation_scan <- function(
    exposure_to_celltype,
    celltype_to_outcome
){

    merged <- merge(
        exposure_to_celltype,
        celltype_to_outcome,
        by = "CellType"
    )

    merged$IndirectEffect <-
        merged$BetaXC *
        merged$BetaCY

    merged[
        order(
            -abs(merged$IndirectEffect)
        ),
    ]
}
