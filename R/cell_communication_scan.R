#' Cell communication scan
#'
#' @param ligand_receptor_table Data frame.
#'
#' @return Ranked interactions.
#' @export

cell_communication_scan <- function(
    ligand_receptor_table
){

    ligand_receptor_table$CommunicationScore <-
        abs(
            ligand_receptor_table$Effect
        )

    ligand_receptor_table[
        order(
            -ligand_receptor_table$CommunicationScore
        ),
    ]
}
