#' Allele match status
#'
#' @param ea_exp Exposure effect allele.
#' @param oa_exp Exposure other allele.
#' @param ea_out Outcome effect allele.
#' @param oa_out Outcome other allele.
#'
#' @return Match status.
#' @export

allele_match_status <- function(
    ea_exp,
    oa_exp,
    ea_out,
    oa_out
){

    same <- ea_exp == ea_out & oa_exp == oa_out
    flip <- ea_exp == oa_out & oa_exp == ea_out

    status <- rep(
        "mismatch",
        length(ea_exp)
    )

    status[same] <- "aligned"
    status[flip] <- "flip"

    status
}
