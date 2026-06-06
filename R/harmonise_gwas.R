#' Harmonise Exposure and Outcome GWAS
#'
#' @export

harmonise_gwas <- function(
    exposure_data,
    outcome_data
){

    exposure_data <- exposure_data |>
        dplyr::rename(
            beta.exposure = beta,
            se.exposure   = se,
            af.exposure   = af,
            pval.exposure = pval
        )

    outcome_data <- outcome_data |>
        dplyr::rename(
            beta.outcome = beta,
            se.outcome   = se,
            af.outcome   = af,
            pval.outcome = pval
        )

    exposure_keep <- exposure_data |>
        dplyr::select(

            SNP_id,

            beta.exposure,
            se.exposure,
            af.exposure,

            pval.exposure,

            F_statistic

        )

    outcome_keep <- outcome_data |>
        dplyr::select(

            SNP_id,

            beta.outcome,
            se.outcome,
            af.outcome,

            pval.outcome

        )

    merged <- dplyr::inner_join(

        exposure_keep,
        outcome_keep,

        by = "SNP_id"

    )

    merged

}
