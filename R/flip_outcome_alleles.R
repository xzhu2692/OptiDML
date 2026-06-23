#' Flip outcome alleles
#'
#' @param data Harmonised candidate data.
#'
#' @return Data with flipped outcome beta where needed.
#' @export

flip_outcome_alleles <- function(data){

    required <- c(
        "effect_allele.exposure",
        "other_allele.exposure",
        "effect_allele.outcome",
        "other_allele.outcome",
        "beta.outcome"
    )

    if(!all(required %in% names(data))){
        stop(
            "Missing required allele columns.",
            call. = FALSE
        )
    }

    status <- allele_match_status(
        data$effect_allele.exposure,
        data$other_allele.exposure,
        data$effect_allele.outcome,
        data$other_allele.outcome
    )

    data$allele_status <- status

    flip_idx <- status == "flip"

    data$beta.outcome[flip_idx] <-
        -data$beta.outcome[flip_idx]

    data$effect_allele.outcome[flip_idx] <-
        data$effect_allele.exposure[flip_idx]

    data$other_allele.outcome[flip_idx] <-
        data$other_allele.exposure[flip_idx]

    data
}
