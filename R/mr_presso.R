#' MR-PRESSO Analysis
#'
#' Detect horizontal pleiotropic outliers.
#'
#' @param data Harmonised dataset.
#' @param NbDistribution Number of permutations.
#'
#' @return List.
#'
#' @export

mr_presso <- function(
    data,
    NbDistribution = 1000
){

    if(!requireNamespace(
        "MRPRESSO",
        quietly = TRUE
    )){
        stop(
            "Please install MRPRESSO"
        )
    }

    raw <- MRPRESSO::mr_presso(
        BetaOutcome = "beta.outcome",
        BetaExposure = "beta.exposure",
        SdOutcome = "se.outcome",
        SdExposure = "se.exposure",
        OUTLIERtest = TRUE,
        DISTORTIONtest = TRUE,
        data = data,
        NbDistribution = NbDistribution,
        SignifThreshold = 0.05
    )

    list(
        raw = raw,
        global_p =
            tryCatch(
                raw$`MR-PRESSO results`$`Global Test`$Pvalue,
                error=function(e) NA
            )
    )
}
