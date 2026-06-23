#' Instrument report
#'
#' @param data Harmonised data.
#'
#' @return List.
#' @export

instrument_report <- function(data){

    list(
        strength =
            instrument_strength_summary(data),

        weak_iv =
            weak_iv_diagnostic(data),

        effective_n =
            effective_instrument_count(data),

        quality_score =
            instrument_quality_score(data)
    )
}
