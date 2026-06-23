#' Large-scale readiness score
#'
#' @param benchmark Performance benchmark table.
#'
#' @return Readiness score.
#' @export

large_scale_readiness <- function(benchmark){

    avg_runtime <- mean(
        benchmark$RuntimeSeconds,
        na.rm = TRUE
    )

    score <- 100 - min(
        100,
        avg_runtime * 10
    )

    list(
        average_runtime = avg_runtime,
        readiness_score = score
    )
}
