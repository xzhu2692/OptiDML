#' Performance benchmark
#'
#' @param sizes Vector of SNP counts.
#'
#' @return Benchmark table.
#' @export

performance_benchmark <- function(
    sizes = c(50, 100, 200)
){

    res <- lapply(
        sizes,
        function(n){

            dat <- example_harmonised_data(n)

            prof <- profile_runtime(
                run_dml(dat)
            )

            data.frame(
                N = n,
                RuntimeSeconds = prof$runtime_seconds,
                Estimate = prof$result$estimate,
                SE = prof$result$se
            )
        }
    )

    do.call(rbind, res)
}
