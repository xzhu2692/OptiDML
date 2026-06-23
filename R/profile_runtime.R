#' Profile runtime
#'
#' @param expr Expression to evaluate.
#'
#' @return Runtime result.
#' @export

profile_runtime <- function(expr){

    start <- Sys.time()

    result <- eval(
        substitute(expr),
        parent.frame()
    )

    end <- Sys.time()

    list(
        result = result,
        runtime_seconds = as.numeric(
            difftime(
                end,
                start,
                units = "secs"
            )
        )
    )
}
