#' Extract Bootstrap Results
#'
#' @export

extract_bootstrap_results <- function(x){

    data.frame(

        Mean =
            mean(x),

        SD =
            sd(x),

        CI.lower =
            quantile(x, 0.025),

        CI.upper =
            quantile(x, 0.975)

    )

}