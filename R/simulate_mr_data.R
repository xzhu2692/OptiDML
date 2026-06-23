#' Simulate MR Dataset
#'
#' @param n Number SNPs
#' @param beta True effect
#'
#' @return data.frame
#' @export

simulate_mr_data <- function(

    n=100,

    beta=.3

){

    data.frame(

        beta.exposure=
            rnorm(
                n,
                .1,
                .05
            ),

        beta.outcome=
            beta*
            rnorm(
                n,
                .1,
                .05
            ),

        se.exposure=
            runif(
                n,
                .01,
                .05
            ),

        af.exposure=
            runif(
                n,
                .05,
                .5
            )

    )

}
