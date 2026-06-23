#' Leave-one-out influence score
#'
#' @param loo Leave-one-out result.
#'
#' @return Data frame.
#' @export

leave_one_out_influence <- function(loo){

    ref <- median(
        loo$Estimate,
        na.rm = TRUE
    )

    loo$Influence <- abs(
        loo$Estimate - ref
    )

    loo[
        order(
            -loo$Influence
        ),
    ]
}
