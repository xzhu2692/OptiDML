#' Automatic ensemble weighting
#'
#' @param performances Model performance
#'
#' @return Weight vector
#' @export

ensemble_weights <- function(
        performances
){

    inv <- 1/performances

    w <- inv/sum(inv)

    data.frame(

        Learner=
        names(w),

        Weight=
        w

    )

}
