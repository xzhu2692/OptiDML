#' Reproducibility score
#'
#' @param result result
#'
#' @return score
#' @export

reproducibility_score <- function(result){

    score <- 100

    if(is.null(
        result$bootstrap
    )){

        score <- score-30

    }

    if(is.null(
        result$steiger
    )){

        score <- score-20

    }

    score

}
