#' Study quality score
#'
#' @param result result
#'
#' @return score
#' @export

study_quality_score <- function(result){

    score <- 0

    if(result$model$n>100){

        score <- score+1

    }

    if(result$model$p<0.05){

        score <- score+1

    }

    if(!is.null(
        result$steiger
    )){

        score <- score+1

    }

    score*33.3

}
