#' Sensitivity confidence score
#'
#' @param q_p Cochran Q p-value.
#' @param egger_p Egger intercept p-value.
#'
#' @return Score.
#' @export

sensitivity_confidence_score <- function(
    q_p,
    egger_p
){

    score <- 100

    if(q_p < 0.05){
        score <- score - 30
    }

    if(egger_p < 0.05){
        score <- score - 30
    }

    max(score, 0)
}
