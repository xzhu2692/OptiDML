#' Causal confidence score
#'
#' Integrate multiple evidence
#'
#' @param model DML result
#' @param stability Stability result
#' @param bayesian Bayesian result
#'
#' @return confidence score
#' @export

causal_confidence <- function(

    model,
    stability=NULL,
    bayesian=NULL

){

    score <- 0

    if(model$p < 0.05){

        score <- score + 30

    }

    if(abs(model$estimate)>0.1){

        score <- score + 20

    }

    if(!is.null(stability)){

        s <- mean(
            stability$selection_frequency
        )

        score <- score + s*30

    }

    if(!is.null(bayesian)){

        width <- abs(

            bayesian$ci_upper-
            bayesian$ci_lower

        )

        score <- score + max(
            0,
            20-width*10
        )

    }

    score <- min(
        score,
        100
    )

    list(

        score=score,

        interpretation=

        if(score>80){

            "High confidence"

        }else if(score>50){

            "Moderate confidence"

        }else{

            "Low confidence"

        }

    )

}
