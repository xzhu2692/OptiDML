#' Meta learner recommendation
#'
#' @param data harmonized data
#'
#' @return recommended learner
#' @export

meta_learner <- function(data){

    n <- nrow(data)

    if(n < 50){

        return("glmnet")

    }

    if(n < 500){

        return("ranger")

    }

    return("xgboost")

}
