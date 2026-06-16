#' Select Learner
#' @param type Learner type
#' @importFrom ranger ranger
#'
#' @export

select_learner <- function(type){

    if(type == "ranger"){

        return(
            mlr3::lrn(
                "regr.ranger",
                num.trees = 500,
                importance = "impurity"
            )
        )

    }

    if(type == "glmnet"){

        return(
            mlr3::lrn(
                "regr.cv_glmnet"
            )
        )

    }

    if(type == "xgboost"){

        return(
            mlr3::lrn(
                "regr.xgboost",
                nrounds = 100
            )
        )

    }

    stop("Unsupported learner")

}
