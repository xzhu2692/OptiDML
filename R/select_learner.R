#' Select Learner(s)
#'
#' Select one or more machine learning learners for Double Machine Learning.
#' 
#' @param type Character string specifying the learner type. Supported values:
#'   \itemize{
#'     \item \code{"ranger"} – Random forest using \pkg{ranger}.
#'     \item \code{"glmnet"} – Elastic-net regression with cross-validation.
#'     \item \code{"xgboost"} – Gradient boosting with XGBoost.
#'     \item \code{"ensemble"} – A list of three learners: ranger, glmnet, and xgboost.
#'   }
#'
#' @return Either a single \code{mlr3::Learner} object (for \code{"ranger"}, \code{"glmnet"}, \code{"xgboost"}) 
#'         or a named list of three learners (for \code{"ensemble"}).
#' @export
select_learner <- function(type) {

    if (type == "ranger") {
        return(
            mlr3::lrn(
                "regr.ranger",
                num.trees = 500,
                importance = "impurity"
            )
        )
    }

    if (type == "glmnet") {
        return(
            mlr3::lrn("regr.cv_glmnet")
        )
    }

    if (type == "xgboost") {
        return(
            mlr3::lrn(
                "regr.xgboost",
                nrounds = 100
            )
        )
    }

    if (type == "ensemble") {
        learners <- list(
            ranger = mlr3::lrn(
                "regr.ranger",
                num.trees = 300
            ),
            glmnet = mlr3::lrn(
                "regr.cv_glmnet"
            ),
            xgboost = mlr3::lrn(
                "regr.xgboost",
                nrounds = 100
            )
        )
        return(learners)
    }

    stop("Unsupported learner type: ", type)
}
