#' Ensemble Learner Constructor
#'
#' Build a stacked ensemble learner using mlr3pipelines.
#' Default base learners: ranger, xgboost, and glmnet.
#'
#' @return A mlr3 `GraphLearner` object.
#' @export
#' @importFrom mlr3pipelines %>>%
#' @importFrom mlr3 lrn
ensemble_learner <- function() {

    requireNamespace("mlr3pipelines", quietly = TRUE)
    requireNamespace("mlr3learners", quietly = TRUE)

    ranger <- mlr3::lrn(
        "regr.ranger",
        num.trees = 500
    )

    xgb <- mlr3::lrn(
        "regr.xgboost",
        nrounds = 100
    )

    glmnet <- mlr3::lrn(
        "regr.cv_glmnet"
    )

    graph <-
        mlr3pipelines::gunion(
            list(
                ranger,
                xgb,
                glmnet
            )
        ) %>>%
        mlr3pipelines::po("regravg")

    mlr3pipelines::GraphLearner$new(graph)
}

