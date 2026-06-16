#' Feature importance extraction
#'
#' @param model Fitted OptiDML model
#'
#' @return Feature importance table
#' @export

feature_importance <- function(model){

    if(is.null(model$model)){
        stop("No underlying model found.")
    }

    fit <- model$model

    imp_list <- list()

    if("learner" %in% class(fit$ml_l)){

        if(requireNamespace(
            "xgboost",
            quietly=TRUE
        )){

            imp <- xgboost::xgb.importance(
                model=fit$ml_l$model
            )

            imp_list[[1]] <- stats::setNames(
                imp$Gain,
                imp$Feature
            )

        }

    }

    if(length(imp_list)==0){

        return(
            data.frame(
                Feature=NA,
                Importance=NA
            )
        )

    }

    vals <- unlist(imp_list)

    data.frame(
        Feature=names(vals),
        Importance=as.numeric(vals)
    )

}
