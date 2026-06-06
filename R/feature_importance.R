#' Feature Importance
#'
#' Extract variable importance from DML learners.
#'
#' @param model DML model.
#'
#' @return Data frame.
#'
#' @export

feature_importance <- function(model){

  folds <- model$model$models$ml_l$beta.exposure[[1]]

  imp_list <- lapply(
    folds,
    function(x)
      x$model$model$variable.importance
  )

  imp_mat <- do.call(
    cbind,
    imp_list
  )

  imp_mean <- rowMeans(imp_mat)

  data.frame(
    Feature = names(imp_mean),
    Importance = as.numeric(imp_mean)
  ) |>
    dplyr::arrange(
      dplyr::desc(Importance)
    )
}