#' OptiDML configuration
#'
#' @return Default configuration list.
#' @export

optidml_config <- function(){

    list(
        p_threshold = 5e-8,
        F_threshold = 10,
        learner = "ranger",
        n_folds = 5,
        n_boot = 200,
        fdr_method = "BH",
        seed = 123
    )
}
