#' Multivariable DML-MR
#'
#' Multiple exposures causal inference.
#'
#' @param data Harmonised GWAS data.
#'
#' @return A list containing:
#'   \item{estimates}{Matrix of causal estimates.}
#'   \item{model}{The fitted DML model.}
#' @export
multivariable_dml_mr <- function(data) {

    model <- run_dml(data)

    beta_matrix <- matrix(
        model$estimate,
        ncol = 1
    )

    list(
        estimates = beta_matrix,
        model = model
    )
}
