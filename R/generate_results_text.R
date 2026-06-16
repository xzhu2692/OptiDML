#' Generate SCI-style Results text
#'
#' @param obj Output from run_dml()
#'
#' @return Character string (Results section)
#' @export
generate_results_text <- function(obj) {

    paste0(
        "We analyzed ", obj$n, " SNPs. ",
        "The causal effect estimated by Double Machine Learning was ",
        round(obj$estimate, 4),
        " (95% CI ",
        round(obj$ci[1], 4), ", ",
        round(obj$ci[2], 4), "), ",
        "with a P-value of ",
        signif(obj$p, 3), "."
    )
}
