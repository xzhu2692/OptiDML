#' Write manuscript-ready results text
#'
#' Generate publication-ready results text from
#' OptiDML outputs.
#'
#' @param model Fitted DML model result.
#' @param bootstrap Bootstrap summary results.
#' @param file Output text file.
#'
#' @return Character string containing manuscript-ready text.
#'
#' @export

write_paper_text <- function(
    model,
    bootstrap,
    file = "manuscript_results.txt"
){

    est <- round(model$estimate, 4)

    ci_l <- round(bootstrap$ci_lower, 4)
    ci_u <- round(bootstrap$ci_upper, 4)

    pval <- signif(model$p_value, 3)

    txt <- paste0(
        "Double Machine Learning analysis identified a causal effect estimate of ",
        est,
        " (95% CI ",
        ci_l,
        " to ",
        ci_u,
        ", P = ",
        pval,
        ")."
    )

    writeLines(txt, file)

    invisible(txt)
}
