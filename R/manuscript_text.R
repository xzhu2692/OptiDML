#' Generate Results Paragraph
#'
#' Produce manuscript-ready Results text.
#'
#' @param model OptiDML result.
#'
#' @return Character.
#'
#' @export

manuscript_text <- function(model){

    paste0(

        "Using ",

        model$n,

        " instrumental variants, ",

        "OptiDML estimated a causal effect of ",

        round(model$estimate,3),

        " (95% CI ",

        round(model$ci[1],3),

        ", ",

        round(model$ci[2],3),

        "), P = ",

        signif(model$p,3),

        "."

    )

}
