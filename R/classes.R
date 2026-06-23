#' OptiDML result v2 class
#'
#' Unified result object for advanced
#' DML extensions.
#'
#' @param estimate causal estimate
#' @param se standard error
#' @param ci_lower lower CI
#' @param ci_upper upper CI
#' @param p p-value
#' @param learner learner name
#' @param diagnostics diagnostics
#' @param uncertainty uncertainty metrics
#' @param metadata metadata
#'
#' @return optidml_result_v2 object
#'
#' @keywords internal

new_optidml_result <- function(
    estimate=NULL,
    se=NULL,
    ci_lower=NULL,
    ci_upper=NULL,
    p=NULL,
    learner=NULL,
    diagnostics=list(),
    uncertainty=list(),
    metadata=list()
){

    structure(

        list(

            estimate=estimate,
            se=se,
            ci_lower=ci_lower,
            ci_upper=ci_upper,
            p=p,

            learner=learner,

            diagnostics=diagnostics,

            uncertainty=uncertainty,

            metadata=metadata

        ),

        class=c(
            "optidml_result_v2",
            "optidml_result"
        )

    )

}

#' @export

print.optidml_result_v2 <- function(
    x,
    ...
){

cat(

sprintf(
"\nEstimate: %.4f\nSE: %.4f\n95%%CI: [%.4f, %.4f]\nP: %.3g\n",

x$estimate,
x$se,
x$ci_lower,
x$ci_upper,
x$p
)

)

invisible(x)

}
