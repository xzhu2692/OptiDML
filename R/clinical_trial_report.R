#' Clinical trial prioritization report
#'
#' @param trial_object Output from clinical_trial_engine().
#' @param file Output HTML file.
#'
#' @return File path.
#' @export

clinical_trial_report <- function(
    trial_object,
    file = "clinical_trial_prioritization_report.html"
){

    top <- utils::head(
        trial_object$translational_priority,
        10
    )

    html <- paste0(
        "<html><body>",
        "<h1>Clinical Trial Prioritization Report</h1>",
        "<p>Candidate therapeutic agents were ranked using causal evidence, ",
        "directional consistency, and translational feasibility.</p>",
        "<pre>",
        paste(
            capture.output(
                print(top)
            ),
            collapse = "\n"
        ),
        "</pre>",
        "</body></html>"
    )

    writeLines(
        html,
        file
    )

    file
}
