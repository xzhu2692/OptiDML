#' Therapeutic repurposing report
#'
#' @param repurposing_object Output from therapeutic_repurposing_engine().
#' @param file Output HTML file.
#'
#' @return File path.
#' @export

repurposing_report <- function(
    repurposing_object,
    file = "therapeutic_repurposing_report.html"
){

    top <- utils::head(
        repurposing_object$ranked,
        10
    )

    html <- paste0(
        "<html><body>",
        "<h1>Therapeutic Repurposing Report</h1>",
        "<p>Candidate drugs were prioritized using causal evidence, ",
        "target mapping, and direction consistency.</p>",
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
