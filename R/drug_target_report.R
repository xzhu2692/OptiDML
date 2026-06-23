#' Drug target report
#'
#' Generate drug target discovery report.
#'
#' @param targets Prioritized target table.
#' @param file Output HTML file.
#'
#' @return File path.
#' @export

drug_target_report <- function(
    targets,
    file = "drug_target_report.html"
){

    top <- utils::head(
        targets,
        10
    )

    html <- paste0(
        "<html><body>",
        "<h1>Drug Target Discovery Report</h1>",
        "<p>Top candidate targets identified by OptiDML.</p>",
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
