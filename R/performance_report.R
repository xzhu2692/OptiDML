#' Performance report
#'
#' @param benchmark Performance benchmark table.
#' @param file Output HTML file.
#'
#' @return File path.
#' @export

performance_report <- function(
    benchmark,
    file = "performance_report.html"
){

    html <- paste0(
        "<html><body>",
        "<h1>OptiDML Performance Report</h1>",
        "<pre>",
        paste(
            capture.output(
                print(benchmark)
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
