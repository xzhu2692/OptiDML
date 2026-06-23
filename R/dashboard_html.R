#' Interactive OptiDML dashboard
#'
#' Generate interactive HTML dashboard
#'
#' @param result OptiDML result object
#' @param file Output html
#'
#' @return html file path
#' @export

dashboard_html <- function(
        result,
        file="OptiDML_dashboard.html"
){

    if(!requireNamespace(
        "htmlwidgets",
        quietly=TRUE
    )){
        stop(
            "Please install htmlwidgets"
        )
    }

    if(!requireNamespace(
        "plotly",
        quietly=TRUE
    )){
        stop(
            "Please install plotly"
        )
    }

    est <- result$results

    p1 <- plotly::plot_ly(
        est,
        x=~Method,
        y=~Estimate,
        type="bar"
    )

    htmlwidgets::saveWidget(
        p1,
        file
    )

    invisible(file)

}
