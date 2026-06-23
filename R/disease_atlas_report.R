#' Disease atlas report
#'
#' @param atlas Disease causal atlas.
#' @param file Output html file.
#'
#' @return File path.
#' @export

disease_atlas_report <- function(
    atlas,
    file = "disease_causal_atlas.html"
){

    n_total <- nrow(atlas$screen)
    n_sig <- nrow(atlas$significant)

    html <- paste0(
        "<html><body>",
        "<h1>Disease Causal Atlas</h1>",
        "<p>Total tests: ", n_total, "</p>",
        "<p>FDR-significant results: ", n_sig, "</p>",
        "<h2>Interpretation</h2>",
        "<p>The atlas summarizes exposure-disease causal associations ",
        "estimated using OptiDML.</p>",
        "</body></html>"
    )

    writeLines(
        html,
        file
    )

    file
}
