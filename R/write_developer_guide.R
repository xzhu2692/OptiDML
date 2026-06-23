#' Write developer guide
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_developer_guide <- function(file = "DEVELOPER_GUIDE.md"){

    txt <- paste0(
        "# OptiDML Developer Guide\n\n",
        "## Development workflow\n\n",
        "```r\n",
        "devtools::document()\n",
        "devtools::test()\n",
        "devtools::check()\n",
        "```\n\n",
        "## API stability\n\n",
        "Stable APIs are listed using:\n\n",
        "```r\n",
        "stable_api()\n",
        "```\n\n",
        "Experimental functions should be documented but not treated as frozen.\n"
    )

    writeLines(txt, file)

    file
}
