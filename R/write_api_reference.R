#' Write API reference
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_api_reference <- function(file = "API_REFERENCE.md"){

    api <- api_freeze()

    txt <- paste0(
        "# OptiDML API Reference\n\n",
        paste(
            apply(
                api,
                1,
                function(x){
                    paste0(
                        "## ",
                        x[["Function"]],
                        "\n\n",
                        "- Family: ",
                        x[["Family"]],
                        "\n",
                        "- Lifecycle: ",
                        x[["Lifecycle"]],
                        "\n",
                        "- Version: ",
                        x[["Version"]],
                        "\n\n"
                    )
                }
            ),
            collapse = "\n"
        )
    )

    writeLines(txt, file)

    file
}
