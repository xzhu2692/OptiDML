#' Write migration guide
#'
#' @param file Output file.
#'
#' @return File path.
#' @export

write_migration_guide <- function(file = "MIGRATION_GUIDE.md"){

    txt <- paste0(
        "# OptiDML Migration Guide\n\n",
        "## v1.0.0 stable API\n\n",
        "The following functions are considered stable:\n\n",
        paste(
            paste0("- `", stable_api(), "`"),
            collapse = "\n"
        ),
        "\n\n",
        "Experimental APIs may change in future releases.\n"
    )

    writeLines(txt, file)

    file
}
