#' Generate full manuscript draft
#'
#' @param result OptiDML result.
#'
#' @return Character.
#' @export

manuscript_full <- function(result){

    paste0(
        "# Abstract\n\n",
        write_abstract(result),
        "\n\n# Methods\n\n",
        write_methods_section(result),
        "\n\n# Results\n\n",
        write_results_section(result),
        "\n\n# Discussion\n\n",
        write_discussion(result),
        "\n\n# Limitations\n\n",
        write_limitations()
    )
}
