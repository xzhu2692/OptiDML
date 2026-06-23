#' Write GitHub Actions workflow
#'
#' @param file Workflow file.
#'
#' @return File path.
#' @export

write_github_actions <- function(file = ".github/workflows/R-CMD-check.yaml"){

    dir.create(".github/workflows", showWarnings = FALSE, recursive = TRUE)

    txt <- paste0(
        "on:\n",
        "  push:\n",
        "  pull_request:\n\n",
        "name: R-CMD-check\n\n",
        "jobs:\n",
        "  R-CMD-check:\n",
        "    runs-on: ubuntu-latest\n",
        "    steps:\n",
        "      - uses: actions/checkout@v4\n",
        "      - uses: r-lib/actions/setup-r@v2\n",
        "      - uses: r-lib/actions/setup-r-dependencies@v2\n",
        "      - uses: r-lib/actions/check-r-package@v2\n"
    )

    writeLines(txt, file)

    file
}
