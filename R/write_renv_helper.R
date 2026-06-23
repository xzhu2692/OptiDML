#' Write renv helper
#'
#' @param file Output R script.
#'
#' @return File path.
#' @export

write_renv_helper <- function(file = "init_renv.R"){

    txt <- paste0(
        "if(!requireNamespace('renv', quietly = TRUE)) install.packages('renv')\n",
        "renv::init(bare = TRUE)\n",
        "renv::snapshot()\n"
    )

    writeLines(txt, file)

    file
}
