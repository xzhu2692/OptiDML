#' Generate supplementary tables and figures
#'
#' @param results List of analysis results from pipeline (contains comparison and sensitivity).
#' @param dir Directory to save supplementary files.
#' @return Invisibly NULL, writes CSV files to disk.
#' @export
#' @importFrom utils write.csv
generate_supplement <- function(
    results,
    dir = "Supplement"
) {
    dir.create(dir, showWarnings = FALSE)

    write.csv(
        results$comparison,
        file.path(dir, "MR_comparison.csv"),
        row.names = FALSE
    )

    if (!is.null(results$sensitivity$leave_one_out)) {
        write.csv(
            results$sensitivity$leave_one_out,
            file.path(dir, "leave_one_out.csv"),
            row.names = FALSE
        )
    }
}
