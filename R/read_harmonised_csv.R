#' Read harmonised CSV
#'
#' @param file CSV file path.
#'
#' @return Harmonised data frame.
#' @export

read_harmonised_csv <- function(file){

    dat <- utils::read.csv(
        file,
        stringsAsFactors = FALSE
    )

    dat <- standardize_columns(dat)

    validate_input(dat)

    dat
}
