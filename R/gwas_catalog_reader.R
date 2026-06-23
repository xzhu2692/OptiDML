#' GWAS Catalog table reader
#'
#' @param file Local GWAS Catalog-style CSV file.
#'
#' @return Data frame.
#' @export

gwas_catalog_reader <- function(file){

    x <- utils::read.csv(
        file,
        stringsAsFactors = FALSE
    )

    required <- c(
        "SNPS",
        "P.VALUE"
    )

    missing <- setdiff(
        required,
        names(x)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "GWAS Catalog file missing columns:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    x
}
