#' Validate harmonised GWAS input
#'
#' @param data Input data.
#'
#' @return TRUE invisibly.
#' @export

validate_input <- function(data){

    required <- c(
        "beta.exposure",
        "beta.outcome",
        "se.exposure",
        "af.exposure"
    )

    missing <- setdiff(
        required,
        names(data)
    )

    if(length(missing) > 0){
        stop(
            paste(
                "Missing required columns:",
                paste(missing, collapse = ", ")
            ),
            call. = FALSE
        )
    }

    if(nrow(data) < 5){
        stop(
            "At least 5 instruments are required.",
            call. = FALSE
        )
    }

    if(any(!is.finite(data$beta.exposure))){
        stop(
            "beta.exposure contains non-finite values.",
            call. = FALSE
        )
    }

    invisible(TRUE)
}
