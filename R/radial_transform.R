#' Radial MR transformation
#'
#' @param data Harmonised data.
#'
#' @return Data frame.
#' @export

radial_transform <- function(data){

    required <- c(
        "beta.exposure",
        "beta.outcome",
        "se.outcome"
    )

    if(!all(required %in% names(data))){
        stop(
            "Missing required columns.",
            call. = FALSE
        )
    }

    data.frame(
        SNP = data$SNP,
        bx = data$beta.exposure /
            data$se.outcome,
        by = data$beta.outcome /
            data$se.outcome
    )
}
