#' Radial outlier detection
#'
#' @param radial_data Output from radial_transform().
#' @param z_threshold Z threshold.
#'
#' @return Data frame.
#' @export

radial_outlier_detection <- function(
    radial_data,
    z_threshold = 3
){

    fit <- stats::lm(
        by ~ bx,
        data = radial_data
    )

    z <- stats::rstandard(
        fit
    )

    data.frame(
        SNP = radial_data$SNP,
        Z = z,
        Outlier = abs(z) > z_threshold
    )
}
