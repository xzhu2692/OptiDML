#' Outlier summary
#'
#' @param data Harmonised data.
#'
#' @return List.
#' @export

outlier_summary <- function(data){

    radial <- radial_transform(
        data
    )

    outliers <- radial_outlier_detection(
        radial
    )

    influence <- rank_influential_snps(
        data
    )

    list(
        radial = outliers,
        influence = influence
    )
}
