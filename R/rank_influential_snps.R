#' Rank influential SNPs
#'
#' @param data Harmonised data.
#'
#' @return Data frame.
#' @export

rank_influential_snps <- function(data){

    fit <- stats::lm(
        beta.outcome ~ beta.exposure,
        data = data
    )

    infl <- stats::cooks.distance(
        fit
    )

    res <- data.frame(
        SNP = data$SNP,
        CookD = infl
    )

    res[
        order(
            -res$CookD
        ),
    ]
}
