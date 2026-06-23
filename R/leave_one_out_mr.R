#' Leave-one-out MR
#'
#' @param data Harmonised data.
#'
#' @return Data frame.
#' @export

leave_one_out_mr <- function(data){

    res <- lapply(
        seq_len(nrow(data)),
        function(i){

            tmp <- data[-i, ]

            beta <- tmp$beta.outcome /
                tmp$beta.exposure

            est <- mean(
                beta,
                na.rm = TRUE
            )

            data.frame(
                Removed = data$SNP[i],
                Estimate = est
            )
        }
    )

    do.call(
        rbind,
        res
    )
}
