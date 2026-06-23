#' Safe p-value adjustment
#'
#' @param p Numeric p-values.
#'
#' @return Adjusted p-values.
#' @keywords internal

.adjust_fdr <- function(p){

    stats::p.adjust(
        p,
        method = "BH"
    )
}

#' Safe scaling
#'
#' @param x Numeric vector.
#'
#' @return Scaled vector.
#' @keywords internal

.safe_scale <- function(x){

    if(stats::sd(x, na.rm = TRUE) == 0){
        return(rep(0, length(x)))
    }

    as.numeric(scale(x))
}
