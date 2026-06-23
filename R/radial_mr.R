#' Radial MR
#'
#' Detect influential instruments
#'
#' @param data Harmonised data
#'
#' @return data.frame
#' @export

radial_mr <- function(data){

w <- 1/(data$se.outcome^2)

bx <- sqrt(w)*
data$beta.exposure

by <- sqrt(w)*
data$beta.outcome

data.frame(

SNP=data$SNP,

bx=bx,

by=by

)

}
