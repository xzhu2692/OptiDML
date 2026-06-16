#' Leave-one-out MR
#'
#' Remove one SNP at a time and rerun IVW
#'
#' @param data Harmonised data
#'
#' @return Data frame
#'
#' @export

mr_leave_one_out <- function(data){

n <- nrow(data)

res <- vector(
"list",
n
)

for(i in 1:n){

tmp <- data[-i,]

fit <- mr_ivw(tmp)

res[[i]] <- data.frame(

Removed=data$SNP[i],
Estimate=fit$estimate,
SE=fit$se

)

}

do.call(
rbind,
res
)

}
