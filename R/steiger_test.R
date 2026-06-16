#' Steiger Directionality Test
#'
#' Test whether instruments explain more variance in
#' exposure than outcome.
#'
#' @param data Harmonised GWAS dataset.
#'
#' @return List of Steiger results.
#'
#' @export

steiger_test <- function(data){

  if(!all(c(
    "beta.exposure",
    "beta.outcome",
    "eaf.exposure"
  ) %in% names(data))){
    stop("Required columns missing")
  }

  r2_exp <-
    2 *
    data$eaf.exposure *
    (1 - data$eaf.exposure) *
    data$beta.exposure^2

  r2_out <-
    2 *
    data$eaf.exposure *
    (1 - data$eaf.exposure) *
    data$beta.outcome^2

  list(
    r2_exposure=sum(r2_exp, na.rm=TRUE),
    r2_outcome=sum(r2_out, na.rm=TRUE),
    direction=
      ifelse(
        sum(r2_exp) > sum(r2_out),
        "Exposure -> Outcome",
        "Outcome -> Exposure"
      )
  )
}
