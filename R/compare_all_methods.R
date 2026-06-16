# R/compare_all_methods.R

#' Compare all MR and DML methods
#'
#' @param data Harmonised GWAS data
#'
#' @return Data frame of causal estimates
#' @export

compare_all_methods <- function(data){

  ivw <- mr_ivw(data)

  wm <- mr_weighted_median(data)

  egger <- mr_egger(data)

  sm <- mr_simple_mode(data)

  wmode <- mr_weighted_mode(data)

  dml <- run_dml(data)

  res <- data.frame(
    Method = c(
      "IVW",
      "Weighted Median",
      "MR-Egger",
      "Simple Mode",
      "Weighted Mode",
      "OptiDML"
    ),

    Estimate = c(
      ivw$estimate,
      wm$estimate,
      egger$estimate,
      sm$estimate,
      wmode$estimate,
      dml$estimate
    ),

    SE = c(
      ivw$se,
      wm$se,
      egger$se,
      sm$se,
      wmode$se,
      dml$se
    )
  )

  res$Lower <- res$Estimate - 1.96*res$SE
  res$Upper <- res$Estimate + 1.96*res$SE

  res
}
