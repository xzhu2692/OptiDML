#' Create DML feature matrix from harmonised GWAS data
#'
#' Computes instrument-strength and allele-frequency features used as
#' covariates in the Double Machine Learning nuisance models. These features
#' partial out heterogeneity in instrument quality (F-statistic, SE, AF)
#' from both the exposure and outcome residuals.
#'
#' @section Features added:
#' \describe{
#'   \item{z_exposure}{Z-score: \eqn{z = \hat\beta_X / SE_X}.}
#'   \item{F_statistic}{Instrument strength: \eqn{F \approx z^2}.}
#'   \item{abs_beta_exposure}{Absolute effect size \eqn{|\hat\beta_X|}.}
#'   \item{logF}{\eqn{\log(F + 1)} (log-transforms the skewed F distribution).}
#' }
#' If \code{F_statistic} or \code{z_exposure} already exist in \code{data}
#' (e.g., from \code{\link{filter_iv}}), they are recomputed to ensure
#' consistency with the current \code{beta.exposure} and \code{se.exposure}
#' columns (which may have changed during harmonisation).
#'
#' @param data A harmonised \code{data.frame} from \code{\link{harmonise_gwas}},
#'   containing at minimum \code{beta.exposure} and \code{se.exposure}.
#'
#' @return The input \code{data.frame} with four additional (or updated) columns:
#'   \code{z_exposure}, \code{F_statistic}, \code{abs_beta_exposure}, \code{logF}.
#'
#' @seealso \code{\link{filter_iv}}, \code{\link{run_dml}}
#'
#' @examples
#' \dontrun{
#'   merged   <- harmonise_gwas(exp_iv, out_dat)
#'   feat_dat <- create_features(merged)
#'   names(feat_dat)  # includes z_exposure, F_statistic, ...
#' }
#'
#' @export
create_features <- function(data) {

  required <- c("beta.exposure", "se.exposure")
  miss <- setdiff(required, names(data))
  if (length(miss))
    stop("create_features: missing required columns: ",
         paste(miss, collapse = ", "))

  # Z-score: beta / SE
  # F-statistic: z² (Wald approximation; always >= 0)
  data$z_exposure        <- data$beta.exposure / data$se.exposure
  data$F_statistic       <- data$z_exposure^2
  data$abs_beta_exposure <- abs(data$beta.exposure)

  # log(F + 1) compresses the heavy right-tail of the F distribution;
  # "+1" ensures log is finite when F = 0 (degenerate case)
  data$logF              <- log(data$F_statistic + 1)

  data
}
