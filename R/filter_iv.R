#' Filter instrumental variables (IVs)
#'
#' Applies genome-wide significance, instrument strength, and optional
#' allele-frequency filters to a GWAS dataset returned by
#' \code{\link{read_gwas_vcf}}, prior to harmonisation and MR analysis.
#'
#' @param data        A \code{data.frame} from \code{\link{read_gwas_vcf}}
#'   with columns \code{pval.exposure}, \code{beta.exposure},
#'   \code{se.exposure}, and optionally \code{af.exposure}.
#' @param p_threshold Numeric. Maximum p-value for instrument selection.
#'   Default \code{5e-8} (genome-wide significance). Use \code{1e-5} for
#'   less stringent selection.
#' @param F_threshold Numeric. Minimum F-statistic threshold for instrument
#'   strength. Instruments with \eqn{F < 10} are considered weak.
#'   Default \code{10}.
#' @param min_af      Numeric. Minimum allele frequency. SNPs with
#'   \code{af.exposure < min_af} are removed. Default \code{0.01} (1\%).
#'   Set to \code{0} to disable.
#' @param max_af      Numeric. Maximum allele frequency. Default \code{0.99}.
#'   Set to \code{1} to disable.
#'
#' @return A filtered \code{data.frame} with additional columns:
#'   \describe{
#'     \item{z_exposure}{Z-score: \eqn{\hat\beta / SE}.}
#'     \item{F_statistic}{Instrument F-statistic: \eqn{z^2}.}
#'     \item{abs_beta_exposure}{Absolute value of \code{beta.exposure}.}
#'     \item{logF}{\eqn{\log(F + 1)}, used as a DML feature.}
#'   }
#'
#' @details
#' The F-statistic is approximated as the squared Z-score from the
#' exposure GWAS (\eqn{F \approx z^2 = (\hat\beta / SE)^2}), which is
#' standard practice for summary-data MR. The exact F-statistic from
#' individual-level data is unavailable in summary-data settings.
#'
#' @references
#' Burgess S, Thompson SG (2011). Avoiding bias from weak instruments in
#' Mendelian randomization studies.
#' \emph{International Journal of Epidemiology}, 40(3), 755-764.
#'
#' @seealso \code{\link{read_gwas_vcf}}, \code{\link{harmonise_gwas}}
#'
#' @examples
#' \dontrun{
#'   exp_dat <- read_gwas_vcf("ubm-a-848.vcf.gz")
#'
#'   # Standard genome-wide filter
#'   exp_iv  <- filter_iv(exp_dat)
#'
#'   # Relaxed p threshold for rare disease
#'   exp_iv  <- filter_iv(exp_dat, p_threshold = 1e-5, F_threshold = 20)
#' }
#'
#' @export
filter_iv <- function(data,
                      p_threshold = 5e-8,
                      F_threshold = 10,
                      min_af      = 0.01,
                      max_af      = 0.99) {

  #0. Input validation
  required <- c("beta.exposure", "se.exposure", "pval.exposure")
  missing_cols <- setdiff(required, names(data))
  if (length(missing_cols) > 0L)
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))

  n_in <- nrow(data)

  #1. Compute instrument-strength features
  #   Z-score:     z = beta / SE
  #   F-statistic: F ~ z^2 (Wald approximation for summary data)
  data$z_exposure        <- data$beta.exposure / data$se.exposure
  data$F_statistic       <- data$z_exposure^2
  data$abs_beta_exposure <- abs(data$beta.exposure)
  data$logF              <- log(data$F_statistic + 1)

  #2. p-value filter
  keep_p <- !is.na(data$pval.exposure) & data$pval.exposure <= p_threshold

  #3. F-statistic filter
  keep_F <- !is.na(data$F_statistic) & data$F_statistic >= F_threshold

  #4. Allele-frequency filter
  if ("af.exposure" %in% names(data) && (min_af > 0 || max_af < 1)) {
    keep_af <- !is.na(data$af.exposure) &
               data$af.exposure >= min_af &
               data$af.exposure <= max_af
  } else {
    keep_af <- rep(TRUE, nrow(data))
  }

  #5. Apply combined mask
  keep   <- keep_p & keep_F & keep_af
  result <- data[keep, ]
  rownames(result) <- NULL

  #6. Report
  message(sprintf(
    paste0("filter_iv: %d -> %d instruments\n",
           "  p <= %.2e : %d removed\n",
           "  F < %-5g : %d removed\n",
           "  AF [%.2f, %.2f] : %d removed"),
    n_in, nrow(result),
    p_threshold, sum(!keep_p),
    F_threshold, sum(keep_p & !keep_F),
    min_af, max_af, sum(keep_p & keep_F & !keep_af)
  ))

  if (nrow(result) < 3L)
    warning("Fewer than 3 instruments remain after filtering. MR estimates ",
            "will be unreliable. Consider relaxing p_threshold or F_threshold.")

  result
}
