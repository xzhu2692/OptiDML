# ══════════════════════════════════════════════════════════════
#  MR Estimators — IVW, Weighted Median, MR-Egger, Mode
# ══════════════════════════════════════════════════════════════

# ── Internal helper ───────────────────────────────────────────

#' Build a standardised MR result list (internal)
#'
#' @param method Character. Estimator name.
#' @param est    Numeric. Point estimate.
#' @param se     Numeric. Standard error.
#' @param n      Integer. Number of instruments used.
#' @return Named list with fields: method, estimate, se, p, ci_lower, ci_upper, n.
#' @keywords internal
.make_mr_result <- function(method, est, se, n) {
  list(
    method   = method,
    estimate = est,
    se       = se,
    p        = 2 * stats::pnorm(-abs(est / se)),
    ci_lower = est - 1.96 * se,
    ci_upper = est + 1.96 * se,
    n        = n
  )
}

# ── IVW ───────────────────────────────────────────────────────

#' Inverse-Variance Weighted (IVW) MR
#'
#' Computes the IVW causal estimate using ratio estimates weighted by
#' the inverse variance of the outcome GWAS effect sizes.
#' Assumes no directional pleiotropy (all instruments are valid).
#'
#' @param data A harmonised GWAS \code{data.frame} with columns:
#'   \code{beta.exposure}, \code{beta.outcome}, \code{se.outcome}.
#'
#' @return
#' A named list containing:
#' \itemize{
#'   \item method
#'   \item estimate
#'   \item se
#'   \item p
#'   \item ci_lower
#'   \item ci_upper
#'   \item n
#' }
#'
#' @references
#' Burgess S, Butterworth A, Thompson SG (2013). Mendelian randomization analysis
#' with multiple genetic variants using summarized data.
#' \emph{Genetic Epidemiology}, 37(7), 658-665.
#'
#' @examples
#' \dontrun{
#'   mg  <- harmonise_gwas(exp_dat, out_dat)
#'   res <- mr_ivw(mg)
#'   res$estimate
#' }
#'
#' @export
mr_ivw <- function(data) {
  BX <- data$beta.exposure
  BY <- data$beta.outcome
  sY <- data$se.outcome

  W   <- BX^2 / sY^2
  est <- sum(W * (BY / BX)) / sum(W)
  se  <- sqrt(1 / sum(W))

  .make_mr_result("IVW", est, se, nrow(data))
}

# ── Weighted Median ────────────────────────────────────────────

#' Weighted Median MR
#'
#' Estimates the causal effect as the weighted median of ratio estimates.
#' Robust when up to 50\% of the instruments are invalid.
#' Standard error is computed via the weighted bootstrap.
#'
#' @param data   A harmonised GWAS \code{data.frame} with columns:
#'   \code{beta.exposure}, \code{beta.outcome}, \code{se.outcome}.
#' @param n_boot Integer. Number of bootstrap replicates for SE estimation.
#'   Default \code{1000}.
#'
#' @return A named list (same structure as \code{\link{mr_ivw}}).
#'
#' @references
#' Bowden J, et al. (2016). Consistent estimation in Mendelian randomization
#' with some invalid instruments using a weighted median estimator.
#' \emph{Genetic Epidemiology}, 40(4), 304–314.
#'
#' @examples
#' \dontrun{
#'   res <- mr_weighted_median(mg, n_boot = 1000)
#' }
#'
#' @export
mr_weighted_median <- function(data, n_boot = 1000) {
  BX    <- data$beta.exposure
  BY    <- data$beta.outcome
  sY    <- data$se.outcome
  ratio <- BY / BX
  W_n   <- BX^2 / sY^2
  W_n   <- W_n / sum(W_n)

  est <- .wm_core(ratio, W_n)
  se  <- stats::sd(replicate(n_boot, {
    idx <- sample(length(ratio), replace = TRUE)
    w   <- W_n[idx];  w <- w / sum(w)
    .wm_core(ratio[idx], w)
  }))

  .make_mr_result("Weighted Median", est, se, nrow(data))
}

#' Weighted median point estimate (internal)
#' @keywords internal
.wm_core <- function(x, w) {
  ord  <- order(x)
  cumw <- cumsum(w[ord])
  x[ord][which(cumw >= 0.5)[1]]
}

# ── MR-Egger ──────────────────────────────────────────────────

#' MR-Egger Regression
#'
#' Fits a weighted linear regression of \eqn{\hat\beta_Y} on
#' \eqn{|\hat\beta_X|} (after re-orienting all alleles to positive exposure
#' effects). The slope is the causal estimate; the intercept tests for
#' directional pleiotropy (InSIDE assumption required).
#'
#' @param data A harmonised GWAS \code{data.frame}.
#'
#' @return
#' A named list containing
#' the causal estimate and Egger intercept statistics.
#'
#' @references
#' Bowden J, Davey Smith G, Burgess S (2015). Mendelian randomization with
#' invalid instruments: effect estimation and bias detection through Egger
#' regression. \emph{International Journal of Epidemiology}, 44(2), 512–525.
#'
#' @examples
#' \dontrun{
#'   res <- mr_egger(mg)
#'   res$intercept_p   # test for directional pleiotropy
#' }
#'
#' @export
mr_egger <- function(data) {
  sign0 <- sign(data$beta.exposure)
  BX    <- data$beta.exposure * sign0
  BY    <- data$beta.outcome  * sign0
  W     <- 1 / data$se.outcome^2

  mod <- lm(BY ~ BX, weights = W)
  s   <- summary(mod)$coefficients

  res                 <- .make_mr_result("MR-Egger", s[2, 1], s[2, 2], nrow(data))
  res$intercept       <- s[1, 1]
  res$intercept_se    <- s[1, 2]
  res$intercept_p     <- s[1, 4]
  res$pleiotropy_flag <- s[1, 4] < 0.05
  res
}

# ── Mode-based ─────────────────────────────────────────────────

#' Simple Mode MR
#'
#' Estimates the causal effect as the most common (modal) ratio estimate,
#' under the assumption that the largest cluster of instruments shares the
#' same causal mechanism. Unweighted version.
#'
#' @param data   A harmonised GWAS \code{data.frame}.
#' @param phi    Numeric. Bandwidth scalar for kernel density estimation.
#'   Default \code{1}.
#' @param n_boot Integer. Bootstrap replicates for SE. Default \code{200}.
#'
#' @return A named list (same structure as \code{\link{mr_ivw}}).
#'
#' @references
#' Hartwig FP, Davey Smith G, Bowden J (2017). Robust inference in summary
#' data Mendelian randomization via the zero modal pleiotropy assumption.
#' \emph{International Journal of Epidemiology}, 46(6), 1985–1998.
#'
#' @examples
#' \dontrun{
#'   res <- mr_simple_mode(mg)
#' }
#'
#' @export
mr_simple_mode <- function(data, phi = 1, n_boot = 200) {
  .mode_est(
    data$beta.outcome / data$beta.exposure,
    rep(1, nrow(data)), phi, n_boot, "Simple Mode"
  )
}

#' Weighted Mode MR
#'
#' Estimates the causal effect as the weighted modal ratio, with instruments
#' weighted by their contribution to the first-stage F-statistic.
#'
#' @inheritParams mr_simple_mode
#'
#' @return A named list (same structure as \code{\link{mr_ivw}}).
#'
#' @references
#' Hartwig FP, Davey Smith G, Bowden J (2017). Robust inference in summary
#' data Mendelian randomization via the zero modal pleiotropy assumption.
#' \emph{International Journal of Epidemiology}, 46(6), 1985–1998.
#'
#' @examples
#' \dontrun{
#'   res <- mr_weighted_mode(mg)
#' }
#'
#' @export
mr_weighted_mode <- function(data, phi = 1, n_boot = 200) {
  W <- (data$beta.exposure / data$se.outcome)^2
  .mode_est(
    data$beta.outcome / data$beta.exposure,
    W, phi, n_boot, "Weighted Mode"
  )
}

#' Kernel mode estimator (internal)
#' @keywords internal
.mode_est <- function(ratio, W, phi, n_boot, label) {
  est <- .kernel_mode(ratio, W, phi)
  se  <- stats::sd(replicate(n_boot, {
    idx <- sample(length(ratio), replace = TRUE)
    .kernel_mode(ratio[idx], W[idx], phi)
  }))
  .make_mr_result(label, est, se, length(ratio))
}

#' @keywords internal
.kernel_mode <- function(x, w, phi) {
  w  <- w / sum(w)
  bw <- phi * stats::density(x, weights = w)$bw
  d  <- stats::density(x, weights = w, bw = bw)
  d$x[which.max(d$y)]
}

# ── Run All ────────────────────────────────────────────────────

#' Run all MR estimators and return a tidy summary table
#'
#' Convenience wrapper that runs IVW, Weighted Median, MR-Egger, Simple Mode,
#' and Weighted Mode in one call and returns a combined \code{data.frame}
#' suitable for forest plots and method-comparison tables.
#'
#' @param data         A harmonised GWAS \code{data.frame}.
#' @param include_mode Logical. Include mode-based estimators? Default \code{TRUE}.
#'
#' @return A \code{data.frame} with columns:
#'   \code{method}, \code{estimate}, \code{se}, \code{p},
#'   \code{ci_lower}, \code{ci_upper}, \code{n}.
#'
#' @seealso \code{\link{mr_ivw}}, \code{\link{mr_egger}},
#'   \code{\link{mr_weighted_median}}, \code{\link{forest_plot}}
#'
#' @examples
#' \dontrun{
#'   tbl <- run_all_mr(mg)
#'   print(tbl)
#' }
#'
#' @export
run_all_mr <- function(data, include_mode = TRUE) {
  methods <- list(
    mr_ivw(data),
    mr_weighted_median(data),
    mr_egger(data)
  )
  if (include_mode) {
    methods <- c(methods, list(mr_simple_mode(data), mr_weighted_mode(data)))
  }

  do.call(rbind, lapply(methods, function(m) {
    data.frame(
      method   = m$method,
      estimate = m$estimate,
      se       = m$se,
      p        = m$p,
      ci_lower = m$ci_lower,
      ci_upper = m$ci_upper,
      n        = m$n,
      stringsAsFactors = FALSE
    )
  }))
}
