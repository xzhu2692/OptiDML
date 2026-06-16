#' Harmonise exposure and outcome GWAS summary data
#'
#' Merges exposure and outcome datasets on shared SNP IDs, then aligns
#' alleles so that the same physical allele serves as the effect allele in
#' both datasets. The function handles four cases:
#'
#' \enumerate{
#'   \item \strong{Same strand, same coding} (exp ALT = out ALT): no action.
#'   \item \strong{Same strand, swapped coding} (exp ALT = out REF): flip
#'     outcome beta and allele frequency.
#'   \item \strong{Opposite strand, same coding} (exp ALT = complement of
#'     out ALT): no action (equivalent to case 1 after strand flip).
#'   \item \strong{Opposite strand, swapped coding} (exp ALT = complement
#'     of out REF): flip outcome (equivalent to case 2 after strand flip).
#'   \item \strong{Palindromic SNPs} (A/T or C/G): allele assignment is
#'     ambiguous; resolved via allele-frequency check or excluded.
#'   \item \strong{Incompatible alleles}: excluded.
#' }
#'
#' @param exp_dat            A \code{data.frame} from \code{\link{filter_iv}}
#'   (exposure instruments, with \code{effect_allele}, \code{other_allele},
#'   \code{beta.exposure}, \code{se.exposure}, \code{pval.exposure},
#'   \code{af.exposure}).
#' @param out_dat            A \code{data.frame} from \code{\link{read_gwas_vcf}}
#'   (outcome dataset; same column structure as exposure).
#' @param palindrome_action  Character. How to handle palindromic SNPs:
#'   \code{"af"} (resolve by allele frequency, exclude if AF is near 0.5),
#'   or \code{"exclude"} (always exclude). Default \code{"af"}.
#' @param palindrome_af_tol  Numeric. If \code{palindrome_action = "af"},
#'   SNPs with allele frequency within \code{palindrome_af_tol} of 0.5 are
#'   excluded. Default \code{0.08} (i.e., exclude if \eqn{|AF - 0.5| < 0.08}).
#'
#' @return A \code{data.frame} with one row per harmonised instrument and
#'   all exposure columns (\code{beta.exposure}, etc.) plus outcome columns:
#'   \describe{
#'     \item{beta.outcome}{Harmonised outcome effect size.}
#'     \item{se.outcome}{Outcome standard error.}
#'     \item{pval.outcome}{Outcome p-value.}
#'     \item{lp.outcome}{\eqn{-\log_{10}(p)} for outcome.}
#'     \item{af.outcome}{Outcome allele frequency (harmonised).}
#'     \item{samplesize.outcome}{Outcome sample size (\code{NA} if absent).}
#'     \item{action}{Integer code: 1 = kept as-is, 2 = beta flipped,
#'       3 = palindromic-AF resolved, -1 = excluded.}
#'   }
#'
#' @references
#' Hartley AE, et al. (2018). Results from the UK Biobank GWAS of
#' common traits. \emph{Genome Biology}.
#'
#' Hemani G, et al. (2018). The MR-Base platform supports systematic
#' causal inference across the human phenome.
#' \emph{eLife}, 7, e34408.
#'
#' @seealso \code{\link{read_gwas_vcf}}, \code{\link{filter_iv}},
#'   \code{\link{run_dml}}
#'
#' @examples
#' \dontrun{
#'   exp_iv  <- filter_iv(read_gwas_vcf("ubm-a-848.vcf.gz"))
#'   out_dat <- read_gwas_vcf("UKB-b-4564.vcf.gz")
#'   merged  <- harmonise_gwas(exp_iv, out_dat)
#'   nrow(merged)  # instruments retained
#' }
#'
#' @export
harmonise_gwas <- function(exp_dat,
                            out_dat,
                            palindrome_action = "af",
                            palindrome_af_tol = 0.08) {

  # ── 0. Validate ───────────────────────────────────────────────
  exp_req <- c("SNP", "effect_allele", "other_allele",
               "beta.exposure", "se.exposure", "pval.exposure")
  out_req <- c("SNP", "effect_allele", "other_allele",
               "beta.exposure", "se.exposure", "pval.exposure")
  .check_cols <- function(d, req, nm) {
    miss <- setdiff(req, names(d))
    if (length(miss)) stop(nm, " missing columns: ", paste(miss, collapse=", "))
  }
  .check_cols(exp_dat, exp_req, "exp_dat")
  .check_cols(out_dat, out_req, "out_dat")

  if (!palindrome_action %in% c("af", "exclude"))
    stop("`palindrome_action` must be 'af' or 'exclude'")

  # ── 1. Rename outcome columns before merge ────────────────────
  # out_dat uses "beta.exposure" naming from read_gwas_vcf;
  # rename to ".outcome" suffix so merge creates unambiguous columns.
  out_renamed <- out_dat
  rename_map <- c(
    beta.exposure       = "beta.outcome",
    se.exposure         = "se.outcome",
    pval.exposure       = "pval.outcome",
    lp.exposure         = "lp.outcome",
    af.exposure         = "af.outcome",
    samplesize.exposure = "samplesize.outcome",
    effect_allele       = "effect_allele.out",
    other_allele        = "other_allele.out",
    CHR                 = "CHR.out",
    POS                 = "POS.out"
  )
  for (old in names(rename_map)) {
    idx <- match(old, names(out_renamed))
    if (!is.na(idx)) names(out_renamed)[idx] <- rename_map[old]
  }

  # ── 2. Inner join on SNP ─────────────────────────────────────
  merged <- merge(exp_dat, out_renamed, by = "SNP", sort = FALSE)
  if (nrow(merged) == 0L)
    stop("No SNPs in common between exposure and outcome datasets. ",
         "Check that both files use the same variant ID convention (rsID).")

  message(sprintf("Matched %d SNPs across datasets", nrow(merged)))

  # ── 3. Uppercase all allele columns ──────────────────────────
  merged$effect_allele     <- toupper(merged$effect_allele)
  merged$other_allele      <- toupper(merged$other_allele)
  merged$effect_allele.out <- toupper(merged$effect_allele.out)
  merged$other_allele.out  <- toupper(merged$other_allele.out)

  ea_exp <- merged$effect_allele      # exposure ALT
  oa_exp <- merged$other_allele       # exposure REF
  ea_out <- merged$effect_allele.out  # outcome ALT
  oa_out <- merged$other_allele.out   # outcome REF

  # ── 4. Determine action for each SNP ─────────────────────────
  #
  # Complement arrays (for opposite-strand comparisons)
  ea_exp_c <- .complement_alleles(ea_exp)
  oa_exp_c <- .complement_alleles(oa_exp)

  # Case 1: same strand, same coding → action = 1 (no flip)
  case1 <- ea_exp == ea_out & oa_exp == oa_out

  # Case 2: same strand, swapped coding → action = 2 (flip outcome)
  case2 <- ea_exp == oa_out & oa_exp == ea_out

  # Case 3: opposite strand, same coding → action = 1 (no flip)
  case3 <- ea_exp_c == ea_out & oa_exp_c == oa_out

  # Case 4: opposite strand, swapped coding → action = 2 (flip outcome)
  case4 <- ea_exp_c == oa_out & oa_exp_c == ea_out

  # Palindromic SNPs
  is_pal <- .is_palindromic(ea_exp, oa_exp)

  # Assign action codes (NA = incompatible)
  action <- rep(NA_integer_, nrow(merged))
  action[case1 | case3]          <- 1L   # keep
  action[case2 | case4]          <- 2L   # flip
  # Palindromic SNPs may overlap case1/case2 — overwrite with special handling
  action[is_pal]                 <- NA_integer_  # re-evaluate below

  # ── 5. Resolve palindromic SNPs ──────────────────────────────
  if (any(is_pal)) {
    n_pal <- sum(is_pal)

    if (palindrome_action == "exclude") {
      message(sprintf("Excluded %d palindromic SNP(s) (palindrome_action='exclude')",
                      n_pal))
      action[is_pal] <- -1L

    } else {
      # "af" mode: use allele-frequency direction to infer strand
      has_af <- "af.outcome" %in% names(merged) &
                "af.exposure" %in% names(merged)

      if (!has_af) {
        warning("Cannot resolve palindromic SNPs via AF (no af.outcome column); ",
                "they will be excluded.")
        action[is_pal] <- -1L

      } else {
        af_exp <- merged$af.exposure
        af_out <- merged$af.outcome
        pal_idx <- which(is_pal)

        for (i in pal_idx) {
          # Exclude if near-0.5 AF in either dataset (indeterminate)
          if (is.na(af_exp[i]) || is.na(af_out[i]) ||
              abs(af_exp[i] - 0.5) < palindrome_af_tol ||
              abs(af_out[i] - 0.5) < palindrome_af_tol) {
            action[i] <- -1L
            next
          }
          # Both ALT AFs on the same side of 0.5 → same strand → no flip
          if ((af_exp[i] > 0.5) == (af_out[i] > 0.5)) {
            action[i] <- 1L
          } else {
            action[i] <- 2L   # AFs on opposite sides → swap
          }
        }
        n_pal_excl <- sum(action[is_pal] == -1L, na.rm = TRUE)
        n_pal_kept <- n_pal - n_pal_excl
        message(sprintf("Palindromic SNPs: %d resolved by AF, %d excluded",
                        n_pal_kept, n_pal_excl))
      }
    }
  }

  # Any remaining NA = incompatible alleles → exclude
  action[is.na(action)] <- -1L
  n_incomp <- sum(action == -1L)
  if (n_incomp > 0L)
    message(sprintf("Excluded %d incompatible SNP(s) (alleles not reconcilable)",
                    n_incomp))

  # ── 6. Apply flips (action == 2) ─────────────────────────────
  flip <- action == 2L
  if (any(flip)) {
    merged$beta.outcome[flip]  <- -merged$beta.outcome[flip]
    # Flip outcome AF: if outcome was coded on opposite strand, 1 − AF
    if ("af.outcome" %in% names(merged))
      merged$af.outcome[flip] <- 1 - merged$af.outcome[flip]
    # Swap outcome effect/other allele labels for bookkeeping
    tmp                              <- merged$effect_allele.out[flip]
    merged$effect_allele.out[flip]   <- merged$other_allele.out[flip]
    merged$other_allele.out[flip]    <- tmp
    message(sprintf("Flipped %d SNP(s) to align effect alleles", sum(flip)))
  }

  # ── 7. Keep only compatible SNPs ─────────────────────────────
  merged$action <- action
  result        <- merged[action %in% c(1L, 2L, 3L), ]
  rownames(result) <- NULL

  message(sprintf(
    "harmonise_gwas: %d instruments retained (of %d matched)",
    nrow(result), nrow(merged)
  ))

  result
}
