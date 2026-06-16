# ══════════════════════════════════════════════════════════════
#  Read a GWAS-VCF file and return a harmonisation-ready data.frame
# ══════════════════════════════════════════════════════════════

#' Read a GWAS-VCF file
#'
#' Parses a GWAS-VCF file (plain or gzip-compressed) following the
#' GWAS-VCF specification (Lyon et al. 2021). The FORMAT field encodes
#' summary statistics as colon-separated keys (\code{ES:SE:LP:AF:ID});
#' the corresponding SAMPLE field holds the values. The p-value is
#' recovered from the \code{LP} field as \eqn{p = 10^{-LP}}.
#'
#' @section Column layout (tab-delimited):
#' \preformatted{
#' Col  Field    Example             Notes
#'  1   CHROM    1                   Chromosome; "chr" prefix stripped
#'  2   POS      54676               Base-pair position (GRCh37/38)
#'  3   ID       rs2462492           Variant rsID
#'  4   REF      C                   Reference allele
#'  5   ALT      T                   Alternate allele = EFFECT allele
#'  6   QUAL     .                   Quality (usually "." in GWAS)
#'  7   FILTER   PASS                Variant filter status
#'  8   INFO     AF=0.399665         Semicolon key=value pairs
#'  9   FORMAT   ES:SE:LP:AF:ID      Colon-separated key names
#' 10   SAMPLE   -0.0022:0.0261:...  Values matching FORMAT order
#' }
#'
#' FORMAT key definitions:
#' \describe{
#'   \item{ES}{Effect size (beta) for the ALT allele.}
#'   \item{SE}{Standard error of ES; must be > 0.}
#'   \item{LP}{\eqn{-\log_{10}(p\text{-value})}; converted via \eqn{p = 10^{-LP}}.}
#'   \item{AF}{Allele frequency of ALT allele.}
#'   \item{ID}{Variant identifier (may equal VCF column 3).}
#'   \item{SS}{Sample size (optional).}
#' }
#'
#' @param file        Character. Path to a \code{.vcf} or \code{.vcf.gz} file.
#' @param filter_pass Logical. Retain only variants where \code{FILTER} is
#'   \code{"PASS"} or \code{"."}. Default \code{TRUE}.
#' @param min_lp      Numeric. Minimum LP (\eqn{-\log_{10}p}) to keep.
#'   Use \code{0} to keep all variants. Default \code{0}.
#'
#' @return A \code{data.frame} with one row per variant, columns:
#'   \describe{
#'     \item{SNP}{Variant ID (from SAMPLE \code{ID} field, falling back to VCF column 3).}
#'     \item{CHR}{Chromosome (standardised, no "chr" prefix).}
#'     \item{POS}{Integer base-pair position.}
#'     \item{effect_allele}{ALT allele (effect allele in GWAS-VCF).}
#'     \item{other_allele}{REF allele.}
#'     \item{beta.exposure}{Effect size (ES field).}
#'     \item{se.exposure}{Standard error (SE field).}
#'     \item{pval.exposure}{\eqn{p}-value (\eqn{10^{-LP}}).}
#'     \item{lp.exposure}{\eqn{-\log_{10}(p)} (LP field, retained for precision).}
#'     \item{af.exposure}{ALT allele frequency (AF field).}
#'     \item{samplesize.exposure}{Sample size (SS field, \code{NA} if absent).}
#'   }
#'   Attributes: \code{sample_name} (study identifier from VCF header).
#'
#' @references
#' Lyon MS, et al. (2021). The variant call format provides efficient and
#' robust storage of GWAS summary statistics.
#' \emph{Genome Biology}, 22, 32.
#'
#' @seealso \code{\link{filter_iv}}, \code{\link{harmonise_gwas}}
#'
#' @examples
#' \dontrun{
#'   exp_dat <- read_gwas_vcf("ubm-a-848.vcf.gz")
#'   out_dat <- read_gwas_vcf("UKB-b-4564.vcf.gz")
#' }
#'
#' @importFrom utils read.table
#' @export
read_gwas_vcf <- function(file, filter_pass = TRUE, min_lp = 0) {
  # ── 1. Open file (plain or gzip) ──────────────────────────────
  if (!file.exists(file)) stop("File not found: ", file)
  con <- if (grepl("\\.gz$", file, ignore.case = TRUE))
    gzcon(file(file, "rb"))
  else
    file(file, "r")
  on.exit(close(con), add = TRUE)

  lines <- readLines(con, warn = FALSE)
  if (length(lines) == 0) stop("File is empty: ", file)

  # ── 2. Partition lines by type ────────────────────────────────
  # Meta-info:  lines starting with "##"
  # Header:     exactly one line starting with "#CHROM"
  # Data:       all remaining non-empty lines
  is_meta   <- startsWith(lines, "##")
  is_header <- startsWith(lines, "#CHROM")
  is_data   <- !is_meta & !is_header & nchar(trimws(lines)) > 0L

  header_lines <- lines[is_header]
  data_lines   <- lines[is_data]

  if (length(header_lines) == 0L)
    stop("No '#CHROM' header line found in: ", file)
  if (length(data_lines) == 0L)
    stop("No data lines found in: ", file)

  # ── 3. Extract sample name from header ───────────────────────
  # Header format:  #CHROM\tPOS\tID\tREF\tALT\tQUAL\tFILTER\tINFO\tFORMAT\t<SAMPLE>
  header_fields <- strsplit(header_lines[1L], "\t", fixed = TRUE)[[1L]]
  sample_name   <- if (length(header_fields) >= 10L)
    trimws(header_fields[10L])
  else
    "SAMPLE"
  message(sprintf("Sample: '%s'  |  raw lines: %d", sample_name,
                  length(data_lines)))

  # ── 4. Split all data lines by tab ───────────────────────────
  # Each valid data line must have >= 10 tab-separated fields
  split_lines <- strsplit(data_lines, "\t", fixed = TRUE)
  n_fields    <- lengths(split_lines)
  valid       <- n_fields >= 10L

  if (any(!valid)) {
    warning(sprintf(
      "%d line(s) skipped: fewer than 10 tab-delimited fields",
      sum(!valid)
    ))
    split_lines <- split_lines[valid]
  }
  n <- length(split_lines)
  if (n == 0L) stop("No valid data lines remain after field-count check")

  # ── 5. Extract fixed VCF columns (vectorised) ─────────────────
  # col 1=CHROM  2=POS  3=ID  4=REF  5=ALT  7=FILTER  8=INFO  9=FORMAT  10=SAMPLE
  .col <- function(i) vapply(split_lines, `[[`, character(1L), i)

  chrom_raw <- .col(1L)
  pos_raw   <- .col(2L)
  vcf_id    <- .col(3L)
  ref       <- toupper(trimws(.col(4L)))
  alt       <- toupper(trimws(.col(5L)))
  filt      <- .col(7L)
  fmt       <- .col(9L)
  samp      <- .col(10L)

  # ── 6. FILTER column: keep PASS and "." ──────────────────────
  if (filter_pass) {
    keep  <- filt %in% c("PASS", ".")
    if (!any(keep)) stop("No PASS variants found; set filter_pass = FALSE to override")
    split_lines <- split_lines[keep]
    chrom_raw <- chrom_raw[keep];  pos_raw <- pos_raw[keep]
    vcf_id    <- vcf_id[keep];     ref     <- ref[keep]
    alt       <- alt[keep];        fmt     <- fmt[keep]
    samp      <- samp[keep]
    n <- length(split_lines)
    message(sprintf("After FILTER=PASS: %d variants", n))
  }

  # ── 7. Parse FORMAT:SAMPLE for each line ─────────────────────
  # FORMAT:  ES:SE:LP:AF:ID   (colon-separated key names)
  # SAMPLE: -0.0022:0.0261:0.0300001:0.399665:rs2462492  (matching values)
  #
  # Regex note: we split on literal ":" (fixed=TRUE), NOT a regex pattern.
  # This avoids misinterpretation of ":" as a zero-width assertion.

  parsed_sv <- mapply(
    .parse_fmt_samp,
    fmt_str  = fmt,
    samp_str = samp,
    SIMPLIFY = FALSE
  )

  # Flag lines where FORMAT and SAMPLE field counts mismatch
  bad_sv <- vapply(parsed_sv, is.null, logical(1L))
  if (any(bad_sv)) {
    warning(sprintf(
      "%d line(s) skipped: FORMAT/SAMPLE field count mismatch", sum(bad_sv)
    ))
    keep2      <- !bad_sv
    parsed_sv  <- parsed_sv[keep2]
    chrom_raw  <- chrom_raw[keep2];  pos_raw <- pos_raw[keep2]
    vcf_id     <- vcf_id[keep2];     ref     <- ref[keep2]
    alt        <- alt[keep2]
    n <- length(parsed_sv)
  }
  if (n == 0L) stop("No valid variants remain after FORMAT/SAMPLE parsing")

  # ── 8. Extract typed fields from parsed FORMAT/SAMPLE ─────────
  # ES  → beta.exposure            (numeric, can be negative)
  # SE  → se.exposure              (numeric, must be > 0)
  # LP  → lp.exposure              (numeric, >= 0)
  #        pval.exposure = 10^(-LP)
  # AF  → af.exposure              (numeric, [0, 1])
  # ID  → SNP (fallback to vcf_id) (character)
  # SS  → samplesize.exposure      (numeric, optional)

  ES <- vapply(parsed_sv, .get_numeric, double(1L), "ES")
  SE <- vapply(parsed_sv, .get_numeric, double(1L), "SE")
  LP <- vapply(parsed_sv, .get_numeric, double(1L), "LP")
  AF <- vapply(parsed_sv, .get_numeric, double(1L), "AF")
  SS <- vapply(parsed_sv, .get_numeric, double(1L), "SS")
  ID_samp <- vapply(parsed_sv, .get_char, character(1L), "ID")

  # p-value: 10^(−LP); guard against LP=Inf → p=0
  pval <- 10^(-LP)
  pval[!is.finite(pval)] <- 0

  # SNP: prefer FORMAT/SAMPLE ID, fallback to VCF column 3
  snp <- ifelse(!is.na(ID_samp), ID_samp, vcf_id)

  # ── 9. Standardise chromosome labels ─────────────────────────
  # Strips "chr"/"Chr" prefix; maps 23→X, 24→Y, 25/26→MT
  chrom <- .std_chr(chrom_raw)
  pos   <- suppressWarnings(as.integer(pos_raw))

  # ── 10. min_lp filter ─────────────────────────────────────────
  if (min_lp > 0) {
    keep_lp <- !is.na(LP) & LP >= min_lp
    message(sprintf("After LP >= %g filter: %d variants", min_lp, sum(keep_lp)))
    idx <- which(keep_lp)
    snp   <- snp[idx];   chrom <- chrom[idx]; pos   <- pos[idx]
    ref   <- ref[idx];   alt   <- alt[idx]
    ES    <- ES[idx];    SE    <- SE[idx];     LP    <- LP[idx]
    pval  <- pval[idx];  AF    <- AF[idx];     SS    <- SS[idx]
    n     <- length(idx)
  }

  # ── 11. Build result data.frame ──────────────────────────────
  result <- data.frame(
    SNP                  = snp,
    CHR                  = chrom,
    POS                  = pos,
    effect_allele        = alt,    # ALT = effect allele in GWAS-VCF
    other_allele         = ref,    # REF = other allele
    beta.exposure        = ES,
    se.exposure          = SE,
    pval.exposure        = pval,
    lp.exposure          = LP,     # retained for precision
    af.exposure          = AF,
    samplesize.exposure  = SS,
    stringsAsFactors     = FALSE
  )

  # ── 12. Remove rows with missing mandatory fields ─────────────
  # Mandatory: beta, se (must be > 0), LP (must be finite & >= 0)
  complete <- !is.na(result$beta.exposure) &
              !is.na(result$se.exposure)   &
              result$se.exposure > 0       &
              !is.na(result$lp.exposure)   &
              result$lp.exposure >= 0      &
              !is.na(result$effect_allele) &
              !is.na(result$other_allele)

  n_removed <- sum(!complete)
  if (n_removed > 0L)
    message(sprintf("Removed %d row(s) with missing/invalid mandatory fields",
                    n_removed))
  result <- result[complete, ]
  rownames(result) <- NULL

  attr(result, "sample_name") <- sample_name
  message(sprintf("Final: %d variants loaded from '%s'",
                  nrow(result), basename(file)))
  result
}
