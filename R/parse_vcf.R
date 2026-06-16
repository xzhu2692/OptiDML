# ══════════════════════════════════════════════════════════════
#  Internal GWAS-VCF parsing utilities
#  Format reference: GWAS-VCF spec (Lyon et al. 2021, Genome Biology)
#
#  Data line example (tab-delimited, 10 fields):
#  CHROM  POS    ID         REF  ALT  QUAL  FILTER  INFO         FORMAT         SAMPLE
#  1      54676  rs2462492  C    T    .     PASS    AF=0.399665  ES:SE:LP:AF:ID -0.0022:0.0261:0.0300001:0.399665:rs2462492
#
#  FORMAT key definitions (GWAS-VCF standard):
#    ES  – Effect size (beta); effect allele = ALT
#    SE  – Standard error; always > 0
#    LP  – −log10(p-value); convert via p = 10^(−LP)
#    AF  – Allele frequency of ALT allele in study
#    ID  – Variant identifier (may equal VCF ID column)
#    SS  – Sample size (optional)
#    EZ  – Z-score (optional)
#    NC  – Number of cases for binary traits (optional)
# ══════════════════════════════════════════════════════════════

# ── Nucleotide complement lookup ──────────────────────────────

.NUC_COMP <- c(A = "T", T = "A", C = "G", G = "C")

#' Complement a single-character nucleotide allele (internal)
#'
#' Converts a nucleotide allele string to its Watson-Crick complement,
#' letter by letter. Non-ACGT characters are left unchanged.
#'
#' @param x Character. Nucleotide string (e.g., \code{"AT"}, \code{"C"}).
#' @return Character. Complemented string in uppercase.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#'   .complement_allele("A")   # "T"
#'   .complement_allele("CG")  # "GC"
#' }
.complement_allele <- function(x) {
  x <- toupper(x)
  chars <- strsplit(x, "", fixed = TRUE)[[1]]
  comp  <- ifelse(chars %in% names(.NUC_COMP), .NUC_COMP[chars], chars)
  paste(comp, collapse = "")
}

#' Vectorised complement (internal)
#' @keywords internal
.complement_alleles <- function(x) vapply(x, .complement_allele, character(1))

#' Check whether a SNP is palindromic (ambiguous strand) (internal)
#'
#' A SNP is palindromic (ambiguous) when its two alleles are Watson-Crick
#' complements of each other (A/T or C/G pairs), making strand orientation
#' indeterminate from allele codes alone.
#'
#' @param a1 Character vector. First allele (e.g., effect allele).
#' @param a2 Character vector. Second allele (e.g., other allele).
#' @return Logical vector; \code{TRUE} for palindromic SNPs.
#' @keywords internal
.is_palindromic <- function(a1, a2) {
  toupper(paste0(a1, a2)) %in% c("AT", "TA", "CG", "GC")
}

# ── FORMAT / SAMPLE field parser ──────────────────────────────

#' Parse a GWAS-VCF FORMAT:SAMPLE field pair (internal)
#'
#' The FORMAT field (column 9) specifies colon-delimited key names;
#' the SAMPLE field (column 10) holds the corresponding colon-delimited
#' values. This function splits both and returns a named character vector.
#'
#' Example:
#' \preformatted{
#'   FORMAT: "ES:SE:LP:AF:ID"
#'   SAMPLE: "-0.0022:0.0261:0.0300001:0.399665:rs2462492"
#'   Result: c(ES="-0.0022", SE="0.0261", LP="0.0300001",
#'             AF="0.399665", ID="rs2462492")
#' }
#'
#' @param fmt_str  Character. Colon-separated FORMAT key string.
#' @param samp_str Character. Colon-separated SAMPLE value string.
#' @return Named character vector, or \code{NULL} if field count mismatches.
#' @keywords internal
.parse_fmt_samp <- function(fmt_str, samp_str) {
  # Split on literal ":" only (not regex metacharacter)
  keys <- strsplit(fmt_str,  ":", fixed = TRUE)[[1]]
  vals <- strsplit(samp_str, ":", fixed = TRUE)[[1]]

  if (length(keys) == 0L || length(keys) != length(vals)) return(NULL)
  stats::setNames(vals, keys)
}

# ── INFO field parser ─────────────────────────────────────────

#' Parse a GWAS-VCF INFO field into a named list (internal)
#'
#' INFO fields follow the pattern \code{KEY=VALUE;KEY=VALUE;FLAG}.
#' Regex: \code{([A-Za-z_][A-Za-z0-9_.]*)=([^;]+)} captures each key and
#' its value. Bare flags (no \code{=}) are stored as \code{TRUE}.
#'
#' Example:
#' \preformatted{
#'   INFO:  "AF=0.399665;AN=722682;PASS"
#'   Result: list(AF="0.399665", AN="722682", PASS=TRUE)
#' }
#'
#' @param info_str Character. INFO field string from VCF column 8.
#' @return Named list of character values (or \code{TRUE} for bare flags).
#'   Returns an empty list for \code{"."} or \code{NA}.
#' @keywords internal
.parse_info_field <- function(info_str) {
  if (is.na(info_str) || info_str %in% c(".", "", NA_character_)) {
    return(list())
  }

  result <- list()
  parts  <- strsplit(info_str, ";", fixed = TRUE)[[1]]

  for (part in parts[nchar(trimws(parts)) > 0]) {
    # Regex: key must start with letter/underscore, value is everything after "="
    m <- regexpr(
      "^([A-Za-z_][A-Za-z0-9_.]*)=(.+)$",
      part, perl = TRUE
    )
    if (m > 0) {
      eq_pos        <- regexpr("=", part, fixed = TRUE)
      key           <- substr(part, 1L, eq_pos - 1L)
      val           <- substr(part, eq_pos + 1L, nchar(part))
      result[[key]] <- val
    } else {
      # Bare flag (e.g. "IMPUTED", "PASS")
      result[[trimws(part)]] <- TRUE
    }
  }
  result
}

# ── Safe numeric extractor ────────────────────────────────────

#' Safely extract a named field from a parsed FORMAT/SAMPLE vector (internal)
#'
#' Returns \code{NA_real_} if the key is absent or the value is not numeric.
#'
#' @param sv  Named character vector from \code{\link{.parse_fmt_samp}}.
#' @param key Character. Field name (e.g., \code{"ES"}, \code{"LP"}).
#' @return Numeric scalar.
#' @keywords internal
.get_numeric <- function(sv, key) {
  if (!key %in% names(sv)) return(NA_real_)
  val <- suppressWarnings(as.numeric(sv[[key]]))
  if (is.na(val)) NA_real_ else val
}

#' Safely extract a character field from a parsed FORMAT/SAMPLE vector (internal)
#' @keywords internal
.get_char <- function(sv, key) {
  if (!key %in% names(sv)) return(NA_character_)
  val <- trimws(sv[[key]])
  if (nchar(val) == 0 || val == ".") NA_character_ else val
}

# ── Chromosome standardiser ───────────────────────────────────

#' Standardise chromosome labels to bare numeric/letter form (internal)
#'
#' Strips the \code{"chr"} / \code{"Chr"} prefix if present and converts
#' \code{"23"} → \code{"X"}, \code{"24"} → \code{"Y"}, \code{"25"} or
#' \code{"26"} → \code{"MT"}.
#'
#' @param x Character vector of chromosome labels.
#' @return Standardised character vector.
#' @keywords internal
.std_chr <- function(x) {
  x <- sub("^[Cc][Hh][Rr]", "", x)
  x[x == "23"] <- "X"
  x[x == "24"] <- "Y"
  x[x %in% c("25", "26")] <- "MT"
  x
}

#' Validate that a string looks like an rsID (internal)
#'
#' Pattern: \code{^rs[0-9]+$}
#'
#' @param x Character vector.
#' @return Logical vector.
#' @keywords internal
.is_rsid <- function(x) grepl("^rs[0-9]+$", x, perl = TRUE)

#' Parse GWAS VCF
#'
#' Convert GWAS-VCF records into
#' OptiDML standardized format.
#'
#' @param vcf_data Data frame from read_gwas_vcf()
#' @param study_col Study column name
#' @param exposure Logical
#'
#' @return Parsed GWAS data frame
#'
#' @export

parse_vcf <- function(
    vcf_data,
    study_col,
    exposure=TRUE
){

    fmt <- vcf_data$FORMAT
    samp <- vcf_data[[study_col]]

    parsed <- lapply(
        seq_along(fmt),
        function(i){

            sv <- .parse_fmt_samp(
                fmt[i],
                samp[i]
            )

            if(is.null(sv)){
                return(NULL)
            }

            data.frame(

                SNP=
                    if(
                        .is_rsid(vcf_data$ID[i])
                    )
                        vcf_data$ID[i]
                    else
                        NA,

                beta=
                    .get_numeric(
                        sv,
                        "ES"
                    ),

                se=
                    .get_numeric(
                        sv,
                        "SE"
                    ),

                eaf=
                    .get_numeric(
                        sv,
                        "AF"
                    ),

                p=
                    10^(
                        -.get_numeric(
                            sv,
                            "LP"
                        )
                    ),

                effect_allele=
                    vcf_data$ALT[i],

                other_allele=
                    vcf_data$REF[i]

            )

        }
    )

    parsed <- parsed[
        !vapply(
            parsed,
            is.null,
            logical(1)
        )
    ]

    dat <- do.call(
        rbind,
        parsed
    )

    if(exposure){

        names(dat)[2:5] <- c(
            "beta.exposure",
            "se.exposure",
            "eaf.exposure",
            "pval.exposure"
        )

    } else {

        names(dat)[2:5] <- c(
            "beta.outcome",
            "se.outcome",
            "eaf.outcome",
            "pval.outcome"
        )

    }

    rownames(dat) <- NULL

    dat

}
