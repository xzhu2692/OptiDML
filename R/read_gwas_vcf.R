#' Read GWAS VCF File
#'
#' Read OpenGWAS VCF summary statistics.
#'
#' @param file Path to VCF file.
#'
#' @return Parsed GWAS data frame.
#'
#' @export

read_gwas_vcf <- function(file){

    message("Reading: ", file)

    dat <- data.table::fread(
        file,
        skip = "#CHROM",
        check.names = FALSE
    )

    study_col <- colnames(dat)[10]

    tmp <- data.table::tstrsplit(
        dat[[study_col]],
        ":",
        fixed = TRUE
    )

    dat$beta <- as.numeric(tmp[[1]])

    dat$se <- as.numeric(tmp[[2]])

    dat$lp <- as.numeric(tmp[[3]])

    dat$af <- as.numeric(tmp[[4]])

    dat$SNP_id <- tmp[[5]]

    dat$pval <- 10^(-dat$lp)

    dat$F_statistic <-
        (dat$beta / dat$se)^2

    dat

}