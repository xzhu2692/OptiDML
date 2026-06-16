#' OptiDML End-to-End Analysis Pipeline
#'
#' Run the complete OptiDML workflow:
#' read GWAS data, filter instruments,
#' harmonise SNPs, perform LD pruning,
#' fit Double Machine Learning models,
#' bootstrap causal estimates,
#' generate reports and manuscript-ready results.
#'
#' @param exposure_vcf Exposure GWAS VCF file.
#' @param outcome_vcf Outcome GWAS VCF file.
#' @param p_threshold P-value threshold for IV selection.
#' @param F_threshold Minimum F statistic threshold.
#' @param n_boot Number of bootstrap iterations.
#' @param learner Machine learning learner.
#' @param output_dir Output directory.
#'
#' @importFrom utils write.csv
#'
#' @return A list containing:
#' \describe{
#'   \item{model}{DoubleML model}
#'   \item{bootstrap}{Bootstrap results}
#'   \item{results}{Main causal estimates}
#'   \item{importance}{Feature importance table}
#'   \item{comparison}{Comparison of methods}
#'   \item{sensitivity}{Sensitivity analysis results}
#' }
#'
#' @export
pipeline_optidml <- function(
    exposure_vcf,
    outcome_vcf,
    p_threshold = 1e-5,
    F_threshold = 10,
    n_boot = 200,
    learner = "ranger",
    output_dir = "results/"
){

    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

    # 1. READ
    exp_dat <- read_gwas_vcf(exposure_vcf)
    out_dat <- read_gwas_vcf(outcome_vcf)

    # 2. FILTER IVs
    exp_dat <- filter_iv(
        exp_dat,
        p_threshold = p_threshold,
        F_threshold = F_threshold
    )

    # 3. HARMONISE
    merged <- harmonise_gwas(exp_dat, out_dat)

    # 4. LD PRUNE (optional)
    merged <- ld_prune(merged)

    # 5. RUN DML
    model <- run_dml(
        merged,
        learner = learner
    )

    # 6. BOOTSTRAP
    boot <- bootstrap_dml(
        merged,
        n_boot = n_boot
    )

    boot_res <- extract_bootstrap_results(boot)

    # 7. MAIN RESULTS
    main_res <- extract_results(model)
    comparison <- compare_all_methods(merged)
    fp <- forest_plot(comparison)

    ggplot2::ggsave(
        file.path(output_dir, "forest_plot.png"),
        fp,
        width = 7,
        height = 5
    )

    # 8. FEATURE IMPORTANCE
    imp <- feature_importance(model)

    # 9. REPORT
    generate_report(
        model = model,
        bootstrap = boot,
        file = file.path(output_dir, "OptiDML_report.html")
    )

    # 10. PAPER OUTPUT (NEW)
    write_paper_text(
        model = model,
        bootstrap = boot_res,
        file = file.path(output_dir, "manuscript_results.txt")
    )

    # 11. SENSITIVITY
    sensitivity <- run_sensitivity(merged)

    # ------------------------------------------------------------------
    # 12. SUPPLEMENTARY MATERIAL
    # Combine all results into one list for easier handling
    res <- list(
        model = model,
        bootstrap = boot_res,
        results = main_res,
        importance = imp,
        comparison = comparison,
        sensitivity = sensitivity
    )

    # Generate supplementary tables/figures using the complete results
    generate_supplement(results = res, dir = output_dir)
    # ------------------------------------------------------------------

    # Return the same list
    return(res)
}
