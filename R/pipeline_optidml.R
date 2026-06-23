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
#' @param learner Machine learning learner (currently unused, kept for compatibility).
#' @param output_dir Output directory.
#'
#' @importFrom utils write.csv
#'
#' @return A list containing:
#' \describe{
#'   \item{model}{DoubleML model fitted via adaptive ensemble.}
#'   \item{ensemble}{The adaptive ensemble object.}
#'   \item{bootstrap}{Bootstrap results (aggregated).}
#'   \item{results}{Main causal estimates.}
#'   \item{importance}{Feature importance table.}
#'   \item{comparison}{Comparison of MR methods.}
#'   \item{steiger}{Steiger test results.}
#'   \item{presso}{MR‑PRESSO test results.}
#'   \item{stability}{Stability selection results.}
#'   \item{bayesian}{Bayesian uncertainty quantification.}
#'   \item{shap}{SHAP importance values.}
#'   \item{snp_influence}{SNP influence diagnostics.}
#'   \item{confidence}{Confidence diagnostics (stability + Bayesian).}
#'   \item{ppc}{Posterior predictive check results.}
#'   \item{snp_uncertainty}{SNP-level uncertainty.}
#'   \item{posterior}{Posterior causal distribution.}
#'   \item{ensemble_simple}{Simple ensemble DML (equal weights).}
#'   \item{selection}{Automatically selected learner type.}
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

    # 5. ADAPTIVE ENSEMBLE DML
    selection <- auto_select_learner(merged)
    ensemble <- adaptive_ensemble(merged)   # 返回自适应集成模型
    model <- ensemble                       # 保持向后兼容
    stability <- stability_selection(merged)
    bayes <- bayesian_uncertainty(model$estimate, model$se)   # 仅此一次定义
    ppc <- posterior_predictive_check(model)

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

    # 8. FEATURE IMPORTANCE & DIAGNOSTICS
    imp <- feature_importance(model)
    shap <- shap_importance(model)
    snp_diag <- snp_influence(merged)
    conf <- causal_confidence(
        model = model,
        stability = stability,
        bayesian = bayes
    )

    # 生成补充图表
    generate_supplement_figures(
        obj = list(
            confidence = conf,
            snp_influence = snp_diag
        ),
        output_dir = output_dir
    )

    # 9. REPORT
    generate_report(
        model = model,
        bootstrap = boot,
        file = file.path(output_dir, "OptiDML_report.html")
    )

    # 10. PAPER OUTPUT
    write_paper_text(
        model = model,
        bootstrap = boot_res,
        file = file.path(output_dir, "manuscript_results.txt")
    )

    # 11. SENSITIVITY (Steiger + PRESSO)
    sensitivity <- run_sensitivity(merged)
    steiger_res <- sensitivity$steiger
    presso_res  <- sensitivity$presso

    # 12. ADDITIONAL DIAGNOSTICS (no duplicate bayes)
    snp_u <- snp_uncertainty(merged)
    post <- posterior_causal_distribution(model, boot_res)
    ens <- ensemble_dml(merged)   # 简单平均集成

    # ------------------------------------------------------------------
    controls <- control_analysis(merged)

validation <- benchmark_validation(
    n_sim = 20
)
	
	# Build final return list
    res <- list(
        model          = model,
        ensemble       = ensemble,           # 自适应集成
        bootstrap      = boot_res,
        results        = main_res,
        importance     = imp,
        comparison     = comparison,
        steiger        = steiger_res,
        presso         = presso_res,
        stability      = stability,
        bayesian       = bayes,              # 正确的 bayes
        shap           = shap,
        snp_influence  = snp_diag,
        confidence     = conf,
        ppc            = ppc,
        snp_uncertainty = snp_u,
        posterior      = post,
        ensemble_simple = ens,               # 简单集成，避免重复名称
        selection      = selection,
		controls = controls,
        validation = validation
    )
    # ------------------------------------------------------------------

    return(res)
}
