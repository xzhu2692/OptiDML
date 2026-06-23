#' Write pkgdown config
#'
#' @param file Output config file.
#'
#' @return File path.
#' @export

write_pkgdown_config <- function(file = "_pkgdown.yml"){

    txt <- paste0(
        "url: https://yourname.github.io/OptiDML/\n",
        "template:\n",
        "  bootstrap: 5\n",
        "navbar:\n",
        "  structure:\n",
        "    left: [intro, reference, articles, news]\n",
        "    right: [github]\n",
        "reference:\n",
        "  - title: Core DML and MR\n",
        "    contents:\n",
        "      - run_dml\n",
        "      - pipeline_optidml\n",
        "      - run_all_mr\n",
        "  - title: Multi-omics and spatial engines\n",
        "    contents:\n",
        "      - multimodal_causal_engine\n",
        "      - spatial_multiomics_engine\n",
        "      - disease_causal_atlas\n",
        "  - title: Translational modules\n",
        "    contents:\n",
        "      - drug_target_engine\n",
        "      - therapeutic_repurposing_engine\n",
        "      - clinical_trial_engine\n",
        "  - title: Publication automation\n",
        "    contents:\n",
        "      - manuscript_full\n",
        "      - write_full_submission\n",
        "      - release_engine\n"
    )

    writeLines(txt, file)

    file
}
