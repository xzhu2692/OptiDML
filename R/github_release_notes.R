#' GitHub release notes
#'
#' @param version Version.
#'
#' @return Character.
#' @export

github_release_notes <- function(version = "1.0.0"){

    paste0(
        "# OptiDML v", version, "\n\n",
        "This release freezes the core OptiDML API and introduces an integrated ",
        "causal discovery platform combining Mendelian randomization, double ",
        "machine learning, uncertainty-aware inference, multi-omics integration, ",
        "spatial causal atlas construction, drug target discovery, therapeutic ",
        "repurposing, clinical trial prioritization, publication automation, ",
        "deployment tooling and reproducibility support.\n\n",
        "## Highlights\n\n",
        "- Stable API registry\n",
        "- User and developer guides\n",
        "- Multi-omics and spatial-omics support\n",
        "- Publication-ready reporting\n",
        "- Deployment and release automation\n"
    )
}
