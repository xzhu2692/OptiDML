#' Multi-step mediation summary
#'
#' @param paths Data frame with path and effect.
#'
#' @return Summary table.
#' @export

multistep_mediation_summary <- function(paths){

    if(!all(c("path", "effect") %in% names(paths))){
        stop("paths must contain path and effect columns.")
    }

    data.frame(
        Pathway = paste(paths$path, collapse = " -> "),
        IndirectEffect = multistep_mediation(paths$effect),
        Steps = nrow(paths)
    )
}
