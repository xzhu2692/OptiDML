#' Multimodal causal engine
#'
#' Integrate imaging, proteomics, metabolomics,
#' transcriptomics and single-cell results.
#'
#' @param imaging Imaging result table.
#' @param proteomics Proteomics result table.
#' @param metabolomics Metabolomics result table.
#' @param transcriptomics Transcriptomics result table.
#' @param single_cell Single-cell result table.
#'
#' @return Integrated result table.
#' @export

multimodal_causal_engine <- function(
    imaging = NULL,
    proteomics = NULL,
    metabolomics = NULL,
    transcriptomics = NULL,
    single_cell = NULL
){

    pack <- list(
        imaging = imaging,
        proteomics = proteomics,
        metabolomics = metabolomics,
        transcriptomics = transcriptomics,
        single_cell = single_cell
    )

    out <- lapply(names(pack), function(mod){

        x <- pack[[mod]]

        if(is.null(x)){
            return(NULL)
        }

        x$Modality <- mod
        x
    })

    out <- Filter(Negate(is.null), out)

    if(length(out) == 0){
        return(data.frame())
    }

    do.call(rbind, out)
}
