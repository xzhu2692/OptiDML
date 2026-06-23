#' Multiomics DML
#'
#' @param proteomics protein data
#' @param metabolomics metabolite data
#' @param transcriptomics transcript data
#'
#' @return merged matrix
#' @export

multiomics_dml <- function(

        proteomics=NULL,
        metabolomics=NULL,
        transcriptomics=NULL
){

    Reduce(

        merge,

        Filter(

            Negate(is.null),

            list(

                proteomics,
                metabolomics,
                transcriptomics
            )
        )

    )

}
