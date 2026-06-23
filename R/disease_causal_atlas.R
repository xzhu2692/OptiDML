#' Disease causal atlas
#'
#' Build atlas object from screening table.
#'
#' @param screen Disease causal screening table.
#'
#' @return Disease causal atlas object.
#' @export

disease_causal_atlas <- function(screen){

    if(nrow(screen) == 0){
        stop("Empty disease causal screen.")
    }

    list(
        screen = screen,
        significant = screen[screen$FDR < 0.05, ],
        generated_at = Sys.time()
    )
}
