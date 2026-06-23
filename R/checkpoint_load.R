#' Load checkpoint
#'
#' @param file File path.
#'
#' @return Object.
#' @export

checkpoint_load <- function(file){

    if(!file.exists(file)){
        stop("Checkpoint file does not exist.")
    }

    readRDS(file)
}
