#' Chunk list
#'
#' @param x Input list.
#' @param chunk_size Chunk size.
#'
#' @return List of chunks.
#' @export

chunk_list <- function(
    x,
    chunk_size = 100
){

    idx <- split(
        seq_along(x),
        ceiling(seq_along(x) / chunk_size)
    )

    lapply(
        idx,
        function(i){
            x[i]
        }
    )
}
