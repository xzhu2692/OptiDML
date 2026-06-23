#' Load manifest-based OptiDML project
#'
#' @param manifest_file Manifest CSV.
#'
#' @return Named list of loaded files.
#' @export

load_manifest_project <- function(manifest_file){

    man <- read_manifest(manifest_file)

    out <- lapply(seq_len(nrow(man)), function(i){

        path <- man$path[i]

        if(!file.exists(path)){
            stop(
                paste("File does not exist:", path),
                call. = FALSE
            )
        }

        utils::read.csv(
            path,
            stringsAsFactors = FALSE
        )
    })

    names(out) <- man$id

    out
}
