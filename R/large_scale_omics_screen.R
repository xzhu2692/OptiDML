#' Large-scale omics screen
#'
#' @param exposure_list Named exposure list.
#' @param outcome_data Outcome data.
#' @param chunk_size Chunk size.
#' @param output_dir Output directory.
#'
#' @return Combined result table.
#' @export

large_scale_omics_screen <- function(
    exposure_list,
    outcome_data,
    chunk_size = 100,
    output_dir = "large_scale_screen"
){

    dir.create(
        output_dir,
        showWarnings = FALSE,
        recursive = TRUE
    )

    chunks <- chunk_list(
        exposure_list,
        chunk_size
    )

    res <- vector(
        "list",
        length(chunks)
    )

    for(i in seq_along(chunks)){

        progress_status(
            i,
            length(chunks)
        )

        chunk_res <- batch_optidml(
            chunks[[i]],
            outcome_data
        )

        file <- file.path(
            output_dir,
            paste0("chunk_", i, ".rds")
        )

        checkpoint_save(
            chunk_res,
            file
        )

        res[[i]] <- chunk_res
    }

    do.call(
        rbind,
        res
    )
}
